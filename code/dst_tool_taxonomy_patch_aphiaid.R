##### Header #####
## author: Robert P. McGuinn, robert.mcguinn@noaa.gov, rpm@alumni.duke.edu
## startdate: 20260414
## purpose: Taxonomy patch maker. Builds a WoRMS-conformed taxonomy patch for an
##          incoming dataset that already has AphiaID populated.
##          Does not resolve ScientificNames where AphiaID is missing or -999.

##### packages #####
library(tidyverse)
library(worrms)
library(googledrive)
library(stringr)

##### run parameters #####
## put in the URL for the "current" folder where this zip file lives.
folder_url <- "https://drive.google.com/drive/folders/18UPfTung60-Q2Lld-yo2EaQTIZ8CwaLD"
current_filename <- "dst_tool_taxonomy_patch_aphiaid.R" ## include '.R'

##### authorizations #####
drive_auth(cache = ".secrets", email = "robert.mcguinn@noaa.gov")

##### static parameter & linkage #####
github_path <- "https://github.com/RobertMcGuinn/deepseatools/blob/master/code/"
github_link <- paste0(github_path, current_filename)

##### helper operators & functions #####
`%notin%` <- Negate(`%in%`)

fetch_wm_records <- function(ids, batch_size = 50) {
  if (length(ids) == 0) return(tibble(AphiaID = integer()))
  groups <- split(ids, ceiling(seq_along(ids) / batch_size))
  purrr::map(groups, \(g) {
    tryCatch(wm_record(g), error = \(e) {
      warning("wm_record batch failed: ", conditionMessage(e))
      NULL
    })
  }) |>
    bind_rows()
}

##### load incoming dataset from Google Drive #####
out_dir <- file.path(getwd(), "indata")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

zip_info <- drive_ls(as_id(folder_url), pattern = "\\.zip$")
if (nrow(zip_info) == 0) {
  stop("No .zip file found in the specified Google Drive folder.")
}

local_zip <- file.path(out_dir, zip_info$name[1])
drive_download(file = as_id(zip_info$id[1]), path = local_zip, overwrite = TRUE)

extracted_paths <- unzip(zipfile = local_zip, exdir = out_dir)
csv_matches <- extracted_paths[grepl("\\.csv$", extracted_paths, ignore.case = TRUE)]
if (length(csv_matches) == 0) {
  stop("No .csv file found inside the extracted archive.")
}

sub <- read_csv(csv_matches[1], show_col_types = FALSE) |>
  as.data.frame()
dim(sub)
##### check for AphiaID; if none found, populate from ScientificName via WoRMS #####
if ("AphiaID" %notin% names(sub)) {
  sub$AphiaID <- NA_integer_
}

if (!any(!is.na(sub$AphiaID) & sub$AphiaID != -999)) {
  message("No valid AphiaIDs found. Fetching AphiaIDs from WoRMS using 'ScientificName'...")

  unique_names <- sub$ScientificName[!is.na(sub$ScientificName) & nzchar(trimws(sub$ScientificName))] |>
    as.character() |>
    trimws() |>
    unique()

  name_batches <- split(unique_names, ceiling(seq_along(unique_names) / 50))

  name_lookup <- purrr::map(name_batches, \(b) {
    res_list <- tryCatch(
      wm_records_names(name = b, marine_only = TRUE),
      error = \(e) replicate(length(b), NULL, simplify = FALSE)
    )

    purrr::map2(b, res_list, \(nm, df) {
      if (is.null(df) || !is.data.frame(df) || nrow(df) == 0 || all(is.na(df$AphiaID))) {
        return(tibble(lookup_name = nm, fetched_AphiaID = NA_integer_))
      }
      best_id <- df |>
        filter(!is.na(AphiaID)) |>
        arrange(
          desc(coalesce(kingdom == "Animalia", FALSE)),
          desc(coalesce(tolower(scientificname) == tolower(nm), FALSE)),
          desc(coalesce(status == "accepted", FALSE)),
          AphiaID
        ) |>
        slice(1) |>
        pull(AphiaID) |>
        as.integer()

      tibble(lookup_name = nm, fetched_AphiaID = best_id)
    }) |>
      bind_rows()
  }) |>
    bind_rows()

  sub <- sub |>
    mutate(.clean_name = trimws(as.character(ScientificName))) |>
    left_join(name_lookup, by = c(".clean_name" = "lookup_name")) |>
    mutate(AphiaID = fetched_AphiaID) |>
    select(-.clean_name, -fetched_AphiaID)
}
##### extract clean incoming AphiaIDs #####
incoming_ids <- sub$AphiaID[!is.na(sub$AphiaID) & sub$AphiaID != -999] |>
  as.integer() |>
  unique()

if (length(incoming_ids) == 0) {
  stop("No valid AphiaIDs (excluding NA and -999) found in incoming dataset.")
}

##### fetch original & valid WoRMS records (batched by 50) #####
species_list_original <- fetch_wm_records(incoming_ids) |>
  filter(!is.na(AphiaID)) |>
  distinct(AphiaID, .keep_all = TRUE) |>
  mutate(valid_AphiaID_complete = coalesce(valid_AphiaID, AphiaID))

valid_ids <- species_list_original$valid_AphiaID_complete |>
  na.omit() |>
  as.integer() |>
  unique()

species_list <- fetch_wm_records(valid_ids) |>
  filter(!is.na(AphiaID)) |>
  distinct(AphiaID, .keep_all = TRUE)

##### fetch full classifications for valid AphiaIDs #####
target_ranks <- c(
  "Domain", "Kingdom", "Subkingdom", "Phylum", "Subphylum", "Superclass",
  "Class", "Subclass", "Infraclass", "Superorder", "Order", "Suborder",
  "Infraorder", "Superfamily", "Family", "Subfamily", "Tribe", "Subtribe",
  "Genus", "Subgenus", "Species", "Subspecies", "Variety"
)

classification_schema <- tibble(
  !!!setNames(rep(list(character()), length(target_ranks)), target_ranks),
  AphiaID = integer()
)

classification <- purrr::map(valid_ids, \(id) {
  res <- tryCatch(wm_classification(id), error = \(e) NULL)
  if (is.null(res) || nrow(res) == 0) return(tibble(AphiaID = id))

  res |>
    filter(rank %in% target_ranks) |>
    distinct(rank, .keep_all = TRUE) |>
    select(rank, scientificname) |>
    pivot_wider(names_from = rank, values_from = scientificname) |>
    mutate(AphiaID = id)
}) |>
  bind_rows(classification_schema, ... = _)

##### fetch English vernacular names #####
vernaculars <- purrr::map(valid_ids, \(id) {
  res <- tryCatch(wm_common_id(id), error = \(e) NULL)
  if (is.null(res) || nrow(res) == 0) return(NULL)

  eng <- res |>
    filter(language == "English", !is.na(vernacular), nzchar(trimws(vernacular))) |>
    pull(vernacular) |>
    unique()

  if (length(eng) == 0) return(NULL)
  tibble(AphiaID = id, vernaculars_list = paste(eng, collapse = " | "))
}) |>
  bind_rows(tibble(AphiaID = integer(), vernaculars_list = character()), ... = _)

##### fetch synonyms #####
synonyms <- purrr::map(valid_ids, \(id) {
  res <- tryCatch(wm_synonyms(id), error = \(e) NULL)
  if (is.null(res) || nrow(res) == 0) return(NULL)

  syn_names <- res |>
    filter(!is.na(scientificname), nzchar(trimws(scientificname))) |>
    pull(scientificname) |>
    unique()

  if (length(syn_names) == 0) return(NULL)
  tibble(AphiaID = id, synonyms_list = paste(syn_names, collapse = " | "))
}) |>
  bind_rows(tibble(AphiaID = integer(), synonyms_list = character()), ... = _)

##### ----- end of API calls ----- #####

##### assemble valid taxonomy lookup table #####
valid_taxonomy <- species_list |>
  left_join(classification, by = join_by(AphiaID), suffix = c("_rec", "")) |>
  left_join(vernaculars, by = join_by(AphiaID)) |>
  left_join(synonyms, by = join_by(AphiaID))

taxonomy_table <- species_list_original |>
  select(original_AphiaID = AphiaID, valid_AphiaID_complete) |>
  left_join(valid_taxonomy, by = join_by(valid_AphiaID_complete == AphiaID))

##### merge WoRMS taxonomy onto incoming dataset #####
incoming_sci_name <- if ("ScientificName" %in% names(sub)) as.character(sub$ScientificName) else rep(NA_character_, nrow(sub))

sub_enhanced <- sub |>
  mutate(
    AphiaID = as.integer(AphiaID),
    incoming_ScientificName = incoming_sci_name
  ) |>
  left_join(taxonomy_table, by = join_by(AphiaID == original_AphiaID), suffix = c(".sub", ".wm")) |>
  mutate(
    VerbatimScientificName   = if ("VerbatimScientificName" %in% names(sub)) {
      if_else(
        !is.na(as.character(VerbatimScientificName)) & nzchar(trimws(as.character(VerbatimScientificName))),
        as.character(VerbatimScientificName),
        incoming_ScientificName
      )
    } else {
      incoming_ScientificName
    },
    ScientificName           = coalesce(scientificname, incoming_ScientificName),
    VernacularName           = vernaculars_list,
    TaxonRank                = rank,
    AphiaID                  = coalesce(valid_AphiaID_complete, AphiaID),
    Phylum                   = coalesce(Phylum.wm, phylum),
    Subphylum                = Subphylum,
    Class                    = coalesce(Class.wm, class),
    Subclass                 = Subclass.wm,
    Order                    = coalesce(Order.wm, order),
    Suborder                 = Suborder.wm,
    Superfamily              = Superfamily,
    Family                   = coalesce(Family.wm, family),
    Subfamily                = Subfamily.wm,
    Genus                    = coalesce(Genus.wm, genus),
    Subgenus                 = Subgenus.wm,
    Species                  = word(Species.wm, -1),
    Subspecies               = word(Subspecies.wm, -1),
    ScientificNameAuthorship = authority,
    Synonyms                 = synonyms_list
  )

## ensure optional columns exist prior to categorization and final selection
for (col in c("VernacularNameCategory", "IdentificationComments")) {
  if (col %notin% names(sub_enhanced)) {
    sub_enhanced[[col]] <- NA_character_
  }
}

##### apply taxonomic filter #####

##### apply taxonomic filter #####
sub_enhanced_filter <- sub_enhanced |>
  filter(
    Subphylum == "Vertebrata" |
      Phylum %in% c("Cnidaria", "Porifera") |
      Family == "Halosauridae" |
      Genus %in% c("Halosaurus", "Aldrovandia", "Halosauropsis"),
    Class %notin% c("Scyphozoa", "Thaliacea", "Ascidiacea"),
    Family %notin% c("Acroporidae", "Poritidae"),
    Genus %notin% c("Pocillopora"),
    Order %in% c(
      "Scleractinia", "Antipatharia", "Alcyonacea", "Gorgonacea",
      "Helioporacea", "Pennatulacea", "Scleralcyonacea",
      "Malacalcyonacea", "Octocorallia incertae sedis"
    ) |
      Family == "Stylasteridae" |
      Genus %in% c(
        "Savalia", "Kulamanamana", "Gerardia",
        "Solanderia", "Janaria", "Hydrocorella", "Hydrodendron"
      ) |
      Phylum %in% c("Chordata", "Porifera") |
      ScientificName == "Octocorallia" |
      Family == "Halosauridae" |
      Genus %in% c("Halosaurus", "Aldrovandia", "Halosauropsis")
  )

##### assign VernacularNameCategory (ordered specific -> broad) #####
gorg_families <- c(
  "Paramuriceidae", "Chrysogorgiidae", "Dendrobrachiidae", "Ellisellidae",
  "Isididae", "Pleurogorgiidae", "Primnoidae", "Acanthogorgiidae",
  "Gorgoniidae", "Keroeididae", "Plexauridae", "Anthothelidae",
  "Coralliidae", "Melithaeidae", "Paragorgiidae", "Parisididae",
  "Spongiodermidae", "Subergorgiidae", "Victorgorgiidae", "Keratoisididae",
  "Malacalcyonacea incertae sedis", "Mopseidae", "Chelidonisididae"
)

gorg_genera <- c(
  "Acanthogorgia", "Hypnogorgia", "Thelogorgia", "Stephanogorgia",
  "Helicogorgia", "Distichogorgia", "Xenogorgia", "Caliacis",
  "Briareopsis", "Elasmogorgia", "Pseudothesea", "Bayergorgia",
  "Flagelligorgia"
)

soft_families <- c(
  "Alcyoniidae", "Aquaumbridae", "Ifalukellidae", "Nephtheidae",
  "Nidaliidae", "Paralcyoniidae", "Xeniidae", "Taiaroidae",
  "Cornulariidae", "Haimeidae"
)

stoloniferan_genera <- c(
  "Clavularia", "Sarcodictyon", "Scleranthelia", "Pseudocladochonus", "Telestula"
)

cup_coral_families <- c(
  "Micrabaciidae", "Flabellidae", "Turbinoliidae", "Astrangiidae",
  "Rhizangiidae", "Anthemiphylliidae", 'Deltocyathidae'
)

cup_coral_genera <- c(
  "Heterocyathus", "Caryophyllia", "Paracyathus", "Asterosmilia",
  "Heteropsammia", "Leptoseris", "Dactylotrochus", "Anomocora",
  "Paraconotrochus", "Trochocyathus", "Cladopsammia", "Balanophyllia",
  "Deltocyathus", "Tubastraea"
)

branching_coral_genera <- c("Madracis", "Solenosmilia", "Atlantia")

other_hydrozoan_families <- c("Solanderiidae", "Haleciidae", "Hydractiniidae")
other_hydrozoan_genera   <- c("Solanderia", "Janaria", "Hydrocorella", "Hydrodendron")

sub_enhanced2 <- sub_enhanced_filter |>
  mutate(
    VernacularNameCategory = if_else(
      !is.na(VernacularNameCategory) & nzchar(trimws(VernacularNameCategory)),
      VernacularNameCategory,
      case_when(
        # 1. Exact high-rank / insufficient resolution identifications
        ScientificName %in% c("Octocorallia") ~ "octocorallia (unspecified)",
        ScientificName %in% c("Scleralcyonacea") ~ "scleralcyonacea (unspecified)",
        ScientificName == "Porifera" ~ "sponge (unspecified)",
        TaxonRank == "Order" & Order == "Alcyonacea" ~ "alcyonacean (unspecified)",
        TaxonRank == "Order" & Order == "Scleractinia" ~ "stony coral (unspecified)",
        ScientificName %in% c("Caryophylliidae", "Dendrophylliidae", "Pocilloporidae") ~ "stony coral (unspecified)",

        # 2. Species-level overrides
        ScientificName == "Desmophyllum hourigani" ~ "stony coral (cup coral)",
        ScientificName == "Enallopsammia rostrata" ~ "stony coral (branching)",
        ScientificName == "Madrepora oculata" ~ "stony coral (branching)",


        # 3. Genus-level rules (evaluated before Family and Order catch-alls)
        Genus %in% stoloniferan_genera ~ "stoloniferan coral",
        Genus %in% gorg_genera ~ "gorgonian coral",
        Genus %in% c("Aspera", "Verseveldtia") ~ "soft coral",
        Genus %in% branching_coral_genera ~ "stony coral (branching)",
        Genus %in% cup_coral_genera ~ "stony coral (cup coral)",
        Genus %in% other_hydrozoan_genera ~ "other coral-like hydrozoan",

        # 4. Family, Suborder, and Superfamily rules
        Suborder == "Stolonifera" | Family == "Clavulariidae" ~ "stoloniferan coral",
        Family %in% c("Lithotelestidae", "Aulopsammiidae") ~ "lithotelestid coral",
        Family == "Parazoanthidae" ~ "gold coral",
        Family %in% gorg_families ~ "gorgonian coral",
        Family %in% soft_families ~ "soft coral",
        Family %in% cup_coral_families ~ "stony coral (cup coral)",
        Family == "Stylasteridae" ~ "lace coral",
        Family %in% other_hydrozoan_families ~ "other coral-like hydrozoan",
        Superfamily == "Pennatuloidea" | Order == "Pennatulacea" ~ "sea pen",

        # 5. Broad Order, Class, and Phylum fallbacks
        Order == "Anthoathecata" ~ "lace coral",
        Order == "Malacalcyonacea" ~ "soft coral",
        Order == "Antipatharia" ~ "black coral",
        Class == "Calcarea" ~ "calcareous sponge",
        Class == "Demospongiae" ~ "demosponge",
        Class == "Hexactinellida" ~ "glass sponge",
        Class == "Homoscleromorpha" ~ "homoscleromorph sponge",
        Phylum == "Chordata" ~ "fish",
        TRUE ~ NA_character_
      )
    )
  )

##### select final taxonomy patch columns & normalize TaxonRank #####
patch_cols <- c(
  "CatalogNumber",
  "VerbatimScientificName",
  "ScientificName",
  "VernacularName",
  "VernacularNameCategory",
  "TaxonRank",
  "AphiaID",
  "Phylum",
  "Class",
  "Subclass",
  "Order",
  "Suborder",
  "Family",
  "Subfamily",
  "Genus",
  "Subgenus",
  "Species",
  "Subspecies",
  "ScientificNameAuthorship",
  "Synonyms",
  "IdentificationComments"
)

taxonomy_patch <- sub_enhanced2 |>
  select(all_of(patch_cols)) |>
  mutate(TaxonRank = tolower(TaxonRank))

##### QA check #####
dropped_catalog_nums <- setdiff(sub$CatalogNumber, taxonomy_patch$CatalogNumber)

message("Rows in incoming sub:   ", nrow(sub))
message("Rows in taxonomy_patch: ", nrow(taxonomy_patch))
message("Dropped CatalogNumbers: ", length(dropped_catalog_nums))

if (length(dropped_catalog_nums) > 0) {
  message("\nDropped ScientificNames:")
  print(
    sub |>
      filter(CatalogNumber %in% dropped_catalog_nums) |>
      pull(ScientificName) |>
      table(useNA = "always")
  )

  if ("VernacularNameCategory" %in% names(sub)) {
    message("\nDropped incoming VernacularNameCategory:")
    print(
      sub |>
        filter(CatalogNumber %in% dropped_catalog_nums) |>
        pull(VernacularNameCategory) |>
        table(useNA = "always")
    )
  }
}

message("\nFinal VernacularNameCategory distribution:")
print(table(taxonomy_patch$VernacularNameCategory, useNA = "always"))

message("\nIncoming AphiaID distribution:")
print(table(sub$AphiaID, useNA = "always"))

message("\nFinal ScientificName distribution:")
print(table(taxonomy_patch$ScientificName, useNA = "always"))

##### QA check: ScientificName or AphiaID changes between sub and taxonomy_patch #####
tax_changes <- sub |>
  select(
    CatalogNumber,
    sub_ScientificName = ScientificName,
    sub_AphiaID = AphiaID
  ) |>
  mutate(sub_AphiaID = as.integer(sub_AphiaID)) |>
  distinct() |>
  inner_join(
    taxonomy_patch |>
      select(
        CatalogNumber,
        patch_VerbatimScientificName = VerbatimScientificName,
        patch_ScientificName = ScientificName,
        patch_AphiaID = AphiaID,
        patch_Genus = Genus
      ) |>
      mutate(patch_AphiaID = as.integer(patch_AphiaID)) |>
      distinct(),
    by = join_by(CatalogNumber)
  ) |>
  mutate(
    sci_changed = coalesce(
      sub_ScientificName != patch_ScientificName,
      xor(is.na(sub_ScientificName), is.na(patch_ScientificName))
    ),
    aphia_changed = coalesce(
      sub_AphiaID != patch_AphiaID,
      xor(is.na(sub_AphiaID), is.na(patch_AphiaID))
    )
  ) |>
  filter(sci_changed | aphia_changed) |>
  distinct(
    sub_ScientificName,
    sub_AphiaID,
    patch_VerbatimScientificName,
    patch_ScientificName,
    patch_AphiaID,
    patch_Genus,
    sci_changed,
    aphia_changed,
    .keep_all = TRUE
  )

message("\nDistinct rows with ScientificName or AphiaID changes: ", nrow(tax_changes))
if (nrow(tax_changes) > 0) {
  if (interactive()) {
    View(tax_changes)
  } else {
    print(tax_changes)
  }
}

##### QA check: taxa without an assigned VernacularNameCategory #####
unassigned_cat <- taxonomy_patch |>
  filter(is.na(VernacularNameCategory) | !nzchar(trimws(as.character(VernacularNameCategory)))) |>
  count(
    Phylum,
    Class,
    Order,
    Family,
    Genus,
    ScientificName,
    AphiaID,
    name = "n_records",
    sort = TRUE
  )

message("\nRows with unassigned VernacularNameCategory: ", sum(unassigned_cat$n_records))
message("Distinct unassigned taxon groups: ", nrow(unassigned_cat))

if (nrow(unassigned_cat) > 0) {
  if (interactive()) {
    View(unassigned_cat)
  } else {
    print(unassigned_cat, n = Inf)
  }
}

##### QA check: check sub where it has NA for ScientificName #####
library(dplyr)

missing_sci <- sub |>
  filter(is.na(ScientificName) | trimws(ScientificName) == "")

# AphiaID values for rows where ScientificName is missing
missing_sci |>
  pull(AphiaID)

# Report whether any matching AphiaID is NA or -999
any_bad_aphia <- any(is.na(missing_sci$AphiaID) | missing_sci$AphiaID == -999)
any_bad_aphia

# Detailed breakdown of any NA or -999 AphiaID values
missing_sci |>
  filter(is.na(AphiaID) | AphiaID == -999) |>
  count(AphiaID, name = "n")

##### export taxonomy_patch as UTF-8 CSV and upload to Google Drive #####
patch_dir <- file.path(getwd(), "indata")
if (!dir.exists(patch_dir)) {
  stop("Expected existing 'indata' directory not found at: ", patch_dir)
}

base_name <- tools::file_path_sans_ext(basename(csv_matches[1]))
patch_csv_path <- file.path(patch_dir, paste0(base_name, "_taxonomy_patch.csv"))

## write_csv() writes UTF-8 by default; UTF-8 handles non-ASCII vernaculars,
## authorities, and synonyms cleanly across R, Python, and spreadsheets.
readr::write_csv(taxonomy_patch, file = patch_csv_path, na = "")

uploaded_file <- googledrive::drive_put(
  media = patch_csv_path,
  path  = googledrive::as_id(folder_url),
  name  = basename(patch_csv_path)
)

View(taxonomy_patch)
