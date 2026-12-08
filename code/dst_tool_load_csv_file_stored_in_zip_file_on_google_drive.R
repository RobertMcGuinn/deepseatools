##### Header #####
## author: Robert P. McGuinn, robert.mcguinn@noaa.gov, rpm@alumni.duke.edu
## startdate: 20261207
## purpose:load a CSV file stored inside a zip file on Google Drive

##### parameters #####
accession_id <- "20261203-1_MCMI_Benthic_Survey_161548"
drive_folder <- "https://drive.google.com/drive/folders/18UPfTung60-Q2Lld-yo2EaQTIZ8CwaLD"

##### packages #####
library(tidyverse)
library(knitr)
library(flextable)
library(sf)
library(maps)
library(googledrive)
library(googlesheets4)
library(leaflet)
library(RColorBrewer)


##### linkage #####
current_file <- rstudioapi::getSourceEditorContext()$path
filename <- basename(current_file)
print(filename)
github_path <- 'https://github.com/RobertMcGuinn/deepseatools/blob/master/code/'
github_link <- paste(github_path, filename, sep = '')
# browseURL(github_link)

##### authentication #####
drive_auth(cache = ".secrets", email = "robert.mcguinn@noaa.gov")
##### load dataset to 'sub' dataframe #####
acc_id_clean <- sub("\\.(zip|csv)$", "", accession_id, ignore.case = TRUE)
target_zip   <- paste0(acc_id_clean, ".zip")
target_csv   <- paste0(acc_id_clean, ".csv")

# List items in the parameterized Google Drive folder (accepts URL or folder ID)
folder_items <- googledrive::drive_ls(googledrive::as_id(drive_folder))
zip_match    <- folder_items |> filter(name == target_zip)

if (nrow(zip_match) == 0) {
  avail_zips <- folder_items$name[grepl("\\.zip$", folder_items$name, ignore.case = TRUE)]
  stop(
    "Accession zip '", target_zip, "' not found in Google Drive folder.\n",
    "Available .zip files: ",
    if (length(avail_zips) > 0) paste(avail_zips, collapse = ", ") else "None",
    call. = FALSE
  )
}

# If duplicate filenames exist in Drive, take the most recently modified archive
if (nrow(zip_match) > 1) {
  mod_times <- purrr::map_chr(zip_match$drive_resource, "modifiedTime", .default = "")
  zip_match <- zip_match[order(mod_times, decreasing = TRUE), ][1, ]
}

# Use a short temp filename directly in tempdir() to stay well under Windows MAX_PATH (260 chars)
dir.create(tempdir(), recursive = TRUE, showWarnings = FALSE)
tmp_zip <- tempfile(pattern = "acc_", fileext = ".zip")

googledrive::drive_download(file = zip_match[1, ], path = tmp_zip, overwrite = TRUE)

zip_contents <- utils::unzip(tmp_zip, list = TRUE)
csv_entries  <- zip_contents$Name[
  grepl("\\.csv$", zip_contents$Name, ignore.case = TRUE) &
    !grepl("(^|/)__MACOSX/|(^|/)\\._", zip_contents$Name)
]

if (length(csv_entries) == 0) {
  unlink(tmp_zip)
  stop("No CSV file found inside archive: ", target_zip, call. = FALSE)
}

exact_csv <- csv_entries[tolower(basename(csv_entries)) == tolower(target_csv)]
csv_in_zip <- if (length(exact_csv) >= 1) {
  exact_csv[1]
} else if (length(csv_entries) == 1) {
  csv_entries[1]
} else {
  unlink(tmp_zip)
  stop(
    "Multiple CSV files found in '", target_zip, "' and none matched '", target_csv, "': ",
    paste(csv_entries, collapse = ", "),
    call. = FALSE
  )
}

# Read directly from the zip connection (avoids extracting long filenames to disk)
sub <- readr::read_csv(
  unz(tmp_zip, csv_in_zip),
  guess_max = 100000,
  show_col_types = FALSE
)

# Clean up the temporary zip file now that the data is in memory
unlink(tmp_zip)

##### print DatasetID and AccessionID #####
print(unique(sub$DatasetID))
print(unique(sub$AccessionID))
print(dim(sub))

##### clean up #####
## list of all objects
all_objects <- ls()

## set what you want to keep
to_keep <- c("filt", "sub")

## remove unwanted objects
rm(list = setdiff(all_objects, to_keep))

## garbage collection
rm(all_objects)
rm(to_keep)
gc()



