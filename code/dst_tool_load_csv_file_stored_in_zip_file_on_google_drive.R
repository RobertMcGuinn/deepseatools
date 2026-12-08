##### Header #####
## author: Robert P. McGuinn, robert.mcguinn@noaa.gov, rpm@alumni.duke.edu
## startdate: 20261207
## purpose: load a CSV file stored inside a zip file on Google Drive (with encoding normalization)

##### parameters #####
accession_id <- "20261203-0_New_Records_THourigan_161590"
drive_folder <- "https://drive.google.com/drive/folders/1vWycrNhl93i64owqhCtbB_xtj7hVEyfV"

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

##### encoding helper #####
normalize_csv_to_utf8 <- function(csv_path) {
  csv_size <- file.info(csv_path)$size
  if (is.na(csv_size) || csv_size == 0) {
    stop("Extracted CSV file is empty (0 bytes).", call. = FALSE)
  }

  raw_bytes <- readBin(csv_path, what = "raw", n = csv_size)
  n_bytes   <- length(raw_bytes)
  modified  <- FALSE
  bom_enc   <- NULL

  # 1. Detect and strip Byte Order Marks (check 4-byte UTF-32 before 2-byte UTF-16)
  if (n_bytes >= 4L && identical(raw_bytes[1:4], as.raw(c(0xFF, 0xFE, 0x00, 0x00)))) {
    bom_enc   <- "UTF-32LE"
    raw_bytes <- raw_bytes[-(1:4)]
  } else if (n_bytes >= 4L && identical(raw_bytes[1:4], as.raw(c(0x00, 0x00, 0xFE, 0xFF)))) {
    bom_enc   <- "UTF-32BE"
    raw_bytes <- raw_bytes[-(1:4)]
  } else if (n_bytes >= 3L && identical(raw_bytes[1:3], as.raw(c(0xEF, 0xBB, 0xBF)))) {
    message("Stripped UTF-8 BOM from CSV.")
    raw_bytes <- raw_bytes[-(1:3)]
    modified  <- TRUE
  } else if (n_bytes >= 2L && identical(raw_bytes[1:2], as.raw(c(0xFF, 0xFE)))) {
    bom_enc   <- "UTF-16LE"
    raw_bytes <- raw_bytes[-(1:2)]
  } else if (n_bytes >= 2L && identical(raw_bytes[1:2], as.raw(c(0xFE, 0xFF)))) {
    bom_enc   <- "UTF-16BE"
    raw_bytes <- raw_bytes[-(1:2)]
  }

  if (length(raw_bytes) == 0L) {
    stop("CSV file contains only a Byte Order Mark and no data.", call. = FALSE)
  }

  # 2. Transcode UTF-16 / UTF-32 if indicated by BOM
  if (!is.null(bom_enc)) {
    message("Detected ", bom_enc, " BOM; converting CSV to UTF-8.")
    utf8_raw <- stringi::stri_encode(raw_bytes, from = bom_enc, to = "UTF-8", to_raw = TRUE)[[1]]
    writeBin(utf8_raw, csv_path)
    return(invisible("UTF-8"))
  }

  # 3. Handle NUL bytes (BOM-less UTF-16/32 vs. stray NUL bytes from corrupted exports)
  if (any(raw_bytes == as.raw(0x00))) {
    guesses <- readr::guess_encoding(raw_bytes, threshold = 0)
    top_enc <- if (nrow(guesses) > 0) guesses$encoding[1] else ""
    if (grepl("^UTF-(16|32)", top_enc, ignore.case = TRUE)) {
      message("Detected BOM-less ", top_enc, "; converting CSV to UTF-8.")
      utf8_raw <- stringi::stri_encode(raw_bytes, from = top_enc, to = "UTF-8", to_raw = TRUE)[[1]]
      writeBin(utf8_raw, csv_path)
      return(invisible("UTF-8"))
    } else {
      nul_count <- sum(raw_bytes == as.raw(0x00))
      message("Removed ", nul_count, " stray NUL byte(s) from CSV.")
      raw_bytes <- raw_bytes[raw_bytes != as.raw(0x00)]
      modified  <- TRUE
    }
  }

  # 4. Validate UTF-8 across the entire file (avoids false positives from small samples)
  if (stringi::stri_enc_isutf8(raw_bytes)) {
    if (modified) writeBin(raw_bytes, csv_path)
    message("Verified CSV encoding: valid UTF-8 across entire file.")
    return(invisible("UTF-8"))
  }

  # 5. Non-UTF-8 bytes present: detect fallback encoding across full byte stream
  if (modified) writeBin(raw_bytes, csv_path)
  guesses <- readr::guess_encoding(raw_bytes, threshold = 0)
  cands   <- guesses$encoding[!toupper(guesses$encoding) %in% c("UTF-8", "ASCII")]
  fallback_enc <- if (length(cands) > 0) cands[1] else "windows-1252"

  # Upgrade ISO-8859-1 to windows-1252 (superset covering Excel smart quotes, dashes, etc.)
  if (toupper(fallback_enc) %in% c("ISO-8859-1", "LATIN1")) {
    fallback_enc <- "windows-1252"
  }

  # 6. Distinguish mixed encoding (valid UTF-8 + stray legacy lines) from pure legacy files
  raw_lines <- readr::read_lines_raw(csv_path)
  is_utf8   <- stringi::stri_enc_isutf8(raw_lines)
  is_ascii  <- stringi::stri_enc_isascii(raw_lines)

  if (any(is_utf8 & !is_ascii) && any(!is_utf8)) {
    message(
      "Detected mixed encoding (UTF-8 + ", fallback_enc, "); repairing ",
      sum(!is_utf8), " non-UTF-8 line(s)."
    )
    raw_lines[!is_utf8] <- stringi::stri_encode(
      raw_lines[!is_utf8],
      from   = fallback_enc,
      to     = "UTF-8",
      to_raw = TRUE
    )
    fixed_lines <- vapply(raw_lines, rawToChar, character(1))
    Encoding(fixed_lines) <- "UTF-8"
    readr::write_lines(fixed_lines, csv_path)
  } else {
    message("Detected CSV encoding: ", fallback_enc, "; converting to UTF-8.")
    utf8_raw <- stringi::stri_encode(raw_bytes, from = fallback_enc, to = "UTF-8", to_raw = TRUE)[[1]]
    writeBin(utf8_raw, csv_path)
  }

  invisible("UTF-8")
}

##### load dataset to 'sub' dataframe #####
acc_id_clean <- sub("\\.(zip|csv)$", "", accession_id, ignore.case = TRUE)
target_zip   <- stringi::stri_trans_nfc(paste0(acc_id_clean, ".zip"))
target_csv   <- stringi::stri_trans_nfc(paste0(acc_id_clean, ".csv"))

# List items in the parameterized Google Drive folder (NFC-normalized for macOS/Windows parity)
folder_items <- googledrive::drive_ls(googledrive::as_id(drive_folder))
zip_match    <- folder_items |>
  filter(stringi::stri_trans_nfc(name) == target_zip)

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

# Use short temp filenames directly in tempdir() to stay well under Windows MAX_PATH (260 chars)
dir.create(tempdir(), recursive = TRUE, showWarnings = FALSE)
tmp_zip <- tempfile(pattern = "acc_", fileext = ".zip")
tmp_csv <- tempfile(pattern = "acc_", fileext = ".csv")

sub <- tryCatch({
  googledrive::drive_download(file = zip_match[1, ], path = tmp_zip, overwrite = TRUE)

  zip_contents <- utils::unzip(tmp_zip, list = TRUE)

  # Sanitize zip member names for regex/case matching while keeping raw names for unz()
  raw_names  <- zip_contents$Name
  safe_names <- stringi::stri_trans_nfc(iconv(raw_names, from = "", to = "UTF-8", sub = "byte"))

  keep_idx <- grepl("\\.csv$", safe_names, ignore.case = TRUE) &
    !grepl("(^|/)__MACOSX/|(^|/)\\._", safe_names)

  csv_entries      <- raw_names[keep_idx]
  csv_entries_safe <- safe_names[keep_idx]

  if (length(csv_entries) == 0) {
    stop("No CSV file found inside archive: ", target_zip, call. = FALSE)
  }

  exact_idx <- which(tolower(basename(csv_entries_safe)) == tolower(target_csv))
  csv_in_zip <- if (length(exact_idx) >= 1) {
    csv_entries[exact_idx[1]]
  } else if (length(csv_entries) == 1) {
    csv_entries[1]
  } else {
    stop(
      "Multiple CSV files found in '", target_zip, "' and none matched '", target_csv, "': ",
      paste(csv_entries_safe, collapse = ", "),
      call. = FALSE
    )
  }

  # Stream raw bytes from zip to short temp path (avoids OS locale text mode & MAX_PATH issues)
  in_con  <- unz(tmp_zip, csv_in_zip, open = "rb")
  out_con <- file(tmp_csv, open = "wb")
  tryCatch({
    repeat {
      buf <- readBin(in_con, what = "raw", n = 4L * 1024L^2)
      if (length(buf) == 0L) break
      writeBin(buf, out_con)
    }
  }, finally = {
    close(in_con)
    close(out_con)
  })

  # Normalize file encoding on disk to clean UTF-8, then parse
  normalize_csv_to_utf8(tmp_csv)

  df <- readr::read_csv(
    tmp_csv,
    locale         = readr::locale(encoding = "UTF-8"),
    guess_max      = 100000,
    show_col_types = FALSE
  )

  # Strip any quoted residual BOM from column headers and normalize names + values to UTF-8 NFC
  names(df) <- stringi::stri_trans_nfc(sub("^\ufeff", "", enc2utf8(names(df))))

  df <- df |>
    dplyr::mutate(
      dplyr::across(
        dplyr::where(is.character),
        ~ stringi::stri_trans_nfc(enc2utf8(.x))
      )
    )

  # Flag pre-existing replacement characters (\uFFFD) already baked into the contributor upload
  bad_cols <- names(df)[purrr::map_lgl(
    df,
    ~ is.character(.x) && any(grepl("\ufffd", .x, fixed = TRUE), na.rm = TRUE)
  )]
  if (length(bad_cols) > 0) {
    warning(
      "Uploaded CSV already contains replacement characters (U+FFFD) in column(s): ",
      paste(bad_cols, collapse = ", "),
      call. = FALSE
    )
  }

  df
}, finally = {
  unlink(c(tmp_zip, tmp_csv))
})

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


##### set diff for DatasetID #####
intersect(filt$DatasetID, sub$DatasetID)
