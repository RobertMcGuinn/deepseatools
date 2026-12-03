##### Header #####
## Author: Robert McGuinn (NOAA-NMFS-OHC-DSCRTP)
## Started: 2020-09-21
## Updated: Parameterized runner with environment isolation and batch support

##### Packages #####
library(googledrive)
library(googlesheets4)
library(rmarkdown)

##### Configuration #####
auth_email  <- "robert.mcguinn@noaa.gov"
secrets_dir <- normalizePath(".secrets", mustWork = FALSE)

##### Authentication #####
## Authenticate using cached OAuth token. If no browser opens, cached auth succeeded.
gs4_auth(cache = secrets_dir, email = auth_email)
drive_auth(cache = secrets_dir, email = auth_email)

##### Render & Upload (set parameters first) #####
acc_id       <- "20261201-2_NOAA_EX2502_2025_161400"
drive_folder <- "https://drive.google.com/drive/folders/1fA6NR803-Wls0piTpjudG_bKOty-VD4B"

report_path <- rmarkdown::render(
  input       = "code/dst_report_accession_qa_dashboard.Rmd",
  output_dir  = "C:/rworking/deepseatools/reports",
  output_file = paste0(acc_id, "_QA_Report.docx"),
  params      = list(
    accession_id = acc_id,
    drive_folder = drive_folder
  ),
  envir       = new.env(parent = globalenv())
)

##### Push finished report to Google Drive #####
uploaded_file <- googledrive::drive_put(
  media = report_path,
  path  = googledrive::as_id(drive_folder),
  name  = basename(report_path)
)

message("Report uploaded to Drive: ", uploaded_file$name)
