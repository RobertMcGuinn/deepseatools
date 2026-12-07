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

##### Parameters #####
qa_env <- new.env(parent = globalenv())

## change the accession ID and the 'current' drive folder
acc_id       <- "20261203-1_MCMI_Benthic_Survey_161548"
drive_folder <- "https://drive.google.com/drive/folders/18UPfTung60-Q2Lld-yo2EaQTIZ8CwaLD"

report_path <- rmarkdown::render(
  input       = "code/dst_report_accession_qa_dashboard.Rmd",
  output_dir  = "C:/rworking/deepseatools/reports",
  output_file = paste0(acc_id, "_QA_Report.docx"),
  params      = list(
    accession_id = acc_id,
    drive_folder = drive_folder
  ),
  envir       = qa_env
)

##### Push finished report to Google Drive #####
uploaded_file <- googledrive::drive_put(
  media = report_path,
  path  = googledrive::as_id(drive_folder),
  name  = basename(report_path)
)

message("Report uploaded to Drive: ", uploaded_file$name)
