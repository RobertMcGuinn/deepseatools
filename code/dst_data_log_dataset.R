##### packages #####
library(tidyverse)
library(googledrive)
library(httr)
library(jsonlite)
library(readr)
library(readxl)

##### parameters #####
# Define the local file you want to upload and load
local_filename <- "2025_MCMI_Coral_Sponge_records.csv"
date_received <- 20261110
received_from <- 'Anne Simpson <Anne.Simpson@maine.gov>'

# FIX: Added a fallback so the script doesn't crash if run outside of RStudio (e.g., command line)
if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
  current_file_path <- rstudioapi::getSourceEditorContext()$path
} else {
  current_file_path <- getwd()
  warning("Not running in RStudio GUI. Using working directory. Filename extraction may be generic.")
}

code_dir <- dirname(current_file_path)
extracted_name <- sub(".*dst_data_(.*)\\.R$", "\\1", current_file_path)
# Failsafe if the regex doesn't match anything
if (extracted_name == current_file_path) extracted_name <- "Manual_Data_Upload"
issue_title <- extracted_name

## these values can stay the same
redmine_project_id <- 'qa'
redmine_tracker_id <- 28
redmine_target_version_id <- 423

# FIX: Hardcoded the exact Folder ID to prevent googledrive::as_id() from choking on the URL resource key
google_parent_folder_id <- "0B9c2c_XdhpFBfkFiQkxxZGlTeEEya3g3QkpsVTVqeGRPSjZqVEZDVkI0M1ZteU43eC1tN1E"
redmine_api_key <- Sys.getenv("REDMINE_KEY")
redmine_url <- "https://vlab.noaa.gov/redmine/issues.json"

# Automatically find the 'indata' folder one level up from your 'code' folder
indata_dir <- file.path(dirname(code_dir), "indata")
local_filepath <- file.path(indata_dir, local_filename)

##### authenticate #####
drive_auth(cache = ".secrets", email = "robert.mcguinn@noaa.gov")

##### create google drive folder & subfolders #####
# 1. Create the main parent folder
new_folder <- drive_mkdir(
  name = extracted_name,
  path = as_id(google_parent_folder_id)
)
print(paste("Successfully created Google Drive folder. ID:", new_folder$id))

# 2. Create the 'original' and 'current' subfolders inside the new folder
folder_original <- drive_mkdir(
  name = "original",
  path = new_folder
)

folder_current <- drive_mkdir(
  name = "current",
  path = new_folder
)
print("Successfully created 'original' and 'current' subfolders.")

##### create redmine issue #####
# 1. Construct the direct Google Drive URL using the new folder's ID
drive_url <- paste0("https://drive.google.com/drive/folders/", new_folder$id)

# 2. Format the description using Markdown: [Text](URL)
markdown_description <- paste0(
  "Date received: ", date_received, "\n",
  "Submitted by: ", received_from, "\n",
  "Drive Folder: ", drive_url)

# 3. Create the payload
issue_payload <- list(
  issue = list(
    project_id = redmine_project_id,
    tracker_id = redmine_tracker_id,
    fixed_version_id = redmine_target_version_id,
    subject = issue_title,
    description = markdown_description
  )
)

# POST = Create
response <- POST(
  url = redmine_url,
  add_headers("X-Redmine-API-Key" = redmine_api_key),
  body = issue_payload,
  encode = "json"
)

##### check redmine response & create google doc link #####
if (status_code(response) == 201) {

  # 1. Grab the raw text response
  raw_text <- content(response, "text", encoding = "UTF-8")

  # DEBUG: Print the raw server payload to the console so we can see what NOAA sent back
  cat("\n--- RAW REDMINE RESPONSE ---\n")
  print(raw_text)
  cat("----------------------------\n")

  new_issue <- jsonlite::fromJSON(raw_text)

  # 2. Smart Extraction: Check both common locations for the ID
  if ("issue" %in% names(new_issue) && "id" %in% names(new_issue$issue)) {
    new_issue_id <- as.character(new_issue$issue$id)
  } else if ("id" %in% names(new_issue)) {
    new_issue_id <- as.character(new_issue$id)
  } else {
    # 3. Failsafe: If the JSON structure is totally weird, just regex the number out of the raw text
    match_str <- regmatches(raw_text, regexpr('"id":\\s*[0-9]+', raw_text))
    new_issue_id <- gsub('[^0-9]', '', match_str)
  }

  cat("\nSUCCESS! Extracted Task ID:", new_issue_id, "\n")

  # 4. Reconstruct the ticket URL using our safely extracted ID
  ticket_url <- paste0("https://vlab.noaa.gov/redmine/issues/", new_issue_id)

  # 5. Create a temporary local text file
  temp_doc <- tempfile(fileext = ".txt")
  writeLines(
    c("Redmine Tracking Issue:",
      ticket_url),
    temp_doc
  )

  # 6. Upload the text file and convert to Google Doc
  link_doc <- drive_upload(
    media = temp_doc,
    path = new_folder,
    name = "redmine_link",
    type = "document"
  )

  print(paste("Successfully created 'redmine_link' Google Doc. ID:", link_doc$id))

} else {
  print("Failed to create Redmine issue. Google Doc link was skipped. Error details:")
  print(status_code(response))
  print(content(response, "text", encoding = "UTF-8"))
  # If the ticket creation fails, we need to stop so manual variables aren't missing later
  stop("Halting execution: Redmine ticket creation failed.")
}

##### upload original data to google drive #####
# Check if the local file actually exists before trying to upload
if (!file.exists(local_filepath)) {
  stop(paste("Could not find the local file at:", local_filepath))
}

# Upload the file directly into the 'original' subfolder we created earlier
uploaded_file <- drive_upload(
  media = local_filepath,
  path = folder_original,
  name = local_filename
)
print(paste("Successfully uploaded", uploaded_file$name, "to Google Drive."))


##### load data to 'sub' for manual inspection #####
# Detect the file extension and load it into the 'sub' dataframe
if (grepl("\\.tsv$|\\.txt$", local_filename, ignore.case = TRUE)) {
  sub <- read_tsv(local_filepath)
} else if (grepl("\\.csv$", local_filename, ignore.case = TRUE)) {
  sub <- read_csv(local_filepath)
} else if (grepl("\\.xlsx?$|\\.xls$", local_filename, ignore.case = TRUE)) {
  sub <- read_excel(local_filepath)
} else {
  stop("Unsupported file extension. Please ensure the local file is a TSV, CSV, or Excel file.")
}

print(paste("Successfully loaded 'sub' into R with", nrow(sub), "rows and", ncol(sub), "columns."))


##### ------ manual process below this line ----- #####
##### (manual) decide on careful rename google drive folder & redmine issue name after initial inspection #####
# manual inspection
if("ObservationDate" %in% names(sub)) table(sub$ObservationDate)
if("Vessel" %in% names(sub)) table(sub$Vessel)
if("SurveyID" %in% names(sub)) table(sub$SurveyID)

# FIX: 'filt' changed to 'sub', and checking if DatasetID actually exists in the data
if("DatasetID" %in% names(sub)) {
  sub %>% filter(grepl('MCMI', DatasetID)) %>% pull(DatasetID) %>% unique()
} else {
  message("Note: 'DatasetID' column not found in this dataset.")
}

# FIX: Swapped 'current_issue_id' for the correctly defined 'new_issue_id'
updated_name <- paste0('MCMI_Benthic_Survey_', new_issue_id)
updated_name

##### Rename the main Google Drive Folder #####
# We pass the 'new_folder' object we created earlier directly into drive_rename
renamed_folder <- drive_rename(
  file = new_folder,
  name = updated_name
)
message(sprintf("Successfully renamed Google Drive folder to: %s", renamed_folder$name))

# 2. Rename the Redmine Issue
# FIX: Hardcoding new_issue_id here ensures it doesn't break if the raw JSON parsed weirdly earlier
issue_update_url <- paste0("https://vlab.noaa.gov/redmine/issues/", new_issue_id, ".json")

# Create the payload with just the field(s) we want to change
update_payload <- list(
  issue = list(
    subject = updated_name
  )
)

# Use PUT to update an existing resource in Redmine
update_response <- PUT(
  url = issue_update_url,
  add_headers("X-Redmine-API-Key" = redmine_api_key),
  body = update_payload,
  encode = "json"
)

# FIX: Added status check for the issue rename
if (status_code(update_response) %in% c(200, 204)) {
  message("Successfully renamed Redmine ticket.")
} else {
  warning("Failed to rename Redmine ticket.")
}

##### add standard checklist items #####
# Define the checklist items you want to add
checklist_items <- c(
  "mcguinn: log dataset",
  "sallis: initial conformation",
  "sallis: download and host images if available",
  paste('sallis: set AccessionID and file name to:', updated_name),
  paste('sallis: set DatasetID to:', sub("_[^_]+$", "", updated_name))
)

# Loop through and use the plugin's dedicated endpoint for existing issues
# Note: is_done must be the integer 0, not the boolean FALSE
for (item in checklist_items) {
  checklist_payload <- list(
    checklist = list(
      subject = item,
      is_done = 0
    )
  )

  response <- POST(
    url = paste0("https://vlab.noaa.gov/redmine/issues/", new_issue_id, "/checklists.json"),
    add_headers("X-Redmine-API-Key" = redmine_api_key),
    body = checklist_payload,
    encode = "json"
  )

  if (status_code(response) %in% c(200, 201, 204)) {
    message(paste("Added checklist item:", item))
  } else {
    warning(paste("Failed to add checklist item:", item, "| Status:", status_code(response)))
  }
}
##### open browser tabs #####
# 1. Construct the human-readable Redmine URL (no .json extension)
# FIX: Swapped 'current_issue_id' for 'new_issue_id'
redmine_browser_url <- paste0("https://vlab.noaa.gov/redmine/issues/", new_issue_id)

# 2. Open the Redmine issue
browseURL(redmine_browser_url)

# 3. Pause for a second to let the browser catch up
Sys.sleep(1)

# 4. Open the Google Drive folder using the URL you created earlier
browseURL(drive_url)

message("Browser tabs opened for Redmine and Google Drive.")
