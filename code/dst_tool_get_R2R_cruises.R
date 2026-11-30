library(httr)
library(jsonlite)
library(dplyr)
library(readr)

# 1. Fetch the cruise vocabulary from the R2R OAS3 API
response <- GET("https://service.rvdata.us/api/vocabulary/type/cruise", accept_json())
stop_for_status(response)

# 2. Parse the JSON payload
r2r_json <- fromJSON(content(response, as = "text", encoding = "UTF-8"), flatten = TRUE)

# 3. Extract the data array regardless of JSON wrapping structure
if (is.data.frame(r2r_json)) {
  raw_data <- as_tibble(r2r_json)
} else if (is.list(r2r_json) && "data" %in% names(r2r_json)) {
  raw_data <- as_tibble(r2r_json$data)
} else {
  raw_data <- tibble(cruise_id = unlist(r2r_json))
}

# 4. Isolate the cruise names (IDs) and mint their canonical URIs
r2r_uris <- raw_data %>%
  transmute(
    cruise_id = if("cruise_id" %in% names(.)) cruise_id else if("term" %in% names(.)) term else .[[1]],
    uri = paste0("https://www.rvdata.us/search/cruise/", cruise_id)
  ) %>%
  filter(!is.na(cruise_id)) %>%
  distinct()

# 5. Export to a clean lookup table
write_csv(r2r_uris, "R2R_Cruise_URIs.csv")
message(sprintf("Successfully downloaded %d cruise URIs from R2R.", nrow(r2r_uris)))
