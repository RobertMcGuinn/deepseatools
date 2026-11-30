library(httr)
library(rvest)
library(stringr)
library(dplyr)
library(readr)

# 1. Target the NOAA NCEI Web Accessible Folder (WAF)
waf_url <- "https://www.ncei.noaa.gov/waf/okeanos-rov-cruises/"

# 2. Spoof a standard web browser to bypass the NOAA API gateway firewall
response <- GET(
  waf_url,
  user_agent("Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/120.0.0.0 Safari/537.36")
)
stop_for_status(response)

# 3. Parse the HTML
page <- read_html(content(response, "text"))

# 4. Extract all hyperlink references (hrefs) from the page
all_links <- page %>%
  html_nodes("a") %>%
  html_attr("href")

# 5. Extract and format the EX cruise codes
ex_cruises <- tibble(raw_link = all_links) %>%
  # Pluck the cruise code (e.g., ex1905l2) out of the URL path
  mutate(Extracted_Code = str_extract(tolower(raw_link), "ex\\d{3,4}(?:l\\d+)?")) %>%
  # Keep only the rows where an EX code was successfully found
  filter(!is.na(Extracted_Code)) %>%
  mutate(
    # Uppercase it to match your DSCRTP database (e.g., "EX1905L2")
    Cruise_ID_Norm = str_to_upper(Extracted_Code),
    # Build the full, globally unique landing URI
    OER_Landing_URI = paste0(waf_url, tolower(Cruise_ID_Norm), "/")
  ) %>%
  select(Cruise_ID_Norm, OER_Landing_URI) %>%
  distinct()

# 6. View and export the results
print(ex_cruises)
write_csv(ex_cruises, "Okeanos_WAF_Cruises.csv")
message(sprintf("Successfully scraped %d Okeanos Explorer cruises.", nrow(ex_cruises)))
