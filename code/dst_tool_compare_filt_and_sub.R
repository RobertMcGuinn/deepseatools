##### Header #####
## author: Robert P. McGuinn, robert.mcguinn@noaa.gov, rpm@alumni.duke.edu
## startdate: YYYYMMDD
## purpose: compare values in the NDB with the current accession for the purposes of alignment

##### linkage #####
current_file <- rstudioapi::getSourceEditorContext()$path
filename <- basename(current_file)
print(filename)
github_path <- 'https://github.com/RobertMcGuinn/deepseatools/blob/master/code/'
github_link <- paste(github_path, filename, sep = '')
# browseURL(github_link)

##### packages #####
library(dplyr)
library(tidyr)

##### paramters #####
field <- "IdentificationQualifier"
dataset <- "MCMI_Benthic_Survey"

##### create comparison table #####
list(filt = filt, sub = sub) %>%
  lapply(\(df) {
    df %>%
      filter(DatasetID == dataset) %>%
      select(all_of(field))
  }) %>%
  bind_rows(.id = "source") %>%
  count(source, .data[[field]]) %>%
  pivot_wider(names_from = source, values_from = n, values_fill = 0) %>%
  print()
