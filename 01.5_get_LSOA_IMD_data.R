#### 01.5_get_LSOA_IMD_data.R ####
"
Download IMD data. Sort table for output which includes columns for:
lsoa_id, IMD_decile_rank, IMD_rank, IMD_P_rank.
Requires:
  Internet connection

Outputs
  ./data/IMD_all.csv
NOTES:
UPDATED to IMD2025 (2021 LSOA-coded)
IMD2025 uses 2021 LSOA boundaries, NOT the 2011 boundaries used by 01.4's
patient data -- a crosswalk step is needed in 02.0 before this can be joined
to categories_lsoa. See 02.0_section7a_crosswalk_addition.R.
Data from:
https://www.gov.uk/government/statistics/english-indices-of-deprivation-2025

Sheet name in the downloaded file is 'IMD25' (not 'IMD2025').
Column 6 (IMD decile) has a genuinely truncated header in the source file
itself (missing closing bracket/'s') -- renaming by position instead of
exact text to avoid depending on that oddity.
"
setwd("")

library(tidyverse)
library(readxl)

existing_vars = ls()
filedir <- dirname(rstudioapi::getSourceEditorContext()$path)
setwd(filedir)
getwd()

if (!dir.exists("./data-source/IMD")) {
  dir.create("./data-source/IMD", recursive = TRUE)
}

imd_url <- "https://assets.publishing.service.gov.uk/media/691dece32c6b98ecdbc500d5/File_1_IoD2025_Index_of_Multiple_Deprivation.xlsx"
imd_path <- "./data-source/IMD/IMD2025_Index_of_Multiple_Deprivation.xlsx"
download.file(imd_url, imd_path, mode = "wb")

IMD <- read_excel(imd_path, sheet = "IMD25")

IMD_all <- IMD %>%
  rename(
    lsoa_id = 1,
    IMD_rank = 5,
    IMD_decile_rank = 6
  ) %>%
  mutate(IMD_P_rank = ntile(IMD_rank, 100)) %>%
  select(lsoa_id, IMD_rank, IMD_decile_rank, IMD_P_rank)

write_csv(IMD_all, file = "./data/IMD_all.csv")

rm(list=setdiff(ls(), c(existing_vars, "IMD_all")))