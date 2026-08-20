#### 01.2_get_NHS_CCG_patient_numbers.R ####
"
Download CCG/SICBL code and number of patients from the NHS.
Sort into table which includes ccg_id and ccg_code columns.
Requires:
  Internet connection

Outputs
  ./data-source/NHS_ccg_all_years.csv

NOTES:
  - Final line clears all variables in the workspace except pre-existing variables and 'NHS_ccg_all_years'.


TWO STRUCTURAL CHANGES ACROSS THIS RANGE, mirroring what 01.1 and 01.4 also
had to handle:

1. FILE FORMAT: 2020-2022 are plain CSVs, downloadable directly from a URL.
   2023-2025 are ZIP files that need downloading and unzipping first.
   Branching below is done by YEAR VALUE, not row position, to avoid a bug
   I hit in 01.4 (row-position branching silently breaks if the table is
   ever trimmed/reordered later).

2. ORGANISATION TYPE: CCGs were abolished 1 July 2022, replaced by Sub-ICB
   Locations -- same transition documented in 01.1. This means:
     - 2020, 2021, April 2022: org type in the raw file is 'CCG'
     - 2023, 2024, 2025: org type in the raw file is 'SUB_ICB_LOCATION'
       (VERIFIED against the actual 2023 file -- 106 distinct codes,
       matching the known SICBL count from 01.1).
   Output columns are still named ccg_code/ccg_id throughout for consistency
   with 01.1's output and for easy joining -- just be aware that for
   2023-2025 rows, these columns actually hold Sub-ICB Location codes/ids,
   not CCG ones.

Code retrieves org codes and corresponding number of patients from NHS Digital.

2020 April:
https://digital.nhs.uk/data-and-information/publications/statistical/patients-registered-at-a-gp-practice/april-2020
2021 April:
https://digital.nhs.uk/data-and-information/publications/statistical/patients-registered-at-a-gp-practice/april-2021
2022 April:
https://digital.nhs.uk/data-and-information/publications/statistical/patients-registered-at-a-gp-practice/april-2022
2023 April:
https://digital.nhs.uk/data-and-information/publications/statistical/patients-registered-at-a-gp-practice/april-2023
2024 April:
https://digital.nhs.uk/data-and-information/publications/statistical/patients-registered-at-a-gp-practice/april-2024
2025 April:
https://digital.nhs.uk/data-and-information/publications/statistical/patients-registered-at-a-gp-practice/april-2025
"

#### Import libraries ####
library(tidyverse)

#### Workspace setup ####
existing_vars = ls()

filedir <- dirname(rstudioapi::getSourceEditorContext()$path)
setwd(filedir)
getwd()

if (!dir.exists("./data")) {
  dir.create("./data")
}
if (!dir.exists("./data-source")) {
  dir.create("./data-source")
}
if (!dir.exists("./data-source/NHS_ccg_patients")) {
  dir.create("./data-source/NHS_ccg_patients")
}

# Create a dataframe which includes URLs and dates
ccg_codes_df <- data.frame(
  date = c("2020-04", "2021-04", "2022-04", "2023-04", "2024-04", "2025-04"),
  url = c(
    "https://files.digital.nhs.uk/98/764116/gp-reg-pat-prac-quin-age.csv",
    "https://files.digital.nhs.uk/9C/54B8FC/gp-reg-pat-prac-quin-age.csv",
    "https://files.digital.nhs.uk/CA/3F03AD/gp-reg-pat-prac-quin-age.csv",
    "https://files.digital.nhs.uk/47/FAF030/gp-reg-pat-prac-quin-age.zip",
    "https://files.digital.nhs.uk/87/BC9D77/gp-reg-pat-prac-quin-age.zip",
    "https://files.digital.nhs.uk/43/1AEFAA/gp-reg-pat-prac-quin-age.zip"),
  file_name = c(
    "gp-reg-pat-prac-quin-age-2020.csv",
    "gp-reg-pat-prac-quin-age-2021.csv",
    "gp-reg-pat-prac-quin-age-2022.csv",
    "gp-reg-pat-prac-quin-age-2023.zip",
    "gp-reg-pat-prac-quin-age-2024.zip",
    "gp-reg-pat-prac-quin-age-2025.zip"),
  is_zip = c(FALSE, FALSE, FALSE, TRUE, TRUE, TRUE)   # branch by this, not row number
)

# Desired columns.
# LHS = colnames seen in 2017-2020-era files
# RHS = colnames seen in 2021+ files (CCG or SICBL org type, same column names either way)
cols_ccg_codes <- c("ONS_CCG_CODE", "ONS_CODE")
cols_ccg_ids   <- c("CCG_CODE", "ORG_CODE")
cols_n_pats    <- c("TOTAL_ALL", "ALL_ALL")

# Loop through each link collecting data and appending to NHS_ccg_all dataframe
for (row_n in 1:dim(ccg_codes_df)[1]){
  
  if (!ccg_codes_df$is_zip[row_n]) {
    # Plain CSV, read directly from URL
    NHS_ccg_current <- read.csv(url(ccg_codes_df$url[row_n]))
  } else {
    # ZIP file: download, unzip, read, clean up
    zip_dir <- paste0("./data-source/NHS_ccg_patients/", ccg_codes_df$file_name[row_n])
    out_dir <- strsplit(zip_dir, ".zip")[[1]]
    
    download.file(ccg_codes_df$url[row_n], zip_dir, mode = "wb")
    unzipped_files <- unzip(zip_dir, exdir = out_dir)
    file.remove(zip_dir)
    
    # Assumes exactly one csv inside -- check unzipped_files manually first
    # time if this errors (see note below).
    NHS_ccg_current <- read.csv(unzipped_files[1])
  }
  
  # CHECK before trusting the filter below -- confirm the actual ORG_TYPE
  # value used for SICBL rows in 2023-2025 files.
  # VERIFIED against the actual 2023 file: the value is "SUB_ICB_LOCATION",
  # not "SICBL" as first guessed. Distinct SUB_ICB_LOCATION codes = 106,
  # matching the known SICBL count confirmed in 01.1.
  org_type_filter <- case_when(
    ccg_codes_df$date[row_n] < "2023-04" ~ "CCG",
    ccg_codes_df$date[row_n] %in% c("2023-04", "2024-04") ~ "SUB_ICB_LOCATION",
    ccg_codes_df$date[row_n] == "2025-04" ~ "SUB_ICB_LOCATION_CODE",
    TRUE ~ NA_character_
  )
  
  NHS_ccg_current <- NHS_ccg_current %>%
    filter(ORG_TYPE == org_type_filter) %>%
    pivot_wider(id_cols = c(ORG_CODE, ONS_CODE),
                names_from = c(SEX, AGE_GROUP_5),
                values_from = NUMBER_OF_PATIENTS)
  
  # Rename the columns and add the date
  NHS_ccg_current <- NHS_ccg_current %>%
    select(colnames(NHS_ccg_current)[colnames(NHS_ccg_current) %in%
                                       c(cols_ccg_codes, cols_ccg_ids, cols_n_pats)]) %>%
    mutate(date = ccg_codes_df$date[row_n]) %>%
    rename(ccg_code = any_of(cols_ccg_codes),
           ccg_id   = any_of(cols_ccg_ids),
           number_of_patients = any_of(cols_n_pats))
  
  # Join to the main df (or create if first)
  if (exists("NHS_ccg_all_years")) {
    NHS_ccg_all_years <- rbind(NHS_ccg_all_years, NHS_ccg_current)
  } else {
    NHS_ccg_all_years <- NHS_ccg_current
  }
}

file_dir <- "./data-source/NHS_ccg_all_years.csv"
write_csv(NHS_ccg_all_years, file = file_dir)

rm(list=setdiff(ls(), c(existing_vars, "NHS_ccg_all_years")))