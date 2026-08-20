#### 02.0_calculate_ADHD_measures.R ####
"
Merges prescribing data with practice/geography/demographic data and calculates
the ADHD prescribing measures defined in the project brief, at LSOA level,
matched to IMD2025 deprivation deciles.

STRUCTURE:
  1. Load data
  2. Classify BNF codes (drug type, MR vs IR, named shortage-affected products)
  3. Build a practice-date scaffold (which practices were open which months)
  4. Aggregate prescribing to practice-month level
  5. Weight and aggregate up to LSOA level (population-weighted, 2011 LSOAs)
  6. Calculate the prescribing measures
  7. Crosswalk 2011 LSOA codes to 2021 codes, re-aggregate merges, join IMD2025
  8. Combine and export

  Two structural additions, both needed before 03.0's figures can be rebuilt
  in the broad-to-granular narrative requested:

  (a) Amphetamine-type SPLIT into its two real drugs, kept separate
      throughout rather than combined. is_amphetamine is KEPT (for backward
      compatibility with amphetamine_share, still used in some existing
      figures) but is_lisdexamfetamine and is_dexamfetamine are now also
      available everywhere is_amphetamine is. Dexamfetamine was NOT on the
      DHSC shortage list, so it's usable directly as an untreated comparator
      -- no shortage-driven substitution expected in it, by design.

  (b) is_shortage_affected -- flags the SPECIFIC named branded products
      in the DHSC alert, at exact brand+strength level (not just 'MR
      methylphenidate' generally):
        - Equasym XL, all strengths (10/20/30mg)
        - Xaggitin XL, 18mg and 36mg ONLY (the alert does not name the
          27mg/54mg Xaggitin XL strengths, which do exist as BNF codes)
        - Concerta XL, 54mg ONLY (not 18/27/36mg)
        - Xenidate XL, 27mg ONLY (not 18/36/54mg)
        - Elvanse and Elvanse Adult, all strengths (lisdexamfetamine)
  
      This flag is what makes the 'prove the dip actually happened' figure
      possible -- isolating just the products that were genuinely disrupted,
      rather than diluting the signal across all methylphenidate/all
      stimulants.


Requires:
  ./data/BNF_codes_measures.csv       (00.3 output -- 150 codes)
  ./data/OP_prescriptions.csv         (00.4 output -- 129 codes w/ real data)
  ./data/OP_patients_all_years.csv    (01.4 output -- 2020-2025, 2011 LSOA-coded)
  ./data/IMD_all.csv                  (01.5 output -- IMD2025, 2021 LSOA-coded,
                                        MUST be 33,755 rows -- check before running)

Outputs:
  ./data/dates_practices.csv
  ./data/categories_prac.csv          (now carries the lisdex/dex/shortage split)
  ./data/categories_lsoa.csv
  ./data/ADHD_measures_lsoa.csv       (now 8 measures)
"

#### Libraries ####
library(tidyverse)
library(sf)

#### Setup ####
setwd("")
output_dir <- "./data/"

#### 1. Load data ####
BNF_codes_measures <- read.csv("./data/BNF_codes_measures.csv")

OP_prescriptions <- read.csv("./data/OP_prescriptions.csv") %>%
  filter(setting == 4,                                  # GP practices only
         bnf_code %in% BNF_codes_measures$bnf_code) %>%
  mutate(date = as.POSIXct(date, format = "%Y-%m-%d"),
         year = format(date, "%Y"),
         month = format(date, "%m"),
         year_month = format(date, "%Y-%m"))

OP_patients_all <- read.csv("./data/OP_patients_all_years.csv") %>%
  mutate(year = as.character(year))

IMD_all <- read.csv("./data/IMD_all.csv")

# SAFETY CHECK -- stop and re-run 01.5 if this isn't 33755.
if (nrow(IMD_all) != 33755) {
  stop("IMD_all has ", nrow(IMD_all), " rows, expected 33755 (IMD2025). ",
       "Re-run 01.5_get_LSOA_IMD_data.R fully before continuing.")
}

#### 2. Classify BNF codes into the categories the measures need ####
BNF_codes_measures <- BNF_codes_measures %>%
  mutate(
    is_methylphenidate     = drug_class == "methylphenidate",
    is_amphetamine         = drug_class %in% c("lisdexamfetamine", "dexamfetamine"),
    is_lisdexamfetamine    = drug_class == "lisdexamfetamine",
    is_dexamfetamine       = drug_class == "dexamfetamine",
    is_MR_methylphenidate  = is_methylphenidate &
      str_detect(bnf_name, regex("XL|modified-release|prolonged-release|\\bMR\\b|\\bSR\\b|Spansule",
                                 ignore_case = TRUE)),
    is_stimulant           = is_methylphenidate | is_amphetamine,
    

    is_shortage_affected   = str_detect(bnf_name, regex(
      "Equasym XL|Xaggitin XL 18mg|Xaggitin XL 36mg|Concerta XL 54mg|Xenidate XL 27mg|Elvanse",
      ignore_case = TRUE))
  )
# amphetamine-type has no meaningful MR/IR split -- lisdexamfetamine
# is inherently long-acting with no true IR form at all. Dexamfetamine was
# NOT named in the DHSC alert, so it's used as an unaffected comparator --
# no shortage-driven change expected in it, which is itself a useful check.

#CHECK -- uncomment to eyeball which codes matched is_shortage_affected
# before trusting any plot built from it.
# View(BNF_codes_measures %>% filter(is_shortage_affected) %>%
#        select(bnf_name, drug_class) %>% arrange(drug_class, bnf_name))
# Expect: all Equasym XL strengths, Xaggitin XL 18mg+36mg only, Concerta XL
# 54mg only, Xenidate XL 27mg only, all Elvanse/Elvanse Adult strengths --
# and nothing else.

#### 3. Practice-date scaffold ####
practices_dates <- OP_prescriptions %>%
  select(practice_id, practice_name, date, setting) %>%
  distinct() %>%
  group_by(practice_id, practice_name) %>%
  tidyr::complete(date = seq(from = min(date), to = max(date), by = "1 month")) %>%
  fill(practice_id, practice_name, setting) %>%
  arrange(practice_id, date) %>%
  ungroup() %>%
  mutate(year = format(date, "%Y"),
         date = as.character(date))

write_csv(practices_dates, file = paste0(output_dir, "dates_practices.csv"))

#### 4. Aggregate items/cost to practice-month level ####
categories_prac <- OP_prescriptions %>%
  mutate(date = as.character(date)) %>%
  left_join(BNF_codes_measures %>%
              select(bnf_code, is_methylphenidate, is_amphetamine,
                     is_lisdexamfetamine, is_dexamfetamine,
                     is_MR_methylphenidate, is_stimulant, is_shortage_affected),
            by = "bnf_code") %>%
  filter(is_stimulant) %>%
  group_by(practice_id, date) %>%
  summarise(
    methylphenidate_items    = sum(items[is_methylphenidate]),
    MR_methylphenidate_items = sum(items[is_MR_methylphenidate]),
    amphetamine_items        = sum(items[is_amphetamine]),
    lisdexamfetamine_items   = sum(items[is_lisdexamfetamine]),
    dexamfetamine_items      = sum(items[is_dexamfetamine]),
    shortage_affected_items  = sum(items[is_shortage_affected]),
    stimulant_items          = sum(items[is_stimulant]),
    stimulant_cost           = sum(actual_cost[is_stimulant]),
    .groups = "drop"
  ) %>%
  full_join(practices_dates %>% select(practice_id, practice_name, date, setting),
            by = c("practice_id", "date")) %>%
  mutate(across(where(is.numeric), ~replace_na(., 0)),
         year = format(as.POSIXct(date), "%Y")) %>%
  filter(setting == 4) %>%
  arrange(practice_id, date)

write_csv(categories_prac, file = paste0(output_dir, "categories_prac.csv"))

#### 5. Weight and aggregate up to LSOA level (2011 LSOA-coded) ####
year_list <- sort(unique(categories_prac$year))

for (current_year in year_list) {
  
  subset_lsoa <- categories_prac %>%
    filter(year == current_year) %>%
    left_join(OP_patients_all %>%
                rename(patients_lsoa_prac = count) %>%
                select(practice_id, lsoa_id, patients_lsoa_prac, year),
              by = c("practice_id", "year")) %>%
    filter(!is.na(lsoa_id)) %>%
    group_by(date, practice_id) %>%
    mutate(patients_prac_total = sum(patients_lsoa_prac)) %>%
    ungroup() %>%
    mutate(weighting_factor = patients_lsoa_prac / patients_prac_total) %>%
    mutate(
      methylphenidate_items    = methylphenidate_items * weighting_factor,
      MR_methylphenidate_items = MR_methylphenidate_items * weighting_factor,
      amphetamine_items        = amphetamine_items * weighting_factor,
      lisdexamfetamine_items   = lisdexamfetamine_items * weighting_factor,
      dexamfetamine_items      = dexamfetamine_items * weighting_factor,
      shortage_affected_items  = shortage_affected_items * weighting_factor,
      stimulant_items          = stimulant_items * weighting_factor,
      stimulant_cost           = stimulant_cost * weighting_factor
    ) %>%
    group_by(date, lsoa_id) %>%
    summarise(
      methylphenidate_items    = sum(methylphenidate_items),
      MR_methylphenidate_items = sum(MR_methylphenidate_items),
      amphetamine_items        = sum(amphetamine_items),
      lisdexamfetamine_items   = sum(lisdexamfetamine_items),
      dexamfetamine_items      = sum(dexamfetamine_items),
      shortage_affected_items  = sum(shortage_affected_items),
      stimulant_items          = sum(stimulant_items),
      stimulant_cost           = sum(stimulant_cost),
      patients_lsoa             = sum(patients_lsoa_prac),
      .groups = "drop"
    )
  
  if (current_year == year_list[1]) {
    categories_lsoa <- subset_lsoa
  } else {
    categories_lsoa <- rbind(categories_lsoa, subset_lsoa)
  }
}

categories_lsoa <- categories_lsoa %>%
  mutate(year = format(as.POSIXct(date), "%Y"))

write_csv(categories_lsoa, file = paste0(output_dir, "categories_lsoa.csv"))

#### 6. Calculate the prescribing measures at LSOA level (still 2011-coded) ####
make_measure <- function(data, measure_name, numerator_col, denominator_col, multiplier = 1) {
  data %>%
    group_by(lsoa_id, date) %>%
    summarise(
      measure = measure_name,
      org_type = "lsoa",
      numerator = .data[[numerator_col]],
      denominator = .data[[denominator_col]],
      calc_value = (numerator / denominator) * multiplier,
      .groups = "drop"
    ) %>%
    filter(is.finite(calc_value)) %>%
    rename(org_id = lsoa_id) %>%
    mutate(org_name = org_id) %>%
    group_by(date) %>%
    mutate(percentile = ntile(calc_value, 100), n = n()) %>%
    ungroup() %>%
    select(measure, org_type, org_id, org_name, date, numerator, denominator, calc_value, percentile)
}

# methylphenidate_share: methylphenidate items as a % of ALL STIMULANT items.
methylphenidate_share_lsoa <- categories_lsoa %>%
  make_measure("methylphenidate_share", "methylphenidate_items", "stimulant_items", 100)

# amphetamine_share: KEPT for backward compatibility with existing figures.
amphetamine_share_lsoa <- categories_lsoa %>%
  make_measure("amphetamine_share", "amphetamine_items", "stimulant_items", 100)

# NEW: lisdexamfetamine_share and dexamfetamine_share -- the requested
# stratification of amphetamine-type into its two real drugs. These two plus
# methylphenidate_share sum to 100% (a three-way split).
lisdexamfetamine_share_lsoa <- categories_lsoa %>%
  make_measure("lisdexamfetamine_share", "lisdexamfetamine_items", "stimulant_items", 100)

dexamfetamine_share_lsoa <- categories_lsoa %>%
  make_measure("dexamfetamine_share", "dexamfetamine_items", "stimulant_items", 100)

# methylphenidate_MR_share: standalone, MR methylphenidate as % of all
# methylphenidate -- no amphetamine-type equivalent 
methylphenidate_MR_share_lsoa <- categories_lsoa %>%
  make_measure("methylphenidate_MR_share", "MR_methylphenidate_items", "methylphenidate_items", 100)

# shortage_affected_share -- the specific named DHSC-alert products as a
# % of all stimulant items. This is the measure built to actually show the
# dip at the announcement date, since it isolates just the disrupted
# products rather than diluting the signal across all methylphenidate.
shortage_affected_share_lsoa <- categories_lsoa %>%
  make_measure("shortage_affected_share", "shortage_affected_items", "stimulant_items", 100)

# stimulant_rate: total stimulant items per registered patient 
stimulant_rate_lsoa <- categories_lsoa %>%
  make_measure("stimulant_rate", "stimulant_items", "patients_lsoa", 1)

# cost_per_item: total stimulant cost divided by total stimulant items.
# NOTE: Was not used in my analysis
cost_per_item_lsoa <- categories_lsoa %>%
  make_measure("cost_per_item", "stimulant_cost", "stimulant_items", 1)

#### 7. Crosswalk 2011 LSOA codes to 2021, re-aggregate merges, join IMD2025 ####
Sys.setenv(GDAL_HTTP_USERAGENT = "Mozilla/5.0 (compatible; R script)")

# ONS official LSOA(2011)-to-LSOA(2021) best-fit lookup (England + Wales).
# Confirmed 1:1 FROM 2011, NOT 1:1 TO 2021 (97 areas formed by merges) --
# hence the re-aggregation inside apply_crosswalk_and_join_imd() below.
lookup_raw <- read_sf("https://services1.arcgis.com/ESMARspQHYMw9BZ9/arcgis/rest/services/LSOA11_LSOA21_LAD22_EW_LU_v2/FeatureServer/0/query?where=1%3D1&outFields=*&outSR=4326&f=json")

lsoa_11_to_21 <- lookup_raw %>%
  st_drop_geometry() %>%
  filter(str_detect(LSOA11CD, "^E01")) %>%   # England only
  select(lsoa_id_2011 = LSOA11CD, lsoa_id_2021 = LSOA21CD) %>%
  distinct()

apply_crosswalk_and_join_imd <- function(measure_table, multiplier) {
  measure_table %>%
    rename(lsoa_id_2011 = org_id) %>%
    left_join(lsoa_11_to_21, by = "lsoa_id_2011") %>%
    filter(!is.na(lsoa_id_2021)) %>%
    select(-lsoa_id_2011) %>%
    rename(org_id = lsoa_id_2021) %>%
    group_by(measure, org_type, org_id, date) %>%
    summarise(
      numerator = sum(numerator),
      denominator = sum(denominator),
      .groups = "drop"
    ) %>%
    mutate(calc_value = (numerator / denominator) * multiplier,
           org_name = org_id) %>%
    filter(is.finite(calc_value)) %>%
    group_by(date) %>%
    mutate(percentile = ntile(calc_value, 100)) %>%
    ungroup() %>%
    left_join(IMD_all, by = c("org_id" = "lsoa_id")) %>%
    select(measure, org_type, org_id, org_name, date, numerator, denominator, calc_value, percentile,
           IMD_rank, IMD_decile_rank, IMD_P_rank)
}

methylphenidate_share_final     <- apply_crosswalk_and_join_imd(methylphenidate_share_lsoa, 100)
amphetamine_share_final         <- apply_crosswalk_and_join_imd(amphetamine_share_lsoa, 100)
lisdexamfetamine_share_final    <- apply_crosswalk_and_join_imd(lisdexamfetamine_share_lsoa, 100)
dexamfetamine_share_final       <- apply_crosswalk_and_join_imd(dexamfetamine_share_lsoa, 100)
methylphenidate_MR_share_final  <- apply_crosswalk_and_join_imd(methylphenidate_MR_share_lsoa, 100)
shortage_affected_share_final   <- apply_crosswalk_and_join_imd(shortage_affected_share_lsoa, 100)
stimulant_rate_final            <- apply_crosswalk_and_join_imd(stimulant_rate_lsoa, 1)
cost_per_item_final             <- apply_crosswalk_and_join_imd(cost_per_item_lsoa, 1)

#### 8. Combine and export ####
# NOW 8 MEASURES.
ADHD_measures_lsoa <- bind_rows(
  methylphenidate_share_final,
  amphetamine_share_final,
  lisdexamfetamine_share_final,
  dexamfetamine_share_final,
  methylphenidate_MR_share_final,
  shortage_affected_share_final,
  stimulant_rate_final,
  cost_per_item_final
)

cat("Rows with missing IMD decile after crosswalk+join: ",
    sum(is.na(ADHD_measures_lsoa$IMD_decile_rank)), "\n")

cat("\nMeasures included:\n")
print(ADHD_measures_lsoa %>% count(measure))

#### CHECKS -- KEEP THESE ####
# Check 1: methylphenidate_share + amphetamine_share should sum to 100
# (two-way split, kept for backward compatibility).
check_sum_2way <- methylphenidate_share_final %>%
  select(org_id, date, methylphenidate_share = calc_value) %>%
  inner_join(amphetamine_share_final %>% select(org_id, date, amphetamine_share = calc_value),
             by = c("org_id", "date")) %>%
  mutate(total = methylphenidate_share + amphetamine_share)
cat("\n2-way check (methylphenidate + amphetamine) -- rows: ", nrow(check_sum_2way),
    " vs ", nrow(methylphenidate_share_final), "\n")
print(summary(check_sum_2way$total))

# Check 2: methylphenidate_share + lisdexamfetamine_share + dexamfetamine_share
# should ALSO sum to 100 (three-way split -- the new stratification).
check_sum_3way <- methylphenidate_share_final %>%
  select(org_id, date, methylphenidate_share = calc_value) %>%
  inner_join(lisdexamfetamine_share_final %>% select(org_id, date, lisdexamfetamine_share = calc_value),
             by = c("org_id", "date")) %>%
  inner_join(dexamfetamine_share_final %>% select(org_id, date, dexamfetamine_share = calc_value),
             by = c("org_id", "date")) %>%
  mutate(total = methylphenidate_share + lisdexamfetamine_share + dexamfetamine_share)
cat("\n3-way check (methylphenidate + lisdexamfetamine + dexamfetamine) -- rows: ",
    nrow(check_sum_3way), " vs ", nrow(methylphenidate_share_final), "\n")
print(summary(check_sum_3way$total))

# Check 3: shortage_affected_items should always be <= stimulant_items at
# the practice level (i.e. shortage_affected_share should never exceed 100).
cat("\nshortage_affected_share range (should be 0-100): \n")
print(summary(shortage_affected_share_lsoa$calc_value))

write_csv(ADHD_measures_lsoa, file = paste0(output_dir, "ADHD_measures_lsoa.csv"))