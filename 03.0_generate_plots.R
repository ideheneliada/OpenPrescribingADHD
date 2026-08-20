#### 03.0_generate_plots.R ####
"
Generates plots from ADHD prescribing data and measures calculated in 02.0,
focused on the September 2023 ADHD medication shortage as the intervention
point.

FINAL STRUCTURE:
  AIM 1 -- Can we identify the shortage using OP data?
    Figure 1.1:  All stimulants combined (England) -- sets up the puzzle:
                 no visible dip nationally
    Figure 1.2:  Shortage-affected products -- overall + per-product (the
                 dip). Elvanse and Elvanse Adult shown as separate panels
                 (confirmed distinguishable in the source data).
    Figure 1.3a: Shortage-affected vs shortage-unaffected strength, same
                 brand -- methylphenidate brands (Concerta XL, Xaggitin XL,
                 Xenidate XL, Equasym XL)
    Figure 1.3b: Shortage-affected vs shortage-unaffected strength, same
                 brand -- lisdexamfetamine brands (Elvanse, Elvanse Adult)

  AIM 2 -- Did the dip vary by deprivation (IMD)?
    Figure 2.1:  The 3 drugs, by deprivation decile
    Figure 2.2a: The 4 shortage-affected methylphenidate products -- by
                 individual product (left) alongside a deprivation-decile
                 comparison (right)
    Figure 2.2b: The 2 shortage-affected lisdexamfetamine products
                 (Elvanse, Elvanse Adult) -- same layout as 2.2a
                 (2.2 is split a/b to keep panels legible)

  AIM 3 -- Is there a plausible substitution story, and can the data
           describe it?
    Figure 3.1: The 3 drugs, national trend (substitution context)
    Figure 3.2: Generic vs branded, England
    Figure 3.3: Generic vs branded, within each drug
    Figure 3.4: Generic vs branded by release type, within each drug
    Figure 3.5: Methylphenidate substitution, by category (faceted, raw
                counts, NOT indexed). Shortage-affected and
                shortage-unaffected MR brands are shown on the SAME panel
                for direct comparison, refining the old Figure 3.4 split.

  
SHORTAGE DATE: 27 September 2023 (DHSC National Patient Safety Alert).

Requires:
  ./data/BNF_codes_measures.csv       (00.3 output)
  ./data/OP_prescriptions.csv         (00.4 output -- NOT the '_EB' version;
                                        see note in the loading code below)
  ./data/categories_lsoa.csv          (02.0 output)
  ./data/OP_patients_all_years.csv    (01.4 output)
  ./data/IMD_all.csv                  (01.5 output -- IMD2025)

Outputs:
  ./plots/figure_1_1.jpg, figure_1_2.jpg, figure_1_3a.jpg, figure_1_3b.jpg
  ./plots/figure_2_1.jpg, figure_2_2a.jpg, figure_2_2b.jpg
  ./plots/figure_3_1.jpg, figure_3_2.jpg, figure_3_3.jpg, figure_3_4.jpg,
          figure_3_5.jpg
"

#### Libraries ####
library(tidyverse)
library(ggpubr)
library(gridExtra)
library(lubridate)
library(sf)
library(data.table)
library(dtplyr)   # lets the LSOA-weighting join/aggregate run through data.table's
# engine for a large many-to-many join, using identical dplyr
# syntax -- install with install.packages("dtplyr") if missing

#### Setup ####
setwd("C:/Users/EliadaIdehen/Documents/ADHD Project")
output_dir_data <- "./data/"
output_dir_plots <- "./plots/"

if (!dir.exists("./plots")) {
  dir.create("./plots")
}

# Cairo rendering is noticeably faster than the default device for the
# large, densely-faceted jpg outputs this script produces.
options(bitmapType = 'cairo')

shortage_date <- as.POSIXct("2023-09-27")
SHORTAGE_CAPTION <- "Dashed line: 27 September 2023 \u2014 DHSC National Patient Safety Alert (ADHD medicine shortage)"

DAYS_PER_MONTH_STANDARD <- 30

#### Shared colour palette (Paul Tol 'bright' qualitative scheme) ####
CB_INDIGO   <- "#332288"   # Methylphenidate
CB_ROSE     <- "#CC6677"   # Lisdexamfetamine
CB_SAND     <- "#DDCC77"   # Dexamfetamine
CB_BLACK    <- "#000000"   # All stimulants combined (Figure 1.1)
CB_SKYBLUE  <- "#88CCEE"   # Generic
CB_WINE     <- "#882255"   # Branded
CB_GREEN    <- "#117733"   # Most deprived
CB_OLIVE    <- "#999933"   # Least deprived
CB_MAGENTA  <- "#AA4499"   # Shortage-affected
CB_TEAL     <- "#44AA99"   # Shortage-unaffected
CB_STEELBLUE <- "#4477AA"  # Generic MR (Figure 3.5 only)
CB_ORANGE    <- "#EE7733"  # IR (Figure 3.5 only)
CB_GREY     <- "#5B6B79"   # neutral -- captions/subtitles/reference lines only,
# never used to distinguish data categories

#### Shared ordering and colours -- used throughout ####
STIMULANT_ORDER <- c("Methylphenidate", "Lisdexamfetamine", "Dexamfetamine")

STIMULANT_COLOURS <- c(
  "Methylphenidate"  = CB_INDIGO,
  "Lisdexamfetamine" = CB_ROSE,
  "Dexamfetamine"    = CB_SAND
)

# Colour for a combined/aggregate "all stimulants" series (Figure 1.1),
# kept visually distinct from any single drug's colour above.
ALL_STIMULANTS_COLOUR <- CB_BLACK

BRAND_COLOURS <- c(
  "Generic" = CB_SKYBLUE,
  "Branded" = CB_WINE
)

DEPRIVATION_COLOURS <- c(
  "Most deprived"  = CB_GREEN,
  "Least deprived" = CB_OLIVE
)

# Replaces the old "named strength" / "other strength" language throughout
# the script with clearer, self-explanatory terms.
SHORTAGE_STATUS_ORDER <- c("Shortage-affected", "Shortage-unaffected, same brand")
SHORTAGE_STATUS_COLOURS <- c(
  "Shortage-affected"               = CB_MAGENTA,
  "Shortage-unaffected, same brand" = CB_TEAL
)

SHORTAGE_PRODUCT_ORDER <- c("Equasym XL", "Xaggitin XL", "Concerta XL",
                            "Xenidate XL", "Elvanse", "Elvanse Adult")

BRAND_ORDER_1_3A <- c("Concerta XL", "Xaggitin XL", "Xenidate XL", "Equasym XL")
BRAND_ORDER_1_3B <- c("Elvanse", "Elvanse Adult")

# Same methylphenidate / lisdexamfetamine split used for Figure 2.2a/2.2b.
PRODUCT_GROUP_2_2A <- c("Equasym XL", "Xaggitin XL", "Concerta XL", "Xenidate XL")
PRODUCT_GROUP_2_2B <- c("Elvanse", "Elvanse Adult")

caption_theme <- theme(plot.caption = element_text(hjust = 0, size = 9, color = CB_GREY),
                       plot.title = element_text(face = "bold"),
                       plot.margin = margin(t = 12, r = 16, b = 12, l = 12))

#### Helper: day-adjust a raw monthly total to a standard 30-day rate ####
day_adjust <- function(data, date_col, items_col) {
  data %>%
    mutate(days_in_month = lubridate::days_in_month({{ date_col }}),
           items_monthly_rate = ({{ items_col }} / days_in_month) * DAYS_PER_MONTH_STANDARD)
}

#### Fast-load helper ####
# Reads a large CSV via data.table::fread() (much faster than base
# read.csv()) and caches the result as .rds so every SUBSEQUENT run skips
# text parsing entirely and just loads the pre-structured binary file
# instead. The cache is automatically rebuilt if the underlying CSV is
# newer than the .rds (e.g. after re-running an earlier step), so this
# never silently serves stale data. Applied to every CSV load below for
# consistent speed-up, not just the largest files.
fast_load_csv <- function(csv_path) {
  rds_path <- sub("\\.csv$", ".rds", csv_path)
  csv_is_newer <- !file.exists(rds_path) ||
    file.info(csv_path)$mtime > file.info(rds_path)$mtime
  if (csv_is_newer) {
    cat("Reading and caching:", csv_path, "\n")
    data <- fread(csv_path) %>% as_tibble()
    saveRDS(data, rds_path)
  } else {
    cat("Loading from fast cache:", rds_path, "\n")
    data <- readRDS(rds_path)
  }
  data
}

#### Helper: robust date parsing ####
# Tries several common date formats in order rather than assuming one --
# a fixed format (e.g. as.POSIXct(x, format = "%Y-%m-%d")) silently turns
# every value into NA if the file's actual format doesn't match exactly.
parse_date_col <- function(x) {
  lubridate::parse_date_time(x, orders = c("Ymd", "Ymd HMS", "dmY", "mdY"))
}

#### 1. Load data ####
BNF_codes_measures <- fast_load_csv("./data/BNF_codes_measures.csv") %>%
  mutate(
    is_methylphenidate     = drug_class == "methylphenidate",
    is_amphetamine         = drug_class %in% c("lisdexamfetamine", "dexamfetamine"),
    is_lisdexamfetamine    = drug_class == "lisdexamfetamine",
    is_dexamfetamine       = drug_class == "dexamfetamine",
    is_MR_methylphenidate  = is_methylphenidate &
      str_detect(bnf_name, regex("XL|modified-release|prolonged-release|\\bMR\\b|\\bSR\\b|Spansule",
                                 ignore_case = TRUE)),
    is_stimulant           = is_methylphenidate | is_amphetamine,
   
    is_elvanse_adult        = str_detect(bnf_name, regex("Elvanse Adult", ignore_case = TRUE)),
    is_elvanse_plain        = str_detect(bnf_name, regex("Elvanse", ignore_case = TRUE)) & !is_elvanse_adult,
    is_shortage_affected   = str_detect(bnf_name, regex(
      "Equasym XL|Xaggitin XL 18\\s*mg|Xaggitin XL 36\\s*mg|Concerta XL 54\\s*mg|Xenidate XL 27\\s*mg",
      ignore_case = TRUE)) |
      is_elvanse_plain |
      (is_elvanse_adult & str_detect(bnf_name, regex("30\\s*mg|50\\s*mg|70\\s*mg", ignore_case = TRUE))),
    shortage_product = case_when(
      str_detect(bnf_name, regex("Equasym XL", ignore_case = TRUE))    ~ "Equasym XL",
      str_detect(bnf_name, regex("Xaggitin XL", ignore_case = TRUE))   ~ "Xaggitin XL",
      str_detect(bnf_name, regex("Concerta XL", ignore_case = TRUE))   ~ "Concerta XL",
      str_detect(bnf_name, regex("Xenidate XL", ignore_case = TRUE))   ~ "Xenidate XL",
      str_detect(bnf_name, regex("Elvanse Adult", ignore_case = TRUE)) ~ "Elvanse Adult",
      str_detect(bnf_name, regex("Elvanse", ignore_case = TRUE))       ~ "Elvanse",
      TRUE ~ NA_character_
    ),

    brand_only = case_when(
      str_detect(bnf_name, regex("Concerta XL", ignore_case = TRUE))   ~ "Concerta XL",
      str_detect(bnf_name, regex("Xaggitin XL", ignore_case = TRUE))   ~ "Xaggitin XL",
      str_detect(bnf_name, regex("Xenidate XL", ignore_case = TRUE))   ~ "Xenidate XL",
      str_detect(bnf_name, regex("Equasym XL", ignore_case = TRUE))    ~ "Equasym XL",
      str_detect(bnf_name, regex("Elvanse Adult", ignore_case = TRUE)) ~ "Elvanse Adult",
      str_detect(bnf_name, regex("Elvanse", ignore_case = TRUE))       ~ "Elvanse",
      TRUE ~ NA_character_
    ),
    shortage_status = if_else(is_shortage_affected, "Shortage-affected", "Shortage-unaffected, same brand")
  )

OP_prescriptions <- fast_load_csv("./data/OP_prescriptions.csv") %>%
  filter(setting == 4,
         bnf_code %in% BNF_codes_measures$bnf_code) %>%
  mutate(date = parse_date_col(date),
         year = format(date, "%Y"),
         month = format(date, "%m"),
         year_month = format(date, "%Y-%m"))

categories_lsoa <- fast_load_csv(paste0(output_dir_data, "categories_lsoa.csv")) %>%
  mutate(date = parse_date_col(date))

IMD_all <- fast_load_csv(paste0(output_dir_data, "IMD_all.csv"))

#### Shared crosswalk (fetched once, then cached locally; reused by every deprivation-linked figure) ####
lsoa_crosswalk_cache <- paste0(output_dir_data, "lsoa_11_to_21_cache.rds")

if (file.exists(lsoa_crosswalk_cache)) {
  lsoa_11_to_21 <- readRDS(lsoa_crosswalk_cache)
} else {
  Sys.setenv(GDAL_HTTP_USERAGENT = "Mozilla/5.0 (compatible; R script)")
  
  # IMPORTANT: this ArcGIS FeatureServer caps each request at 1000 records
  # (its default page size) -- a single read_sf() call here was silently
  # returning only ~1000 of England's ~35,000 LSOAs, which is why decile
  # 1/10 prescribing totals worked out to a suspiciously tiny fraction of
  # the national total. This loops through every page (resultOffset) until
  # the server returns fewer than a full page, so ALL LSOAs are retrieved.
  base_url <- "https://services1.arcgis.com/ESMARspQHYMw9BZ9/arcgis/rest/services/LSOA11_LSOA21_LAD22_EW_LU_v2/FeatureServer/0/query"
  page_size <- 1000
  offset <- 0
  pages <- list()
  
  repeat {
    page_url <- paste0(base_url, "?where=1%3D1&outFields=*&outSR=4326&f=json",
                       "&resultOffset=", offset, "&resultRecordCount=", page_size)
    page <- read_sf(page_url) %>% st_drop_geometry()
    if (nrow(page) == 0) break
    pages[[length(pages) + 1]] <- page
    cat("Fetched LSOA crosswalk page at offset", offset, "-", nrow(page), "rows\n")
    if (nrow(page) < page_size) break
    offset <- offset + page_size
  }
  
  lookup_raw <- bind_rows(pages)
  
  lsoa_11_to_21 <- lookup_raw %>%
    filter(str_detect(LSOA11CD, "^E01")) %>%
    select(lsoa_id_2011 = LSOA11CD, lsoa_id_2021 = LSOA21CD) %>%
    distinct()
  
  message("[info] LSOA crosswalk: ", nrow(lsoa_11_to_21), " total rows fetched ",
          "(should be roughly England's full LSOA count, ~33,000-35,000 -- ",
          "if this is still only ~1000, the pagination above needs a closer look).")
  
  saveRDS(lsoa_11_to_21, lsoa_crosswalk_cache)
}
# NOTE: if the underlying ONS lookup is ever updated, delete
# ./data/lsoa_11_to_21_cache.rds to force a fresh fetch.

########################################
#### AIM 1 — Can we identify the shortage using OP data? ####
########################################

#### Figure 1.1 — All stimulants combined, England total ####
national_total <- OP_prescriptions %>%
  left_join(BNF_codes_measures %>% select(bnf_code, is_stimulant), by = "bnf_code") %>%
  filter(is_stimulant) %>%
  group_by(date) %>%
  summarise(items = sum(items), .groups = "drop") %>%
  day_adjust(date, items)

fig1_1 <- ggplot(national_total, aes(x = date, y = items_monthly_rate, color = "All stimulants")) +
  geom_line(linewidth = 1.1) +
  geom_vline(xintercept = shortage_date, linetype = 4) +
  theme_minimal() +
  labs(title = "Figure 1.1: All ADHD stimulant prescribing (England)",
       x = "Date", y = "Prescriptions per month (day-adjusted)", color = "",
       caption = SHORTAGE_CAPTION) +
  scale_color_manual(values = c("All stimulants" = ALL_STIMULANTS_COLOUR)) +
  scale_y_continuous(labels = scales::unit_format(suffix = "k", scale = 0.001, sep = ""),
                     limits = c(0, NA)) +
  theme(legend.position = "bottom") +
  caption_theme

ggsave(paste0(output_dir_plots, "figure_1_1.jpg"), plot = fig1_1, dpi = 300,
       width = 9, height = 6, units = "in")

#### Figure 1.2 — Shortage-affected products: overall + per-product ####
# Per-product panel now has 6 facets (Equasym XL, Xaggitin XL, Concerta XL,
# Xenidate XL, Elvanse, Elvanse Adult).
national_shortage_affected <- OP_prescriptions %>%
  left_join(BNF_codes_measures %>% select(bnf_code, is_shortage_affected), by = "bnf_code") %>%
  filter(is_shortage_affected) %>%
  group_by(date) %>%
  summarise(items = sum(items), .groups = "drop") %>%
  day_adjust(date, items)

fig1_2_overall <- ggplot(national_shortage_affected, aes(x = date, y = items_monthly_rate, color = "Shortage-affected products")) +
  geom_line(linewidth = 1.1) +
  geom_vline(xintercept = shortage_date, linetype = 4) +
  theme_minimal() +
  labs(title = "A: Overall (all shortage-affected products combined) (England)",
       x = NULL, y = "Prescriptions/month (day-adjusted)", color = "") +
  scale_color_manual(values = c("Shortage-affected products" = SHORTAGE_STATUS_COLOURS[["Shortage-affected"]])) +
  scale_y_continuous(labels = scales::unit_format(suffix = "k", scale = 0.001, sep = ""),
                     limits = c(0, NA)) +
  theme(legend.position = "bottom",
        plot.margin = margin(t = 12, r = 16, b = 8, l = 12)) +
  caption_theme

# National, per-product day-adjusted rate -- shared by Figure 1.2 (panel B)
# and Figure 2.2a/2.2b's "trend reminder" panels below (computed once).
national_shortage_by_product <- OP_prescriptions %>%
  left_join(BNF_codes_measures %>% select(bnf_code, is_shortage_affected, shortage_product), by = "bnf_code") %>%
  filter(is_shortage_affected) %>%
  group_by(date, shortage_product) %>%
  summarise(items = sum(items), .groups = "drop") %>%
  day_adjust(date, items) %>%
  mutate(shortage_product = factor(shortage_product, levels = SHORTAGE_PRODUCT_ORDER))

fig1_2_subset <- ggplot(national_shortage_by_product, aes(x = date, y = items_monthly_rate, color = "Shortage-affected")) +
  geom_line(linewidth = 0.9) +
  geom_vline(xintercept = shortage_date, linetype = 4) +
  facet_wrap(~shortage_product, scales = "free_y", ncol = 2) +
  theme_minimal() +
  labs(title = "B: By individual product (Elvanse and Elvanse Adult shown separately) (England)",
       x = "Date", y = "Prescriptions/month (day-adjusted)", color = "") +
  scale_color_manual(values = c("Shortage-affected" = SHORTAGE_STATUS_COLOURS[["Shortage-affected"]])) +
  scale_y_continuous(labels = scales::unit_format(suffix = "k", scale = 0.001, sep = "")) +
  theme(legend.position = "bottom", strip.text = element_text(face = "bold", size = 9),
        plot.margin = margin(t = 12, r = 16, b = 12, l = 12)) +
  caption_theme

figure_1_2 <- grid.arrange(
  fig1_2_overall, fig1_2_subset, ncol = 1, heights = c(1, 1.6),
  top = grid::textGrob("Figure 1.2: Prescribing of the specific shortage-affected products",
                       gp = grid::gpar(fontsize = 14, fontface = "bold"), hjust = 0, x = 0.02),
  bottom = grid::textGrob(SHORTAGE_CAPTION, gp = grid::gpar(fontsize = 9, col = CB_GREY), hjust = 0, x = 0.02)
)

ggsave(paste0(output_dir_plots, "figure_1_2.jpg"), plot = figure_1_2, dpi = 300,
       width = 10, height = 15, units = "in")

#### Figure 1.3a / 1.3b — Shortage-affected vs shortage-unaffected strength, same brand ####
brand_shortage_status <- OP_prescriptions %>%
  left_join(BNF_codes_measures %>% select(bnf_code, brand_only, shortage_status), by = "bnf_code") %>%
  filter(!is.na(brand_only)) %>%
  group_by(date, brand_only, shortage_status) %>%
  summarise(items = sum(items), .groups = "drop") %>%
  day_adjust(date, items) %>%
  mutate(shortage_status = factor(shortage_status, levels = SHORTAGE_STATUS_ORDER))

make_fig_1_3 <- function(data, brand_levels, panel_label, drug_label, subtitle_extra) {
  plot_data <- data %>%
    filter(brand_only %in% brand_levels) %>%
    mutate(brand_only = factor(brand_only, levels = brand_levels))
  
  ggplot(plot_data, aes(x = date, y = items_monthly_rate, color = shortage_status)) +
    geom_line(linewidth = 1) +
    geom_vline(xintercept = shortage_date, linetype = 4) +
    facet_wrap(~brand_only, scales = "free_y", ncol = 2) +
    theme_minimal() +
    labs(title = paste0("Figure 1.3", panel_label,
                        ": Shortage-affected vs shortage-unaffected strength, same brand \u2014 ",
                        drug_label),
         subtitle = subtitle_extra,
         x = "Date", y = "Prescriptions/month (day-adjusted)", color = "",
         caption = SHORTAGE_CAPTION) +
    scale_color_manual(values = SHORTAGE_STATUS_COLOURS, drop = FALSE) +
    scale_y_continuous(labels = scales::unit_format(suffix = "k", scale = 0.001, sep = "")) +
    theme(legend.position = "bottom", strip.text = element_text(face = "bold", size = 9),
          plot.subtitle = element_text(size = 9, color = CB_GREY)) +
    caption_theme
}

fig1_3a <- make_fig_1_3(
  brand_shortage_status, BRAND_ORDER_1_3A, "a", "methylphenidate",
  subtitle_extra = "Equasym XL has no shortage-unaffected comparator strength in this data (every\nstrength was named in the alert), so it appears as a single line."
)

ggsave(paste0(output_dir_plots, "figure_1_3a.jpg"), plot = fig1_3a, dpi = 300,
       width = 10, height = 8, units = "in")

fig1_3b <- make_fig_1_3(
  brand_shortage_status, BRAND_ORDER_1_3B, "b", "lisdexamfetamine",
  subtitle_extra = "Elvanse has no shortage-unaffected comparator strength in this data (all 6 strengths\nwere named in the alert), so it appears as a single line. Elvanse Adult's 20/40/60mg\nstrengths were not named and are shown as the comparator to its named 30/50/70mg."
)

ggsave(paste0(output_dir_plots, "figure_1_3b.jpg"), plot = fig1_3b, dpi = 300,
       width = 10, height = 8, units = "in")

########################################
#### AIM 2 — Did the dip vary by deprivation (IMD)? ####
########################################

#### Shared: LSOA -> IMD decile lookup ####
# Computed ONCE here and reused by both Figure 2.1 (3 drugs by decile) and
# Figure 2.2a/2.2b (shortage products by decile) below. Previously each of
# those repeated the same LSOA11->LSOA21 crosswalk + IMD_all join + decile
# 1/10 filter separately. Filtering down to just decile 1 and 10 here
# before the heavy practice-to-LSOA weighting join further down --
# also keeps that join much smaller :
# only 2 of the 10 deciles are ever expanded now, not all 10.
lsoa_decile_lookup <- lsoa_11_to_21 %>%
  left_join(IMD_all %>% select(lsoa_id, IMD_decile_rank), by = c("lsoa_id_2021" = "lsoa_id")) %>%
  filter(IMD_decile_rank %in% c(1, 10)) %>%
  mutate(decile_label = if_else(IMD_decile_rank == 1, "Most deprived", "Least deprived")) %>%
  select(lsoa_id_2011, lsoa_id_2021, decile_label)

#### Figure 2.1 — The 3 drugs, by deprivation decile ####
categories_lsoa_2021 <- categories_lsoa %>%
  rename(lsoa_id_2011 = lsoa_id) %>%
  inner_join(lsoa_decile_lookup, by = "lsoa_id_2011") %>%
  group_by(date, lsoa_id_2021, decile_label) %>%
  summarise(
    methylphenidate_items  = sum(methylphenidate_items),
    lisdexamfetamine_items = sum(lisdexamfetamine_items),
    dexamfetamine_items    = sum(dexamfetamine_items),
    .groups = "drop"
  )

fig2_1_data <- categories_lsoa_2021 %>%
  pivot_longer(cols = c(methylphenidate_items, lisdexamfetamine_items, dexamfetamine_items),
               names_to = "drug", values_to = "items") %>%
  mutate(drug = case_when(
    drug == "methylphenidate_items"  ~ "Methylphenidate",
    drug == "lisdexamfetamine_items" ~ "Lisdexamfetamine",
    drug == "dexamfetamine_items"    ~ "Dexamfetamine"
  )) %>%
  group_by(date, drug, decile_label) %>%
  summarise(items = sum(items), .groups = "drop") %>%
  day_adjust(date, items) %>%
  mutate(drug = factor(drug, levels = STIMULANT_ORDER))

fig2_1 <- ggplot(fig2_1_data,
                 aes(x = date, y = items_monthly_rate, color = decile_label, group = decile_label)) +
  geom_line(linewidth = 0.9) +
  geom_vline(xintercept = shortage_date, linetype = 4) +
  facet_wrap(~drug, scales = "free_y", ncol = 1) +
  theme_minimal() +
  labs(title = "Figure 2.1: The 3 drugs, by deprivation decile",
       x = "Date", y = "Prescriptions/month (day-adjusted)", color = "Decile",
       caption = SHORTAGE_CAPTION) +
  scale_color_manual(values = DEPRIVATION_COLOURS) +
  scale_y_continuous(labels = scales::unit_format(suffix = "k", scale = 0.001, sep = "")) +
  theme(legend.position = "bottom", strip.text = element_text(face = "bold")) +
  caption_theme

ggsave(paste0(output_dir_plots, "figure_2_1.jpg"), plot = fig2_1, dpi = 300,
       width = 9, height = 11, units = "in")

#### Shared: shortage-affected products weighted to LSOA level, joined to IMD decile ####
# Computed ONCE here and reused by Figure 2.2a/2.2b below.
OP_patients_all <- fast_load_csv(paste0(output_dir_data, "OP_patients_all_years.csv")) %>%
  mutate(year = as.character(year))

# Total patients per practice (the weighting-factor DENOMINATOR) must come
# from the FULL patient list, across all deciles -- only the expansion
# step below benefits from filtering to decile 1/10 early.
patients_prac_totals <- OP_patients_all %>%
  group_by(practice_id, year) %>%
  summarise(patients_prac_total = sum(count), .groups = "drop")

# Filtered to decile 1/10 LSOAs BEFORE the practice-to-LSOA join
OP_patients_decile_only <- OP_patients_all %>%
  semi_join(lsoa_decile_lookup, by = c("lsoa_id" = "lsoa_id_2011"))

shortage_by_product_prac <- OP_prescriptions %>%
  left_join(BNF_codes_measures %>% select(bnf_code, is_shortage_affected, shortage_product), by = "bnf_code") %>%
  filter(is_shortage_affected) %>%
  group_by(practice_id, date, year, shortage_product) %>%
  summarise(items = sum(items), .groups = "drop")

shortage_by_product_lsoa <- shortage_by_product_prac %>%
  lazy_dt() %>%
  left_join(OP_patients_decile_only %>% rename(patients_lsoa_prac = count) %>%
              select(practice_id, lsoa_id, patients_lsoa_prac, year) %>% lazy_dt(),
            by = c("practice_id", "year")) %>%
  filter(!is.na(lsoa_id)) %>%
  left_join(patients_prac_totals %>% lazy_dt(), by = c("practice_id", "year")) %>%
  mutate(weighting_factor = patients_lsoa_prac / patients_prac_total,
         items = items * weighting_factor) %>%
  group_by(date, lsoa_id, shortage_product) %>%
  summarise(items = sum(items), .groups = "drop") %>%
  as_tibble()

shortage_by_product_2021 <- shortage_by_product_lsoa %>%
  rename(lsoa_id_2011 = lsoa_id) %>%
  inner_join(lsoa_decile_lookup, by = "lsoa_id_2011") %>%
  group_by(date, shortage_product, decile_label) %>%
  summarise(items = sum(items), .groups = "drop") %>%
  day_adjust(date, items) %>%
  mutate(shortage_product = factor(shortage_product, levels = SHORTAGE_PRODUCT_ORDER))

#### Figure 2.2a / 2.2b — Shortage-affected products: by individual product + by deprivation decile ####
# Left column: the shortage-affected products, per-product trend. Right
# column: the same products split by most- vs least-deprived decile. Split
# into methylphenidate (2.2a, 4 products) and lisdexamfetamine (2.2b, 2
# products) so panels stay legible.
make_fig_2_2 <- function(products, drug_label, panel_label) {
  
  left_products_data <- national_shortage_by_product %>%
    filter(shortage_product %in% products) %>%
    mutate(shortage_product = factor(shortage_product, levels = products))
  
  left_products_plot <- ggplot(left_products_data, aes(x = date, y = items_monthly_rate, color = "Shortage-affected")) +
    geom_line(linewidth = 0.8) +
    geom_vline(xintercept = shortage_date, linetype = 4) +
    facet_wrap(~shortage_product, scales = "free_y", ncol = 1) +
    theme_minimal() +
    labs(title = "By individual product",
         x = "Date", y = "Prescriptions/month (day-adjusted)", color = "") +
    scale_color_manual(values = c("Shortage-affected" = SHORTAGE_STATUS_COLOURS[["Shortage-affected"]])) +
    scale_y_continuous(labels = scales::unit_format(suffix = "k", scale = 0.001, sep = "")) +
    theme(legend.position = "bottom", strip.text = element_text(face = "bold", size = 9),
          plot.title = element_text(face = "bold"),
          plot.margin = margin(t = 10, r = 14, b = 10, l = 10))
  
  right_data <- shortage_by_product_2021 %>%
    filter(shortage_product %in% products) %>%
    mutate(shortage_product = factor(shortage_product, levels = products))
  
  right_plot <- ggplot(right_data, aes(x = date, y = items_monthly_rate, color = decile_label, group = decile_label)) +
    geom_line(linewidth = 0.9) +
    geom_vline(xintercept = shortage_date, linetype = 4) +
    facet_wrap(~shortage_product, scales = "free_y", ncol = 1) +
    theme_minimal() +
    labs(title = "By deprivation decile",
         x = "Date", y = "Prescriptions/month (day-adjusted)", color = "Decile") +
    scale_color_manual(values = DEPRIVATION_COLOURS) +
    scale_y_continuous(labels = scales::unit_format(suffix = "k", scale = 0.001, sep = "")) +
    theme(legend.position = "bottom", strip.text = element_text(face = "bold", size = 9),
          plot.title = element_text(face = "bold"),
          plot.margin = margin(t = 10, r = 14, b = 10, l = 10))
  
  grid.arrange(
    left_products_plot, right_plot, ncol = 2,
    top = grid::textGrob(paste0("Figure 2.2", panel_label, ": Shortage-affected ", tolower(drug_label),
                                " products \u2014 by product and by deprivation decile"),
                         gp = grid::gpar(fontsize = 14, fontface = "bold"), hjust = 0, x = 0.02),
    bottom = grid::textGrob(SHORTAGE_CAPTION, gp = grid::gpar(fontsize = 9, col = CB_GREY), hjust = 0, x = 0.02)
  )
}

figure_2_2a <- make_fig_2_2(PRODUCT_GROUP_2_2A, "Methylphenidate", "a")
ggsave(paste0(output_dir_plots, "figure_2_2a.jpg"), plot = figure_2_2a, dpi = 300,
       width = 16, height = 16, units = "in")

figure_2_2b <- make_fig_2_2(PRODUCT_GROUP_2_2B, "Lisdexamfetamine", "b")
ggsave(paste0(output_dir_plots, "figure_2_2b.jpg"), plot = figure_2_2b, dpi = 300,
       width = 13, height = 8, units = "in")

########################################
#### AIM 3 — Substitution story ####
########################################

#### Figure 3.1 — The 3 drugs, national trend (substitution context) ####
national_trends_3drug <- OP_prescriptions %>%
  left_join(BNF_codes_measures %>%
              select(bnf_code, is_methylphenidate, is_lisdexamfetamine, is_dexamfetamine, is_stimulant),
            by = "bnf_code") %>%
  filter(is_stimulant) %>%
  group_by(date) %>%
  summarise(
    Methylphenidate  = sum(items[is_methylphenidate]),
    Lisdexamfetamine = sum(items[is_lisdexamfetamine]),
    Dexamfetamine    = sum(items[is_dexamfetamine]),
    .groups = "drop"
  ) %>%
  pivot_longer(cols = c(Methylphenidate, Lisdexamfetamine, Dexamfetamine),
               names_to = "drug", values_to = "items") %>%
  day_adjust(date, items) %>%
  mutate(drug = factor(drug, levels = STIMULANT_ORDER))

fig3_1 <- ggplot(national_trends_3drug,
                 aes(x = date, y = items_monthly_rate, group = drug, color = drug)) +
  geom_line(linewidth = 1) +
  geom_vline(xintercept = shortage_date, linetype = 4) +
  theme_minimal() +
  labs(title = "Figure 3.1: Monthly prescribing trends, by drug (England)",
       x = "Date", y = "Prescriptions per month (day-adjusted)", color = "Drug",
       caption = SHORTAGE_CAPTION) +
  scale_color_manual(values = STIMULANT_COLOURS, breaks = STIMULANT_ORDER) +
  scale_y_continuous(labels = scales::unit_format(suffix = "k", scale = 0.001, sep = ""),
                     limits = c(0, NA)) +
  theme(legend.position = "bottom") +
  caption_theme

ggsave(paste0(output_dir_plots, "figure_3_1.jpg"), plot = fig3_1, dpi = 300,
       width = 9, height = 6, units = "in")

#### Figure 3.2 — Generic vs branded, England ####
national_brand <- OP_prescriptions %>%
  left_join(BNF_codes_measures %>% select(bnf_code, is_stimulant, is_generic), by = "bnf_code") %>%
  filter(is_stimulant) %>%
  mutate(brand_status = if_else(is_generic, "Generic", "Branded")) %>%
  group_by(date, brand_status) %>%
  summarise(items = sum(items), .groups = "drop") %>%
  day_adjust(date, items)

fig3_2 <- ggplot(national_brand, aes(x = date, y = items_monthly_rate, color = brand_status, group = brand_status)) +
  geom_line(linewidth = 1.1) +
  geom_vline(xintercept = shortage_date, linetype = 4) +
  theme_minimal() +
  labs(title = "Figure 3.2: Generic vs branded stimulant prescribing (England)",
       x = "Date", y = "Prescriptions per month (day-adjusted)", color = "",
       caption = SHORTAGE_CAPTION) +
  scale_color_manual(values = BRAND_COLOURS) +
  scale_y_continuous(labels = scales::unit_format(suffix = "k", scale = 0.001, sep = ""),
                     limits = c(0, NA)) +
  theme(legend.position = "bottom") +
  caption_theme

ggsave(paste0(output_dir_plots, "figure_3_2.jpg"), plot = fig3_2, dpi = 300,
       width = 9, height = 6, units = "in")

#### Figure 3.3 — Generic vs branded, within each drug ####
national_brand_by_drug <- OP_prescriptions %>%
  left_join(BNF_codes_measures %>%
              select(bnf_code, is_methylphenidate, is_lisdexamfetamine, is_dexamfetamine,
                     is_stimulant, is_generic),
            by = "bnf_code") %>%
  filter(is_stimulant) %>%
  mutate(drug = case_when(
    is_methylphenidate  ~ "Methylphenidate",
    is_lisdexamfetamine ~ "Lisdexamfetamine",
    is_dexamfetamine    ~ "Dexamfetamine"
  )) %>%
  mutate(brand_status = if_else(is_generic, "Generic", "Branded")) %>%
  group_by(date, drug, brand_status) %>%
  summarise(items = sum(items), .groups = "drop") %>%
  day_adjust(date, items) %>%
  mutate(drug = factor(drug, levels = STIMULANT_ORDER))

fig3_3 <- ggplot(national_brand_by_drug,
                 aes(x = date, y = items_monthly_rate, color = brand_status, group = brand_status)) +
  geom_line(linewidth = 1) +
  geom_vline(xintercept = shortage_date, linetype = 4) +
  facet_wrap(~drug, scales = "free_y", ncol = 1) +
  theme_minimal() +
  labs(title = "Figure 3.3: Generic vs branded prescribing, within each drug (England)",
       x = "Date", y = "Prescriptions per month (day-adjusted)", color = "",
       caption = SHORTAGE_CAPTION) +
  scale_color_manual(values = BRAND_COLOURS) +
  scale_y_continuous(labels = scales::unit_format(suffix = "k", scale = 0.001, sep = ""),
                     limits = c(0, NA)) +
  theme(legend.position = "bottom", strip.text = element_text(face = "bold")) +
  caption_theme

ggsave(paste0(output_dir_plots, "figure_3_3.jpg"), plot = fig3_3, dpi = 300,
       width = 9, height = 10, units = "in")

#### Figure 3.4 — Generic vs branded by release type, within each drug ####
# Colour now maps ONLY to brand status (2 colour-blind-safe colours,
# consistent with Figures 3.2/3.3), and release type is shown with
# linetype instead of being folded into a 4-level colour scale -- the
# original version had no explicit colour scale here at all and fell back
# to ggplot's non-colour-blind-safe defaults.
national_brand_release_by_drug <- OP_prescriptions %>%
  left_join(BNF_codes_measures %>%
              select(bnf_code, is_methylphenidate, is_lisdexamfetamine, is_dexamfetamine,
                     is_stimulant, is_generic, is_MR_methylphenidate),
            by = "bnf_code") %>%
  filter(is_stimulant) %>%
  mutate(
    drug = case_when(
      is_methylphenidate  ~ "Methylphenidate",
      is_lisdexamfetamine ~ "Lisdexamfetamine",
      is_dexamfetamine    ~ "Dexamfetamine"
    ),
    release = if_else(is_methylphenidate & is_MR_methylphenidate, "MR", "IR/unlabelled"),
    brand_status = if_else(is_generic, "Generic", "Branded")
  ) %>%
  group_by(date, drug, brand_status, release) %>%
  summarise(items = sum(items), .groups = "drop") %>%
  day_adjust(date, items) %>%
  mutate(drug = factor(drug, levels = STIMULANT_ORDER),
         brand_status = factor(brand_status, levels = c("Generic", "Branded")),
         release = factor(release, levels = c("IR/unlabelled", "MR")))

fig3_4 <- ggplot(national_brand_release_by_drug,
                 aes(x = date, y = items_monthly_rate, color = brand_status, linetype = release,
                     group = interaction(brand_status, release))) +
  geom_line(linewidth = 1) +
  geom_vline(xintercept = shortage_date, linetype = 4) +
  facet_wrap(~drug, scales = "free_y", ncol = 1) +
  theme_minimal() +
  labs(title = "Figure 3.4: Generic vs branded by release type, within each drug (England)",
       subtitle = "Release-type split is only useful for Methylphenidate -- Lisdexamfetamine has no\ntrue IR form, and Dexamfetamine's MR products have ~0 real prescribing volume here.",
       x = "Date", y = "Prescriptions per month (day-adjusted)", color = "Brand", linetype = "Release type",
       caption = SHORTAGE_CAPTION) +
  scale_color_manual(values = BRAND_COLOURS) +
  scale_y_continuous(labels = scales::unit_format(suffix = "k", scale = 0.001, sep = ""),
                     limits = c(0, NA)) +
  theme(legend.position = "bottom", strip.text = element_text(face = "bold"),
        plot.subtitle = element_text(size = 9, color = CB_GREY)) +
  caption_theme

ggsave(paste0(output_dir_plots, "figure_3_4.jpg"), plot = fig3_4, dpi = 300,
       width = 9, height = 11, units = "in")

#### Figure 3.5 — Methylphenidate substitution, by category (subsetted, not indexed) ####
# Shortage-affected ("Alerted") and shortage-unaffected ("Non-alerted") MR
# brands are drawn on the SAME panel (two colours) for direct comparison,
# instead of two separate facets. Generic MR and IR remain their own
# single-line facets.
mph_substitution <- OP_prescriptions %>%
  left_join(BNF_codes_measures %>%
              select(bnf_code, is_methylphenidate, is_MR_methylphenidate, is_generic, is_shortage_affected),
            by = "bnf_code") %>%
  filter(is_methylphenidate) %>%
  mutate(category = case_when(
    is_shortage_affected                ~ "Shortage-affected MR brands",
    is_MR_methylphenidate & !is_generic  ~ "Shortage-unaffected MR brands",
    is_MR_methylphenidate & is_generic   ~ "Generic MR",
    !is_MR_methylphenidate               ~ "IR"
  )) %>%
  group_by(date, category) %>%
  summarise(items = sum(items), .groups = "drop") %>%
  day_adjust(date, items) %>%
  mutate(
    category = factor(category, levels = c("Shortage-affected MR brands", "Shortage-unaffected MR brands",
                                           "Generic MR", "IR")),
    panel = case_when(
      category %in% c("Shortage-affected MR brands", "Shortage-unaffected MR brands") ~ "MR brands: shortage-affected vs unaffected",
      TRUE ~ as.character(category)
    ),
    panel = factor(panel, levels = c("MR brands: shortage-affected vs unaffected", "Generic MR", "IR"))
  )

MPH_SUBSTITUTION_COLOURS <- c(
  "Shortage-affected MR brands"   = SHORTAGE_STATUS_COLOURS[["Shortage-affected"]],
  "Shortage-unaffected MR brands" = SHORTAGE_STATUS_COLOURS[["Shortage-unaffected, same brand"]],
  "Generic MR"                    = CB_STEELBLUE,
  "IR"                            = CB_ORANGE
)

fig3_5 <- ggplot(mph_substitution, aes(x = date, y = items_monthly_rate, color = category, group = category)) +
  geom_line(linewidth = 1) +
  geom_vline(xintercept = shortage_date, linetype = 4) +
  facet_wrap(~panel, scales = "free_y", ncol = 2) +
  theme_minimal() +
  labs(title = "Figure 3.5: Methylphenidate substitution, by category",
       subtitle = "Shortage-affected and shortage-unaffected MR brands are shown on the same panel for direct comparison.",
       x = "Date", y = "Prescriptions/month (day-adjusted)", color = "",
       caption = SHORTAGE_CAPTION) +
  scale_color_manual(values = MPH_SUBSTITUTION_COLOURS) +
  scale_y_continuous(labels = scales::unit_format(suffix = "k", scale = 0.001, sep = "")) +
  guides(color = guide_legend(override.aes = list(linewidth = 1))) +
  theme(legend.position = "bottom", strip.text = element_text(face = "bold", size = 9),
        plot.subtitle = element_text(size = 9, color = CB_GREY)) +
  caption_theme

ggsave(paste0(output_dir_plots, "figure_3_5.jpg"), plot = fig3_5, dpi = 300,
       width = 10, height = 8, units = "in")