#### 01.1_get_ONS_CCG_shapes.R ####
"
Download CCG data from the ONS, plus Sub-ICB Location data for the period after
CCGs were abolished (1 July 2022 -- see note before Part B). 
Sort into table which includes ONS code and ccg name columns.

Requires:
  Internet connection
  
Outputs
  ./data-source/ONS_ccg_all_years.Rdata

NOTES:
- Final line clears all variables in the workspace except pre-exsiting variables and 'ONS_ccg_all_years'.

In 2019-2020, CCG changed to STP:
https://digital.nhs.uk/services/organisation-data-service/archive/change-summary-2020-stp-reconfiguration

CCGs were statutorily abolished on 1 July 2022 under the Health and Care Act 2022,
with their statutory functions transferring to Integrated Care Boards (ICBs). The
106 CCG-level areas themselves were NOT merged into the (much coarser, 42-strong)
ICBs -- they were kept largely intact and renamed 'Sub Integrated Care Board
Locations' (Sub ICB Locations / SICBL). SICBL is the actual granularity-matched
successor to CCG; ICB is a different, coarser geography that would collapse this
analysis's neighbourhood-level resolution. See Part B below.
https://digital.nhs.uk/services/organisation-data-service/integrated-care-boards
https://www.ons.gov.uk/methodology/geography/ukgeographies/healthgeography

Data are sourced from the ONS:
https://geoportal.statistics.gov.uk/search?q=Clinical%20Commissioning%20Groups&sort=name

2015: 
https://geoportal.statistics.gov.uk/datasets/ccg-july-2015-ultra-generalised-clipped-boundaries-in-england/

2016:
https://geoportal.statistics.gov.uk/datasets/ccg-apr-2016-ultra-generalised-clipped-boundaries-in-england/

2017:
https://geoportal.statistics.gov.uk/datasets/ccg-apr-2017-ultra-generalised-clipped-boundaries-in-england-v4/

2018:
https://geoportal.statistics.gov.uk/datasets/ccg-apr-2018-ultra-generalised-clipped-boundaries-in-england/

2019:
https://geoportal.statistics.gov.uk/datasets/ons::clinical-commissioning-groups-april-2019-boundaries-en-buc/explore

2020:
https://geoportal.statistics.gov.uk/datasets/ons::clinical-commissioning-groups-april-2020-ultra-generalised-boundaries-en

Details for a specific CCG code can be checked on Open Prescribing:
https://openprescribing.net/api/1.0/org_code/?exact=true&q=70F


Downloading files / retreiving JSON data

Data for boundaries are retreived directly from the API as JSON data.
The corresponding JSON for each link above can be found manually by opening the link then:

1. On the left panel, click 'View full details'
2. On the right panel, expand 'View API Resources' tab and click 'Open in API Explorer'
3. Text copied from the 'Query URL' text box

They are for the lowest resolution available (ultrageneralised) to save time spent in unnecessary details in  downloading, loading, and rendering.


"
#### Import libraries ####
library(sf)
library(tidyverse) 

# library(tidyverse)
# library(DBI)
# library(httr)
# library(jsonlite)

Sys.setenv(GDAL_HTTP_USERAGENT = "Mozilla/5.0 (compatible; R script)")

#### Workspace setup ####
# log existing variables
existing_vars = ls()

# get directory of current script and set it as working directory
filedir <- dirname(rstudioapi::getSourceEditorContext()$path)
setwd(filedir)
getwd()

setwd("C:/Users/EliadaIdehen/Documents/ADHD Project")

# create data folder if not yet existent
if (!dir.exists("./data")) {
  dir.create("./data")
}

# create source data folder if not yet existent
if (!dir.exists("./data-source")) {
  dir.create("./data-source")
}

#### PART A: CCG boundaries, 2015-2020 (unchanged) ####

# Create a dataframe which includes URLs and dates
boundaries_df <- data.frame(
  date = c("2015-07","2016-04","2017-04","2018-04", "2019-04", "2020-04"),
  url = c(
    
    #2015
    "https://services1.arcgis.com/ESMARspQHYMw9BZ9/arcgis/rest/services/CCG_July_2015_UGCB_in_England_2022/FeatureServer/0/query?where=1%3D1&outFields=*&outSR=4326&f=json",
    
    #2016    
    "https://services1.arcgis.com/ESMARspQHYMw9BZ9/arcgis/rest/services/CCG_Apr_2016_UGCB_in_England_2022/FeatureServer/0/query?where=1%3D1&outFields=*&outSR=4326&f=json",
    
    #2017    
    "https://services1.arcgis.com/ESMARspQHYMw9BZ9/arcgis/rest/services/CCG_Apr_2017_UGCB_in_England_V4_2022/FeatureServer/0/query?where=1%3D1&outFields=*&outSR=4326&f=json",
    
    #2018
    "https://services1.arcgis.com/ESMARspQHYMw9BZ9/arcgis/rest/services/CCG_Apr_2018_UGCB_in_England_2022/FeatureServer/0/query?where=1%3D1&outFields=*&outSR=4326&f=json",
    
    #2019
    "https://services1.arcgis.com/ESMARspQHYMw9BZ9/arcgis/rest/services/Clinical_Commissioning_Groups_April_2019_Boundaries_EN_BUC_2022/FeatureServer/0/query?where=1%3D1&outFields=*&outSR=4326&f=json",
    
    #2020
    "https://services1.arcgis.com/ESMARspQHYMw9BZ9/arcgis/rest/services/Clinical_Commissioning_Groups_April_2020_Ultra_Generalised_Boundaries_EN_2022/FeatureServer/0/query?where=1%3D1&outFields=*&outSR=4326&f=json"))


# Loop through calling the API, downloading data, sorting, and adding to dataframe to output
for (row_n in 1:dim(boundaries_df)[1]){
  
  #Read the Json file
  shp_data_all <- read_sf(boundaries_df$url[row_n])
  
  # Identify columns in target file
  cols_ccg_info <- c(grep("ccg..cd", colnames(shp_data_all), ignore.case=TRUE), 
                     grep("ccg..nm", colnames(shp_data_all), ignore.case=TRUE))
  
  # Choose columns for CCG name, CCG code, and geometry
  shp_data <- shp_data_all %>% select(all_of(cols_ccg_info), "geometry")
  
  # Rename for output
  colnames(shp_data)[grep("ccg..cd", colnames(shp_data), ignore.case=TRUE)] <- "ccg_code"
  colnames(shp_data)[grep("ccg..nm", colnames(shp_data), ignore.case=TRUE)] <- "ccg_name"
  colnames(shp_data)[colnames(shp_data) == "geometry"] <- "geom"
  
  # Add date column
  shp_data <- shp_data %>% mutate(date = boundaries_df$date[row_n])
  
  # Set the geometry column
  st_geometry(shp_data) <- "geom"
  
  # Add to output file or create if does not yet exist
  if (exists("ONS_ccg_all_years")) {
    ONS_ccg_all_years <- rbind(ONS_ccg_all_years, shp_data)        
  } else {
    ONS_ccg_all_years <- shp_data
  }
}


### PART B: Sub-ICB Location boundaries, July 2022 onwards (new) ####
"
CCGs stopped existing as of 1 July 2022. Whatever your prescribing pull covers
from that date onwards needs Sub-ICB Location boundaries instead, joined the same
way -- see the note at the top of this file for why SICBL and not ICB.

Simplest source: OpenPrescribing's own API returns Sub-ICB Location boundaries
directly as GeoJSON, still under the org_type=ccg parameter (kept for backward
compatibility, which is also why nothing in 00.4 or 02.0 needs to change because
of the rename -- only this boundary fetch does).
https://openprescribing.net/api/1.0/org_location/?org_type=ccg

This returns CURRENT boundaries only, not per-vintage historical snapshots the
way the ONS CCG files above did. That's fine for most purposes -- SICBL
boundaries are mostly just renamed CCG boundaries and rarely change -- but if you
need a specific historical vintage (e.g. to match one of the handful of areas
that *did* change boundary in 2022), pull the dated ONS Sub-ICB Location files
instead, the same way Part A does. One confirmed starting point:
https://services1.arcgis.com/ESMARspQHYMw9BZ9/arcgis/rest/services/SICBL_JUL_2022_EN_BFE/FeatureServer/0/query?where=1%3D1&outFields=*&outSR=4326&f=json
(That's the BFE/full-extent tier, not the ultra-generalised tier Part A uses --
I could confirm the ultra-generalised SICBL dataset exists on the geoportal but
not its exact service-name slug. Find it the same way the docstring above already
describes: open the dataset's ONS geoportal page, 'View full details' -> 'View
API Resources' -> 'Open in API Explorer' -> copy the Query URL. Same method you
used to build Part A, just searching 'Sub Integrated Care Board Locations
(<vintage>) Boundaries EN BUC' instead of 'Clinical Commissioning Groups'.)
"

sicbl_data_all <- read_sf("https://openprescribing.net/api/1.0/org_location/?org_type=ccg")

print(colnames(sicbl_data_all))

# Identify columns in target file 
cols_sicbl_info <- c(grep("code", colnames(sicbl_data_all), ignore.case=TRUE)[1], 
                     grep("name", colnames(sicbl_data_all), ignore.case=TRUE)[1])


sicbl_data <- sicbl_data_all %>% select(all_of(cols_sicbl_info), "geometry")

colnames(sicbl_data)[1] <- "ccg_code"
colnames(sicbl_data)[2] <- "ccg_name"
colnames(sicbl_data)[colnames(sicbl_data) == "geometry"] <- "geom"

st_geometry(sicbl_data) <- "geom"          # <- moved up, fixes the sf_column pointer

sicbl_data <- st_transform(sicbl_data, 4326)   # now this works

sicbl_data <- sicbl_data %>% mutate(date = "2022-07")

ONS_ccg_all_years <- rbind(ONS_ccg_all_years, sicbl_data)

ONS_ccg_all_years <- ONS_ccg_all_years %>%
  st_make_valid() %>%
  group_by(ccg_code, ccg_name, date) %>%
  summarise(geom = st_union(geom), .groups = "drop")


# This is now saved later after joining with ccg codes
file <- "./data-source/ONS_ccg_all_years.RData"
save(list = c("ONS_ccg_all_years"), file = file)

# Remove all variables except pre-existing variables and "ONS_ccg_all_years"
rm(list=setdiff(ls(), c(existing_vars, "ONS_ccg_all_years")))


