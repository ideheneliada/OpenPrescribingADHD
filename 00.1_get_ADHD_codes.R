#### 00.1_get_ADHD_codes.R  ####
"
Calls the OpenPrescribing.net API to retrieve BNF codes for ADHD medications,
searching by BNF CHEMICAL-LEVEL CODE (rather than drug name text) so that
brand-specific presentations are captured alongside generic ones.

URLs used 
https://openprescribing.net/api/1.0/bnf_code/?q=0404000M0
https://openprescribing.net/api/1.0/bnf_code/?q=0404000L0
https://openprescribing.net/api/1.0/bnf_code/?q=0404000U0

Outputs:
  ./data-source/OP_codes.csv

NOTE: Final line clears all variables except pre-existing variables and 'OP_codes'.
"

#### Import libraries ####
library(tidyverse)
library(httr)
library(jsonlite)

#### Workspace setup ####
existing_vars <- ls()
filedir <- dirname(rstudioapi::getSourceEditorContext()$path)
setwd(filedir)
if (!dir.exists("./data-source")) dir.create("./data-source")

#### Define chemical-level BNF codes to search ####
# 0404000M0 = Methylphenidate hydrochloride
# 0404000L0 = Dexamfetamine sulfate
# 0404000U0 = Lisdexamfetamine dimesylate
drug_searches <- list(
  list(query = "0404000M0", class = "methylphenidate"),
  list(query = "0404000L0", class = "dexamfetamine"),
  list(query = "0404000U0", class = "lisdexamfetamine")
)

#### Function: search API by BNF code ####
get_codes_for_drug <- function(query) {
  url <- paste0("https://openprescribing.net/api/1.0/bnf_code/?q=",
                URLencode(query))
  
  attempts <- 1
  max_retries <- 5
  
  repeat {
    resp <- GET(url, add_headers(`User-Agent` = "Mozilla/5.0 (compatible; R script)"))
    
    if (resp$status == 200) break
    
    if (resp$status == 429) {
      if (attempts > max_retries) {
        cat(paste0("\nMax retries reached for: ", query, ". Skipping.\n"))
        return(NULL)
      }
      wait <- 2^attempts
      cat(paste0("\n429 for '", query, "' - waiting ", wait, "s (attempt ", attempts, ")"))
      Sys.sleep(wait)
      attempts <- attempts + 1
      next
    }
    
    cat(paste0("\nAPI return code ", resp$status, " for '", query, "'. Skipping.\n"))
    return(NULL)
  }
  
  result <- fromJSON(rawToChar(resp$content))
  
  if (length(result) == 0 || nrow(result) == 0) {
    cat(paste0("\nNo results for: ", query, "\n"))
    return(NULL)
  }
  
  cat(paste0("\n", nrow(result), " codes found for: ", query))
  return(result)
}

#### Loop through chemical codes and retrieve everything nested under each ####
OP_codes <- tibble()
for (drug in drug_searches) {
  cat(paste0("\n\nSearching for: ", drug$query, " (", drug$class, ")"))
  Sys.sleep(0.5)  # baseline delay
  
  result <- get_codes_for_drug(drug$query)
  
  if (!is.null(result)) {
    result_tagged <- result %>%
      rename(bnf_code = id, bnf_name = name) %>%
      mutate(drug_class = drug$class)
    
    OP_codes <- bind_rows(OP_codes, result_tagged)
  }
}

#### Check what levels came back before filtering ####
cat("\n\nBreakdown by BNF hierarchy level, before filtering:\n")
print(OP_codes %>% count(type))

#### Filter to product-format level only (the real dispensable items) ####
OP_codes <- OP_codes %>%
  filter(type == "product format") %>%
  distinct(bnf_code, .keep_all = TRUE) %>%
  arrange(drug_class, bnf_name)

cat(paste0("\n\nTotal unique product-format BNF codes found: ", nrow(OP_codes), "\n"))
print(OP_codes %>% count(drug_class))

#### Save ####
write_csv(OP_codes, file = "./data-source/OP_codes.csv")
rm(list = setdiff(ls(), c(existing_vars, "OP_codes")))