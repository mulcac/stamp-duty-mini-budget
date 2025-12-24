rm(list=ls())
library(tidyverse)
library(fuzzyjoin)

ppd_df <- read_rds("clean_data/2a_ppd_prices.rds")

zoopla_df <- read_rds("clean_data/2b_zoopla.rds")




# PROCESS OUTLINE FROM CLAUDE
# Step 1: Exact join on postcode (fast, reduces search space)
candidates <- ppd_df %>%
  inner_join(zoopla_df, by = "postcode", suffix = c("_ppd", "_zoopla"))

# Step 2: Fuzzy match on building number and unit within postcode groups
matched <- candidates %>%
  mutate(
    # Building number match (should be quite strict)
    building_match = stringdist(building_id_ppd, building_id_zoopla, 
                                method = "jw") <= 0.1,  # Very similar, can relax if needed
    
    # Unit match (more lenient, handle missing) - ADD MORE WEIRD CASES HERE
    unit_match = case_when(
      is.na(unit_ppd) & is.na(unit_zoopla) ~ TRUE,  # Both missing = match
      is.na(unit_ppd) | is.na(unit_zoopla) ~ FALSE, # One missing = no match
      TRUE ~ stringdist(unit_ppd, unit_zoopla, method = "jw") <= 0.2
    )
  ) %>%
  filter(building_match, unit_match)
  









