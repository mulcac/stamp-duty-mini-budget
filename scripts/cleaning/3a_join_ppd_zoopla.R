rm(list=ls())
library(tidyverse)
library(fuzzyjoin)

ppd_df <- read_rds("clean_data/2a_ppd_prices.rds")

zoopla_df <- read_rds("clean_data/2b_zoopla.rds")

# WAYS TO MERGE
  # POSTCODE - AT HIGHER SECTORS, THEN AT LOWER LEVEL 
    # needs to match exactly
  # PROPERTY TYPE: FLAT/MAISONETTE (F) / DETACHED (D) / SEMI- (S) / TERRACED (T) / ANY-OTHER (O) - need to convert Zoopla to match PPD codes
    # should match exactly - but we should hang on to missing values
  # STREET (PPD) STREET_NAME (Zoopla)
    # should be a close match, but unlikely all will be perfect matches
  # PAON + SAON (if present in PPD) / PROPERTY_NUMBER (Zoopla) 
    # ideally as a last step within groups


  
postcode_joined <- ppd_df |> 
  inner_join(
    zoopla_df,
    by = "postcode",
    suffix = c("_ppd", "_zoopla")
  )








