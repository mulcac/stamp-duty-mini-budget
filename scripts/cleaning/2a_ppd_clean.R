# Clean PPD datasets from 1a ---------------------------------------------
rm(list=ls())
source("scripts/cleaning/2_cleaning_functions.R")

library(tidyverse)
library(arrow)

# read in long version from 1a
df_long <- readRDS("int_data/1a_ppd.rds")

# create quantity datset - treated if price >= £125,000, monthly time panel
df_volume <- df_long |> 
  mutate(
    treated = if_else(price >= 125000, 1, 0),
    month = floor_date(datetime, "month")
  ) |> 
  group_by(month, treated) |> 
  summarise(volume = n(), .groups = "drop") |> 
  mutate(
    lvolume = log(volume) # log volumes - useful for analysis
  )



# clean up long dataset into price dataset for join in 3a
df_prices <- df_long |> 
  mutate(
  across(
    where(is.character),
    ~ str_replace_all(.x, "[^A-Za-z0-9 ]", "") |> # remove non-standard characters
      toupper() |> 
      str_squish()
  )) 
  

number_pattern <- "\\s*[0-9]+[A-Za-z]?\\s*|\\s*[0-9]+[A-Za-z]?[,.\\s]*"

# generate 3 unique key variables
df_prices <- df_prices |> 
  mutate(
    postcode = postcode,

    building_id = paon,

    unit_id = saon,

    street_id = street,

    is_house = if_else(type %in% c("D", "S", "T"), 1, 0)
  )

df_volume_out <- df_volume

df_prices_out <- split_text_num(df_prices)

# df_prices_final <- df_prices |> 
#   mutate(
#     # --- BUILDING SPLIT ---
#     # Keep it simple: first group of digits + any suffix is the number
#     building_num  = safe_ext(building_id, "[0-9]+[A-Za-z]*"),
#     # Everything else is the text/name
#     building_text = safe_rep(building_id, "[0-9]+[A-Za-z]*", "") |> 
#                     stringi::stri_replace_all_regex("\\s+", " ") |> 
#                     stringi::stri_trim_both(),

#     # --- UNIT SPLIT ---
#     # More flexible: digits OR single letters (Unit C) at the end
#     unit_num  = safe_ext(unit_id, "([0-9]+[A-Za-z]*|\\b[A-Z]\\b)$"),
#     # Labels like 'Flat' or 'Apartment'
#     unit_text = safe_rep(unit_id, "([0-9]+[A-Za-z]*|\\b[A-Z]\\b)$", "") |> 
#                 stringi::stri_trim_both()
#   ) |>
#   # Final polish: Convert to upper for case-insensitive joining
#   mutate(across(c(building_text, unit_text, building_num, unit_num), stringi::stri_trans_toupper))






# save compressed RDS versions of the price and volume PPD data
saveRDS(df_volume_out, "clean_data/2a_ppd_volume.rds", compress = T)

saveRDS(df_prices_out, "clean_data/2a_ppd_prices.rds", compress = T)

write_parquet(
  x = df_prices_out,
  sink = "clean_data/2a_ppd_prices.parquet",
  compression = "snappy"
)
