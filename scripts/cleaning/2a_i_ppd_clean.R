# Clean PPD datasets from 1a ---------------------------------------------
rm(list=ls())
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




# keys: postcode, building_id, unit_id

# backups: street_id, is_house (dummy)

# df_prices <- df_prices |> 
#   mutate(
#     # extract ALL number/letter sequences from the paon column (Paon numbers are captured)
#     paon_numbers_extracted = str_extract_all(paon, pattern = "[0-9]+[A-Za-z]?"),
    
#     # convert the list of matches into a single, space-separated string
#     paon_number = sapply(paon_numbers_extracted, paste, collapse = " "),
    
#     # 3. Create paon_letters by removing all numerical patterns *and* their surrounding clutter.
#     paon_letters = str_replace_all(paon, pattern = number_pattern, replacement = " "),
#     paon_letters = str_squish(paon_letters) # Squish removes multiple spaces and leading/trailing ones
#   ) |>
#   select(-paon_numbers_extracted) |> 
#   unite(
#     paon_saon, 
#     paon_number, paon_letters, saon, 
#     sep = " ", na.rm = T, remove = F) |> 
#   unite(
#     address,
#     paon, saon, street, city, district, county, postcode,
#     sep = " ", na.rm = T, remove = F
#   ) |> 
#   mutate(is_house = type %in% c("T", "S", "D")) # indicator for houses (should have nicer addresses)




# save compressed RDS versions of the price and volume PPD data
saveRDS(df_volume, "clean_data/2a_ppd_volume.rds", compress = T)

saveRDS(df_prices, "clean_data/2a_ppd_prices.rds", compress = T)

write_parquet(
  x = df_prices,
  sink = "clean_data/2a_ppd_prices.parquet",
  compression = "snappy"
)
