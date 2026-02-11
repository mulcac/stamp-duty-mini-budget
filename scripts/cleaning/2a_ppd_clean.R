# Clean PPD datasets from 1a ---------------------------------------------
rm(list=ls())
source("scripts/cleaning/2_cleaning_functions.R")

library(tidyverse)
library(arrow)

# read in long version from 1a
df_long <- readRDS("int_data/1a_ppd.rds")

df_long <- df_long |> 
  mutate(month = floor_date(datetime, "month"),)

# create quantity datset - treated if price >= £125,000, monthly time panel
df_volume <- df_long |> 
  mutate(
    treated = if_else(price >= 125000, 1, 0),
    
    is_house = if_else(type %in% c("D", "S", "T"), 1, 0),
    newbuild = if_else(newbuild == "Y", 1, 0)
  ) |> 
  group_by(month, treated, is_house, newbuild) |> 
  summarise(volume = n(), .groups = "drop") |> 
  mutate(
    lvolume = log(volume) # log volumes - useful for analysis
  )


# clean up long dataset into price dataset for join in 3a
df_prices <- df_long |> 
  mutate(
  across(
    where(is.character),
    ~ str_replace_all(.x, "[^A-Za-z0-9 -]", "") |> # remove non-standard characters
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

df_prices_out <- df_prices |>
  split_text_num() |> 
  launder_data()


# save compressed RDS versions of the price and volume PPD data
saveRDS(df_volume_out, "clean_data/2a_ppd_volume.rds", compress = T)

saveRDS(df_prices_out, "clean_data/2a_ppd_prices.rds", compress = T)