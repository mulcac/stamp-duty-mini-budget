rm(list=ls())
library(tidyverse)

col_names <- c("id", "price", "datetime", "postcode", "type", "newbuild", "duration", "paon", 
               "saon", "street", "locality", "city", "district", "county", "ppd_cat", "record_status")


df_2021 <- read_csv("raw_data/pp-2021-part2.csv", col_names = col_names)
df_2022 <- read_csv("raw_data/pp-2022.csv", col_names = col_names)
df_2023 <- read_csv("raw_data/pp-2023.csv", col_names = col_names)


df_long <- df_2021 |> 
  bind_rows(df_2022) |> 
  bind_rows(df_2023) |> 
  mutate(postcode = str_replace(postcode, " ", ""))

df_volume <- df_long |> 
  mutate(
    treated = if_else(price >= 125000, 1, 0),
    month = floor_date(datetime, "month")
  ) |> 
  group_by(month, treated) |> 
  summarise(volume = n(), .groups = "drop") |> 
  mutate(
    lvolume = log(volume)
  )


# save compressed RDS versions of the price and volume PPD data
saveRDS(df_volume, "clean_data/ppd_21_23_volume.rds", compress = T)
saveRDS(df_long, "clean_data/ppd_21_23_prices.rds", compress = T)



ppd_df <- read_rds("clean_data/ppd_21-23.rds")

# UNRESOLVED:

# numbers appearing in the street name var

# street names appearing in property number / paon_saon var

# dodgy parsing of quotes / safely removing [""] from all strings

