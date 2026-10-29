rm(list=ls())

library(tidyverse)
library(janitor)

df_long <- read_rds("clean_data/2a_ppd_volume.rds")

df_ons_lookup <- read_rds("clean_data/2c_ons_lookup.rds")
df_ons_ruc <- read_rds("clean_data/2c_ons_ruc.rds")

df_bankrate <- read_csv("raw_data/bank_rate_ts.csv") |> 
  clean_names() |> 
  mutate(month = floor_date(dmy(df_bankrate$date), "month")) |> 
  select(-date) |> 
  group_by(month) |> 
  slice(1) |> 
  ungroup()


df_ons <- df_long |> 
  left_join(
    df_ons_ruc,
    by = "postcode",
    relationship = "many-to-one",
    suffix = c("_name", "")
  ) |> 
  left_join(
    df_ons_lookup,
    by = c("postcode", "district"),
    relationship = "many-to-one"
  )

df_fca <- read_rds("clean_data/2c_fca.rds")

df_long <- df_ons |> 
  left_join(
    df_fca,
    by = join_by(region == postcode_region, quarter == quarter_date),
    relationship = "many-to-many"
  ) 


df_out <- df_long |> 
  left_join(
    df_bankrate,
    by = "month",
    relationship = "many-to-one"
  )


write_rds(x = df_out,
          file = "clean_data/4_volume_master.rds", 
          compress = "gz"
)
