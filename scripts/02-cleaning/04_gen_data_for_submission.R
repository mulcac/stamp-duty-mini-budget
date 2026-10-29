rm(list=ls())
library(tidyverse)

# filter to only these dates to make it smaller
start_date <- as.Date("2022-01-01")
end_date <- as.Date("2023-06-30")

df_volume <- read_rds("clean_data/4_volume_master.rds") |> 
  filter(
    month >= start_date & month <= end_date
  ) |> 
  select(
    c(id, price, datetime, postcode, type, newbuild, county, month, quarter, is_urban, msoa, region, bank_rate)
  )


zoopla_vars <- c("num_bed", "num_bath", "num_receptions")

df_price <- read_rds("clean_data/4_price_master.rds") |> 
  filter(
    !(ctb %in% c("F", "G", "H")) & # remove anomalous CTBs
      month >= start_date & month <= end_date
  ) |> 
  select(
    c(price, datetime, datetime, pcu_outcode, county_p, 
      type, newbuild, lprice, month, quarter, ctb, num_bed, num_bath, num_receptions, 
      is_urban, median_ltv, variable_share)
  ) |> 
    mutate(across(all_of(zoopla_vars), ~sample(., size = n(), replace = FALSE)))




# Save RDS files - test run ----------------------------------------------
write_rds(x = df_volume,
  file = "output/volume_data_replication.rds", 
  compress = "gz"
)

write_rds(
  x = df_price,
  file = "output/price_data_replication.rds", 
  compress = "gz"
)

# Save CSV files - not runnable ------------------------------------------

df_volume_comb <- df_volume |> 
  mutate(source = "Volume")

df_price_comb <- df_price |> 
  mutate(source = "Price")


df_readable_csv <- bind_rows(df_volume_comb, df_price_comb)


write_csv(
  x = df_readable_csv,
  file = "output/combined_dataset.csv"
)




