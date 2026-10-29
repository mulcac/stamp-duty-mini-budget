rm(list=ls())
library(tidyverse)
library(fixest)
library(scales)


# Set parameters and import ----------------------------------------------

# FIXED - do not edit
treat_date <- as.Date("2022-10-01")
treat_threshold <- 125000

# 9 months either side of treatment
start_date <- as.Date("2022-01-01")
end_date <- as.Date("2023-06-30")

lower_price <- 75000  # to avoid non-sale transfers
upper_price <- 175000

buffer <- 2000 # remove sales within this range close to treatment threshold

df_long <- read_rds("clean_data/4_volume_master.rds")

df_master <- df_long |> 
  filter(
    price <= upper_price & price >= lower_price &
    !(price <= treat_threshold + buffer & price >= treat_threshold - buffer) &
    month >= start_date & month <= end_date
  ) |> 
  mutate(
    treated = if_else(price >= treat_threshold, 1, 0),
    is_house = if_else(type %in% c("D", "S", "T"), 1, 0),
    newbuild = if_else(newbuild == "Y", 1, 0)
  )

df_twogroup <- df_master |> 
  group_by(month, treated) |> 
  summarise(
    volume = n(),
    .groups = "drop") |> 
  mutate(
    lvolume = log(volume),
    post = if_else(month >= treat_date, 1, 0)
  )

df_regions <- df_master |> 
  group_by(month, treated, region) |> 
  summarise(
    volume = n(),
    .groups = "drop") |> 
  mutate(
    lvolume = log(volume),
    post = if_else(month >= treat_date, 1, 0)
  )

df_price_bins <- df_master |> 
  mutate(
    price_bin = floor(price / 5000) * 5000 
  ) |> 
  group_by(month, treated, price_bin) |> 
  summarise(
    volume = n(),
    .groups = "drop"
  ) |> 
  mutate(
    lvolume = log(volume),
    post = if_else(month >= treat_date, 1, 0)
  )




md_twfe_vol_twogroup <- df_twogroup |> 
  feols(lvolume ~ treated:post | month + treated, data = _)
  
md_twfe_vol_regions <- df_regions |> 
  feols(lvolume ~ treated:post | region + month + treated, cluster = ~region, data = _)

md_twfe_vol_pricebins <- df_price_bins |> 
  feols(lvolume ~ treated:post | price_bin + month, cluster = ~price_bin, data = _)


summary(md_twfe_vol_twogroup)
summary(md_twfe_vol_regions)
summary(md_twfe_vol_pricebins)





