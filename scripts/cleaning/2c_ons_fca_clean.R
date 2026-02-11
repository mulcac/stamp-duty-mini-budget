rm(list=ls())

library(tidyverse)
library(readxl)
library(janitor)

df_ruc <- read_csv("raw_data/ons_rural_urban_classification.csv")

df_pc_lookup <- read_csv("raw_data/ons_postcode_msoa_lookup.csv")

df_region_lookup <- read_csv("raw_data/ons_region_district_lookup.csv")

df_ruc <- df_ruc |> 
  mutate(
    msoa = MSOA21CD,
    ruc = Urban_rural_flag
  ) |> 
  select(c(msoa, ruc))

df_pc_lookup <- df_pc_lookup |> 
  mutate(
      postcode = pcds,
      msoa = msoa21cd,
      district = ladcd
  ) |> 
  select(c(postcode, msoa, district))

df_combined <- df_pc_lookup |> 
  inner_join(df_ruc, by = "msoa") |> 
  mutate(
    postcode = str_replace_all(postcode, " ", ""),
    is_urban = if_else(ruc == "Urban", 1, 0)
  ) |> 
  select(-c(ruc, msoa))


write_rds(x = df_combined,
          file = "clean_data/2c_ons_ruc.rds", 
          compress = "gz"
)


df_region_lookup <- df_region_lookup |> 
  mutate(
    district = LAD21CD,
    region = RGN21NM
  ) |> 
  select(c(district, region))
  
  
df_pc_region_lookup <- df_pc_lookup |> 
  left_join(
    df_region_lookup,
    by = "district",
    relationship = "many-to-many"
  ) |> 
  filter(!is.na(region)) |> 
  mutate(postcode = str_replace_all(postcode, " ", ""))


write_rds(x = df_pc_region_lookup,
          file = "clean_data/2c_ons_lookup.rds", 
          compress = "gz"
)


##########################################################################

# FCA Data ---------------------------------------------------------------

##########################################################################
# data from: https://www.fca.org.uk/data/product-sales-data/mortgages-dashboards

df <- read_excel("raw_data/product-sales-data-mortgages-quarterly-2024.xlsx") |> 
  clean_names() |> 
  mutate(quarter_date = yq(date))

df_ltv <- df |> 
  filter(
    str_detect(mortgages_grouped_by, "LTV") | str_detect(mortgages_grouped_by, "interest rate")
  )





# Share of 90%+ LTV ------------------------------------------------------

df_ltv_comparison <- df_ltv |> 
  filter(mortgages_grouped_by %in% c(
    "Number of sales by loan-to-value (LTV) ratio",
    "Number of sales by loan-to-value (LTV) ratio for new build properties"
  )) |> 
  pivot_wider(
    id_cols = c(postcode_region, date, quarter_date, category),
    names_from = mortgages_grouped_by,
    values_from = number_of_sales,
    values_fill = 0
  ) |> 
  rename(
    total_sales = `Number of sales by loan-to-value (LTV) ratio`,
    newbuild_sales = `Number of sales by loan-to-value (LTV) ratio for new build properties`
  ) |> 
  mutate(
    non_newbuild_sales = total_sales - newbuild_sales
  )

df_ltv_dummy <- df_ltv_comparison |> # this gives us a little more power by splitting into new-builds and non-newbuilds
  pivot_longer(
    cols = c(newbuild_sales, non_newbuild_sales),
    names_to = "property_type",
    values_to = "sales_count"
  ) |> 
  mutate(
    newbuild = if_else(property_type == "newbuild_sales", 1, 0)
  ) |> 
  group_by(postcode_region, quarter_date, newbuild) |> 
  summarise(
    ltv_90plus_count = sum(sales_count[category %in% c(">90% - <=95%", ">95%")], na.rm = TRUE),
    total = sum(sales_count, na.rm = TRUE),
    share_90plus_ltv = ltv_90plus_count / total,
    .groups = "drop"
  )


# Median LTV -------------------------------------------------------------

df_median_ltv <- df_ltv |> 
  filter(mortgages_grouped_by == "Median loan-to-value (LTV) ratios (%)") |> 
  mutate(median_ltv = number_of_sales) |> 
  select(c(postcode_region, quarter_date, median_ltv))


# Variable Interest Rates ------------------------------------------------

# Share of mortgages which are fixed/variable
df_variable_share <- df_ltv |> 
  filter(mortgages_grouped_by == "Number of sales by interest rate type") |> 
  pivot_wider(
    id_cols = c(postcode_region, date, quarter_date),
    names_from = category,
    values_from = number_of_sales
  ) |> 
  mutate(
    total_sales = `Fixed Rate` + `Variable Rate` + Other,
    variable_share = `Variable Rate` / total_sales,
    fixed_share = `Fixed Rate` / total_sales
  ) |> 
  select(c(postcode_region, quarter_date, variable_share, fixed_share))



df_fca_out <- df_median_ltv |> 
  left_join(
    df_variable_share,
    by = c("postcode_region", "quarter_date")
  )


write_rds(
  x = df_fca_out,
  file = "clean_data/2c_fca.rds",
  compress = "gz"
)
