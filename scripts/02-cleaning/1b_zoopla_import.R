rm(list=ls())

library(tidyverse)

sample <- read_csv("raw_data/zoopla-data-gen2-sale-valid-property-id-year-2021.csv", n_max = 1000) # test case to inspect file format

process_chunk <- function(chunk, pos) {
  message("Processing rows starting at: ", pos)
  chunk |> 
    mutate(original_row = pos + row_number() - 1) |> 
    select(property_id, zoopla_year, start_date, end_date,
           pcu, pcu_sector, pcu_outcode, pcu_district, pcu_incode,
           address, property_number, street_name, 
           post_town, county, country, # address / joining info

           epc_list, property_type, furnished_state,
           num_bed_first, num_bed_last, bed_flag, 
           num_floors_min, num_floors_max,
           num_bathrooms_min, num_bathrooms_max,
           num_receptions_min, num_receptions_max,
           category
           ) |> 
    mutate(across(
      where(is.character),
      ~ str_remove_all(.x, '\\["|"\\]')
    ))
}


# Import Raw Files -----------------------------------------------------------

df_2021 <- read_csv_chunked(
  "raw_data/zoopla-data-gen2-sale-valid-property-id-year-2021.csv",
  callback = DataFrameCallback$new(process_chunk),
  chunk_size = 100000,  # limited - this works on my 8GB RAM
  quote = '"',
  trim_ws = TRUE,
  na = c("", "NA"),
  quoted_na = FALSE
) |> 
  filter(
    country == "England",
    end_date > as.Date("2021-07-01")
         )

df_2022 <- read_csv_chunked(
  "raw_data/zoopla-data-gen2-sale-valid-property-id-year-2022.csv",
  callback = DataFrameCallback$new(process_chunk),
  chunk_size = 100000,
  quote = '"',
  trim_ws = TRUE
) |> 
  filter(country == "England")

df_2023 <- read_csv_chunked(
  "raw_data/zoopla-data-gen2-sale-valid-property-id-year-2023.csv",
  callback = DataFrameCallback$new(process_chunk),
  chunk_size = 100000,
  quote = '"',
  trim_ws = TRUE
) |> 
  filter(country == "England")


# Append and filter ------------------------------------------------------

df_zoopla_all <- df_2021 |> 
  bind_rows(df_2022) |> 
  bind_rows(df_2023)


# remove duplicate listings - take the last listing of each unique property id
df <- df_zoopla_all |> 
  group_by(property_id) |> 
  slice_tail(n=1) |> 
  ungroup() 


saveRDS(df, file = "int_data/1b_zoopla.rds", compress = T)
