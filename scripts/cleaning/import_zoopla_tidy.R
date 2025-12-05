rm(list=ls())

library(tidyverse)

sample <- read_csv("raw_data/zoopla-data-gen2-sale-valid-property-id-year-2021.csv", n_max = 1000)


process_chunk <- function(chunk, pos) {
  message("Processing rows starting at: ", pos)
  chunk |> 
    mutate(original_row = pos + row_number() - 1) |> 
    select(property_id, zoopla_year, start_date, end_date,
           pcu, pcu_sector, pcu_outcode, pcu_district, pcu_incode,
           address, property_number, street_name, 
           post_town, county, country,
           epc_list, property_type # relevant variables only
           ) |> 
    mutate(across(where(is.character), ~str_remove_all(.x, '\\["|"\\]')))
}


df_2021 <- read_csv_chunked(
  "raw_data/zoopla-data-gen2-sale-valid-property-id-year-2021.csv",
  callback = DataFrameCallback$new(process_chunk),
  chunk_size = 100000  # limited - this works on my 8GB RAM
) |> 
  filter(
    country == "England",
    end_date > as.Date("2021-07-01")
         )

df_2022 <- read_csv_chunked(
  "raw_data/zoopla-data-gen2-sale-valid-property-id-year-2022.csv",
  callback = DataFrameCallback$new(process_chunk),
  chunk_size = 100000 
) |> 
  filter(country == "England")


df_2023 <- read_csv_chunked(
  "raw_data/zoopla-data-gen2-sale-valid-property-id-year-2023.csv",
  callback = DataFrameCallback$new(process_chunk),
  chunk_size = 100000
) |> 
  filter(country == "England")




df_zoopla_all <- df_2021 |> 
  bind_rows(df_2022) |> 
  bind_rows(df_2023)

df_zoopla_unique <- df_zoopla_all |> 
  group_by(property_id) |> 
  slice_tail(n=1) |> 
  ungroup()



saveRDS(df_zoopla_combined, file = "clean_data/zoopla_21-23.rds", compress = T)







