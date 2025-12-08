rm(list=ls())

library(tidyverse)

sample <- read_csv("raw_data/zoopla-data-gen2-sale-valid-property-id-year-2021.csv", n_max = 1000)

#exclude_dangerous_cols <- c("address", "property_number", "street_name", "post_town", "county")

# process_chunk <- function(chunk, pos) {
#   message("Processing rows starting at: ", pos)
#   chunk |> 
#     mutate(original_row = pos + row_number() - 1) |> 
#     select(property_id, zoopla_year, start_date, end_date,
#            pcu, pcu_sector, pcu_outcode, pcu_district, pcu_incode,
#            address, property_number, street_name, 
#            post_town, county, country,
#            epc_list, property_type # relevant variables only - NEED TO ADD CHARACTERISTICS OF INTEREST LATER
#            ) |> 
#     mutate(across(
#             .cols = where(is.character) & !all_of(exclude_dangerous_cols),
#       ~ str_remove_all(.x, '\\["|"\\]')
#     ))
# }

process_chunk <- function(chunk, pos) {
  message("Processing rows starting at: ", pos)
  chunk |> 
    mutate(original_row = pos + row_number() - 1) |> 
    select(property_id, zoopla_year, start_date, end_date,
           pcu, pcu_sector, pcu_outcode, pcu_district, pcu_incode,
           address, property_number, street_name, 
           post_town, county, country,
           epc_list, property_type
           ) |> 
    mutate(across(
      where(is.character),
      ~ str_remove_all(.x, '\\["|"\\]')
    ))
}



# Import Files -----------------------------------------------------------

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


# clean_numbers_test_2 <- df_2021 |> 
#   mutate(
#     paon_saon = str_replace_all(property_number, ",", "") |> 
#       toupper(),
#           across(
#       where(is.character),
#       ~ .x |>
#         str_replace('^\\["', '') |>   # leading ["
#         str_replace('"]$', '') |>     # trailing "]
#         str_replace(', *$', '') |>    # trailing comma
#         str_replace('^"+', '') |>     # leading quote (extra safety)
#         str_trim()                    # trim whitespace
#     )
    
#   )

#   clean_numbers_test_1 <- df_2021 |> 
#   mutate(
#     paon_saon = str_replace_all(property_number, ",", "") |> 
#       toupper()
#   )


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



df <- df_zoopla_all |> 
  group_by(property_id) |> 
  slice_tail(n=1) |> 
  ungroup() 





# Clean Addresses --------------------------------------------------------

# we need some code that fixes common problems with Zoopla address formatting
# and formats in a comparable way to the PPD dataset




  df_test <- df |> 
  mutate(
  across(
    where(is.character),
    ~ str_replace_all(.x, "[^A-Za-z0-9 ]", "") |> 
      toupper()
  )) |> 
    rename(
      postcode = pcu,
      paon_saon = property_number
    ) |> 
    mutate(combined_address = paste(paon_saon, street_name, sep = " ")) # address for matching unmatched stragglers within full postcode areas



# |> 
#   mutate(
#       across(
#       where(is.character),
#       ~ .x |>
#         str_replace('^\\["', '') |>   # leading ["
#         str_replace('"]$', '') |>     # trailing "]
#         str_replace(', *$', '') |>    # trailing comma
#         str_replace('^"+', '') |>     # leading quote (extra safety)
#         str_trim()                    # trim whitespace
#     ),

    # # When property_number is empty, extract number from street_name
    # property_number = if_else(
    #   property_number == "",
    #   str_extract(street_name, "^[^\\s]+"),  # everything up to first space
    #   property_number
    # ),
    # # Clean street_name by removing extracted number if property_number was empty
    # street_name = if_else(
    #   property_number == str_extract(street_name, "^[^\\s]+"),
    #   str_remove(street_name, "^[^\\s]+\\s*"),
    #   street_name
    # ),
    # post_town = str_replace_all(post_town, "\\.", " "),
    # across(
    #   where(is.character),
    #   ~ str_to_upper(.x)
    # )
  







# save compressed version of unique properties dataset
saveRDS(df, file = "clean_data/zoopla_21-23.rds", compress = T)







# WAYS TO MERGE
  # POSTCODE - AT HIGHER SECTORS, THEN AT LOWER LEVEL 
    # needs to match exactly
  # PROPERTY TYPE: FLAT/MAISONETTE (F) / DETACHED (D) / SEMI- (S) / TERRACED (T) / ANY-OTHER (O) - need to convert Zoopla to match PPD codes
    # should match exactly - but we should hang on to missing values
  # STREET (PPD) STREET_NAME (Zoopla)
    # should be a close match, but unlikely all will be perfect matches
  # PAON + SAON (if present in PPD) / PROPERTY_NUMBER (Zoopla) 
    # ideally as a last step within groups





