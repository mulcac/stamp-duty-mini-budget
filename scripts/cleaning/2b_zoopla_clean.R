rm(list=ls())

library(tidyverse)
library(arrow)

df <- readRDS("int_data/zoopla_1.rds")


# minimal processing: remove all non-standard characters, rename important cols
  df <- df |> 
  mutate(
  across(
    where(is.character),
    ~ str_replace_all(.x, "[^A-Za-z0-9 ]", "") |> 
      toupper() # capitalize all letters
  )) |> 
    rename(
      postcode = pcu,
      paon_saon = property_number,
      raw_address = address
    ) |> 
    unite(
      address,
      paon_saon, street_name, post_town, county, postcode,
      sep = " ", na.rm = T, remove = F
    )
    


saveRDS(df, file = "clean_data/2b_zoopla.rds", compress = T)

write_parquet(
  x = df,
  sink = "clean_data/2b_zoopla.parquet",
  compression = "snappy"
)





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
  























