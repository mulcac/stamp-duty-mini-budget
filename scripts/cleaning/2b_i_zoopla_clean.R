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
  )) 


# extra IDs - for cases and clarifying unclear matches
df_zoopla <- df |> 
  mutate(
    street_id = street_name,

    is_house = if_else(str_detect(property_type, "house"), 1, 0)
  )


unit_terms <- c("FLAT", "APARTMENT", "APT", "UNIT", "MAISONETTE", 
                "STUDIO", "PENTHOUSE", "SUITE", "ROOM")

unit_pattern <- paste0("(", paste(unit_terms, collapse = "|"), ")")

# generate unique ID variables
df_zoopla <- df_zoopla |> 
  mutate(
    # 3 main IDs, sufficient for most cases
    postcode = pcu
  ) |> 
  mutate(
    new_vars = case_when(
      # simple case: building ID contains a single number or name
      (!str_detect(property_number, " ") & !is.na(property_number)) ~ 
        tibble(building_id = property_number, unit_id = NA_character_),

      # house/unit number, followed by character-only string (hopefully building number). could add is_house==0 condition
      (str_detect(property_number, "^\\d+[A-Z]*\\s+[A-Z]+$") & !str_detect(property_number, unit_pattern)) ~ 
        tibble(building_id = str_extract(property_number, "[A-Z]+$"), unit_id = str_extract(property_number, "^\\d+[A-Z]*")),
    )
  )

df_zoopla



# |> 
#     rename(
#       postcode = pcu,
#       paon_saon = property_number,
#       raw_address = address
#     ) |> 
#     unite(
#       address,
#       paon_saon, street_name, post_town, county, postcode,
#       sep = " ", na.rm = T, remove = F
#     )
    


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
  























