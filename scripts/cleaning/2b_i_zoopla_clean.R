rm(list=ls())

library(tidyverse)
library(arrow)
library(stringi)

df_start <- readRDS("int_data/zoopla_1.rds")


# minimal processing: remove all non-standard characters, rename important cols
  df <- df_start |> 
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

    is_house = if_else(str_detect(property_type, "house"), 1, 0),

    postcode = pcu
  )


# Interpret property_number with regex -----------------------------------

unit_terms <- c("FLAT", "APARTMENT", "APT", "UNIT", "MAISONETTE", 
                "STUDIO", "PENTHOUSE", "SUITE", "ROOM")

unit_pattern <- paste0("(", paste(unit_terms, collapse = "|"), ")")

# street_terms <- c("STREET", "ROAD", "AVENUE", "DRIVE", "LANE", "WAY", 
#                   "CLOSE", "COURT", "PLACE", "TERRACE", "GARDENS", 
#                   "GROVE", "CRESCENT", "SQUARE", "PARK", "HILL", 
#                   "WALK", "MEWS", "ROW", "VIEW", "GREEN", "RISE",
#                   "VALE", "CIRCUS", "PARADE", "BRIDGE", "QUAY",
#                   # Common abbreviations (in case not expanded)
#                   "ST", "RD", "AVE", "DR", "LN", "CL", "CT", "PL",
#                   "TER", "GDNS", "GR", "CRES", "SQ", "PK")

# street_pattern <- paste0("(", paste(street_terms, collapse = "|"), ")")


safe_opts <- stringi::stri_opts_regex(time_limit = 10)
# Safe Detect
safe_detect <- function(str, pat) {
  stringi::stri_detect_regex(str, pat, opts_regex = safe_opts)
}
# Safe Extract
safe_ext <- function(str, pat) {
  stringi::stri_extract_first_regex(str, pat, opts_regex = safe_opts)
}
# 3. Safe Replace (Returns the text with the match removed/changed)
safe_rep <- function(str, pat, rep) {
  stringi::stri_replace_first_regex(str, pat, rep, opts_regex = safe_opts)
}


n_chunks <- 100
df_list <- df_zoopla |> 
  mutate(chunk = ntile(row_number(), n_chunks)) |> 
  group_split(chunk)

# Process with a loop so you can see progress
results <- list()

for(i in 1:n_chunks) {
  message(paste0("Parsing addresses from chunk ", i, " of ", n_chunks, "..."))
  
  results[[i]] <- df_list[[i]] |> 
mutate(
    case_id = case_when(
      stringi::stri_detect_regex(property_number, "^([0-9]+[A-Z]*|[A-Z ]+)$") ~ 1, # single entity (name or number)
      stringi::stri_detect_regex(property_number, "^[0-9]+[A-Z]* [A-Z ]+$") ~ 2, # number then name
      stringi::stri_detect_regex(property_number, paste0("^(", unit_pattern, ") [0-9]*[A-Z]*$")) ~ 3, # unit id, number
      safe_detect(property_number, paste0("^(", unit_pattern, ") [0-9]*[A-Z]* [A-Z0-9 ]+$")) ~ 4, # unit id, number, building name
      safe_detect(property_number, paste0("^(.+?)\\s+(", unit_pattern, ")\\s*[0-9]*[A-Z]*$")) ~ 5, # building name (number), unit id, number
    )
  ) |> 
  mutate(
    building_id = case_when(
      case_id == 1 ~ property_number,
      case_id == 2 ~ stringi::stri_extract_first_regex(property_number, "(?<=[0-9A-Z] )[A-Z ]+$"),
      case_id == 3 ~ NA_character_,
      case_id == 4 ~ safe_rep(property_number, paste0("^(", unit_pattern, ") [0-9]*[A-Z]*[ ]*"), ""),
      case_id == 5 ~ safe_ext(property_number, paste0("^.*?(?=\\s+", unit_pattern, ")")),

      TRUE ~ property_number # if outside of the defined cases, set building_id = property_number, and unit_id as NA
    ),

    unit_id = case_when(
      case_id == 1 ~ NA_character_,
      case_id == 2 ~ stringi::stri_extract_first_regex(property_number, "^[0-9]+[A-Z]*"),
      case_id == 3 ~ property_number,
      case_id == 4 ~ safe_ext(property_number, paste0("^(", unit_pattern, ") [0-9]*[A-Z]*")),
      case_id == 5 ~ safe_ext(property_number, paste0("(", unit_pattern, ").*$")),

      TRUE ~ NA_character_
    )
  ) |> 
    mutate(
  # fixing common issues with case 3, where building_id is left empty
  # remove the unit_id if it is repeated in the address/street field
      address = if_else(
        str_starts(address, unit_id) & case_id == 3,
        safe_ext(address, paste0("(?<=^", unit_id, "\\s).*$")),
        address
      ),
        street_id = if_else(
        str_starts(street_id, unit_id) & case_id == 3,
        safe_ext(street_id, paste0("(?<=^", unit_id, "\\s).*$")),
        street_id
      ),

    building_id = case_when( # what to use as building_id when it is missing for a flat/apartment
      case_id != 3 ~ building_id,

      !safe_detect(street_id, unit_id) & !is.na(street_id) ~ street_id, # when there street_id doens't just copy unit_id, we use street_id as the building

      is.na(street_id) & safe_detect(address, "(?<![A-Z0-9])(?![A-Z]{1,2}[0-9])[0-9]+(?![A-Z]{2})") ~  # there is a number (not postcode) - we take up to and including the number as building id
        safe_ext(address, "(?<![A-Z0-9])(?![A-Z]{1,2}[0-9])[0-9]+(?![A-Z]{2})"),

      is.na(street_id) & !safe_detect(address, "(?<![A-Z0-9])(?![A-Z]{1,2}[0-9])[0-9]+(?![A-Z]{2})") ~  # there is no number - we take the first two words (better than nothing)
        safe_ext(address, "^[A-Za-z]+[ ]+[A-Za-z]+"),
        
      TRUE ~ building_id
    ),

    # 1. Deduplicate words with 5+ characters (e.g., "Mansion Mansion")
  building_id = stringi::stri_replace_all_regex(
    building_id, "\\b(\\w{5,})\\s+\\1\\b", "$1", case_insensitive = TRUE
  )
    
  )
}
# re-combine the chunks
df_out <- bind_rows(results)


# a function that splits building_id into name and number, also applies to ppd, and we can resolve with either match




# df_subset <- df_zoopla_test_output |> 
#   select(c(postcode, street_id, address, property_number, building_id, unit_id, case_id)) |> 
#   head(n=1000)

# view(df_subset)

# df_to_view <- as.data.frame(df_subset)
# attributes(df_to_view)$pandas.index <- NULL # Just in case
# attr(df_to_view, "dot") <- NULL             # Kill magrittr baggage
# View(df_to_view, title = "Clean_Subset")

# # check missing building_ids
# na_data <- df_zoopla_test_output[is.na(df_zoopla_test_output$building_id), ]

# na_subset <- na_data |> 
#   select(c(postcode, street_id, address, property_number, building_id, unit_id, case_id))

# View(na_subset)








saveRDS(df_out, file = "clean_data/2b_zoopla.rds", compress = T)

write_parquet(
  x = df_out,
  sink = "clean_data/2b_zoopla.parquet",
  compression = "snappy"
)






  























