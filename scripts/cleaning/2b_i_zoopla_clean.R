rm(list=ls())

library(tidyverse)
library(arrow)
library(stringi)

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

    is_house = if_else(str_detect(property_type, "house"), 1, 0),

    postcode = pcu
  )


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

# # generate unique ID variables
# df_test <- df_zoopla|> 
#   mutate(
#     case_id = case_when(
#       stringi::stri_detect_regex(property_number, "^([0-9]+[A-Z]*|([A-Z]+[ ]*)+)$") ~ 1, # single entity (name or number)
#       stringi::stri_detect_regex(property_number, "^[0-9]+[A-Z]*( [A-Z]+)+$") ~ 2, # number then name
#       stringi::stri_detect_regex(property_number, paste0("^(", unit_pattern, ") [0-9]*[A-Z]*$")) ~ 3, # unit id, number
#       stringi::stri_detect_regex(property_number, paste0("^(", unit_pattern, ") [0-9]*[A-Z]*( [A-Z]+)+( [0-9]*)?$")) ~ 4, # unit id, number, building name
#       stringi:stri_detect_regex(property_number, paste0("^([A-Z0-9 ]+)\\s+(", unit_pattern, ")\\s+[0-9]*[A-Z]*$")) ~ 5, # building name (number), unit id, number

#     )
#   ) |> 
#   mutate(
#     building_id = case_when(
#       case_id == 1 ~ property_number,
#       case_id == 2 ~ stringi::stri_extract_first_regex(property_number, "(?<=[0-9A-Z] )[A-Z ]+$"),
#       case_id == 3 ~ NA_character_,
#       case_id == 4 ~ stringi::stri_replace_first_regex(property_number, paste0("^(", unit_pattern, ") [0-9]*[A-Z]*[ ]*"), ""),
#       case_id == 5 ~ stringi::stri_replace_first_regex(property_number, paste0("^.*?(?=\\s+", unit_pattern, ")")),

#       TRUE ~ property_number

#     ),

#     unit_id = case_when(
#       case_id == 1 ~ NA_character_,
#       case_id == 2 ~ stringi::stri_extract_first_regex(property_number, "^[0-9]+[A-Z]*"),
#       case_id == 3 ~ property_number,
#       case_id == 4 ~ stringi::stri_extract_first_regex(property_number, paste0("^(", unit_pattern, ") [0-9]*[A-Z]*")),
#       case_id == 5 ~ stringi::stri_extract_first_regex(property_number, paste0("(", unit_pattern, ").*$")),

#       TRUE ~ NA_character_

#     )
#   )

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


# set.seed(42)
# df_sample <- df_zoopla |> 
#   slice_sample(n = 100000)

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
  )
}

# Combine them back together
df_zoopla_test_ouput <- bind_rows(results)

# NEXT STEP: LOOK FOR MOST FREQUENT ERRORS AND RESOLVE

# THEN WRITE THE JOIN SCRIPT AND TRY TO RUN IT

df_zoopla_test_ouput |> 
  select(c("postcode", "property_number", "building_id", "unit_id")) |> 
  as.data.frame()




count(df_zoopla_test_ouput, by = is.na(building_id)) # approx 99% success rate





# # CASE 1: number(letter) only OR name only
# str_view(head(df_zoopla$property_number, 1000), "^([0-9]+[A-Z]*|([A-Z]+[ ]*)+)$")


# # CASE 2: number(letter) name
# str_view(head(df_zoopla$property_number, 100), "^[0-9]+[A-Z]*( [A-Z]+)+$")
# str_view(head(df_zoopla$property_number, 100), "(?<=[0-9A-Z] )[A-Z ]+$") # building
# str_view(head(df_zoopla$property_number, 100), "^[0-9]+[A-Z]*") # unit

# # CASE 3: unit id, number|letter|number(letter)
# str_view(head(df_zoopla$property_number, 1000), paste0("^(", unit_pattern, ") [0-9]*[A-Z]*$"))

# # CASE 4: unit id, number, name (redundant? number)
# str_view(head(df_zoopla$property_number, 1000), paste0("^(", unit_pattern, ") ([0-9]*[A-Z]*|[A-Z])( [A-Z]+)+( [0-9]*)?$"))

# str_view(c("FLAT 1 BOWGATE MEWS", "APT 2 TEST HOUSE 1", "UNIT B TEST HOUSE 3"), "^[A-Z]+ [0-9]+[A-Z]?[, ]*")
# str_view(head(df_zoopla$property_number, 1000), "^[A-Z]+ [0-9]+[A-Z]?")

# # CASE 5: name, unit id, number|letter|number(letter)
# str_view(c("MANSION HOUSE 31 FLAT 32A", "TEST BUILDING UNIT B"), paste0("^([A-Z0-9 ]+)\\s+(", unit_pattern, ")\\s+[0-9]*[A-Z]*$"))

# str_view(c("MANSION HOUSE 31 FLAT 32A", "TEST BUILDING UNIT B"), paste0("^.*?(?=\\s+", unit_pattern, ")"))
# str_view(c("MANSION HOUSE FLAT 32A", "TEST BUILDING UNIT B"), paste0("(", unit_pattern, ").*$"))

# # CASE 6: name number(letter)
# str_view(head(df_zoopla$property_number, 100), "^([A-Z]+\\s*)+[0-9]+[A-Z]*$") # ALSO NEED TO EXCLUDE UNIT_PATTERN FROM THE ENTIRE STRING








saveRDS(df, file = "clean_data/2b_zoopla.rds", compress = T)

write_parquet(
  x = df,
  sink = "clean_data/2b_zoopla.parquet",
  compression = "snappy"
)






  























