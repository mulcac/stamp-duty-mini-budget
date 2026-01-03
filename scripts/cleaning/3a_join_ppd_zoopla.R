rm(list=ls())
source("scripts/cleaning/2_cleaning_functions.R")

library(tidyverse)
library(fuzzyjoin)
library(arrow)

df_ppd <- read_rds("clean_data/2a_ppd_prices.rds")

df_zoopla <- read_rds("clean_data/2b_zoopla.rds")


# 1: Exact Matches -------------------------------------------------------

# NOTE: I want to add logic for which Zoopla entry gets kept in the case of observable duplicates (on these keys)
  # so keep this as it is for the non duplicates, and then apply the jw distance to street name to select the best match from dupes?
  # check if this is actually necessary ....

keys_1 <- c("postcode", "building_text", "building_num", "unit_text", "unit_num")

matches_1 <- df_zoopla |> 
  group_by(postcode, building_text, building_num, unit_text, unit_num) |>
  filter(n()==1) |> 
  ungroup() |> 
  inner_join( 
  df_ppd, 
  by = keys_1,
  relationship = "one-to-many",
  suffix = c("_z", "_p")
) # 858k exact matches


rem_zoopla_1 <- anti_join(df_zoopla, matches_1, by = keys_1) # 900k left - some of which won't have sold

rem_ppd_1 <- anti_join(df_ppd, matches_1, by = keys_1) # 1.7mn left - many of which won't have been listed on zoopla


# 2: Allowing unit_text to vary (e.g. flat vs apartment) -----------------

keys_2 <- c("postcode", "building_text", "building_num", "unit_num")

matches_2 <- rem_zoopla_1 |> 
  group_by(postcode, building_text, building_num, unit_num) |>  # remove small number of duplicates by these ids (difficult to separate even manually)
  filter(n()==1) |> 
  ungroup() |> 
  inner_join(
  rem_ppd_1, 
  by = keys_2,
  relationship = "one-to-many",
  suffix = c("_z", "_p")
) # 11k matches

rem_zoopla_2 <- anti_join(rem_zoopla_1, matches_2, by = keys_2)
rem_ppd_2 <- anti_join(rem_ppd_1, matches_2, by = keys_2)


# 3: Allowing only one match of building text or number --------------------

matches_3a <- rem_zoopla_2 |> 
  filter(!is.na(building_text)) |> 
  group_by(postcode, building_text, unit_num) |>
  filter(n()==1) |> 
  ungroup() |> 
  inner_join(
    rem_ppd_2,
    by = c("postcode", "building_text", "unit_num"),
    relationship = "one-to-many",
    suffix = c("_z", "_p")  
  )

rem_zoopla_3a <- anti_join(rem_zoopla_2, matches_3a, by = c("postcode", "building_text", "unit_num"))
rem_ppd_3a <- anti_join(rem_ppd_2, matches_3a, by = c("postcode", "building_text", "unit_num"))
  
matches_3b <- rem_zoopla_3a |> 
  filter(!is.na(building_num)) |> 
  group_by(postcode, building_num, unit_num) |>
  filter(n()==1) |> 
  ungroup() |> 
  inner_join(
    rem_ppd_3a,
    by = c("postcode", "building_num", "unit_num"),
    relationship = "one-to-many",
    suffix = c("_z", "_p")  
  )

rem_zoopla_3b <- anti_join(rem_zoopla_3a, matches_3b, by = c("postcode", "building_num", "unit_num"))
rem_ppd_3b <- anti_join(rem_ppd_3a, matches_3b, by = c("postcode", "building_num", "unit_num"))

matches_3 <- bind_rows(matches_3a, matches_3b) 
  

# 4: Allowing for fuzzy matches in building name ---------------------------------

noise_words <- c(
  "THE",
  "HOUSE", "HOUSES", 
  "COTTAGE", "COTTAGES", 
  "VILLA", "VILLAS", 
  "GARDEN", "GARDENS",
  "MEW", "MEWS", 
  "ORCHARD", "ORCHARDS",
  "FARM", "FARMS",
  "PLOT", "PLOTS",
  "COURT", "COURTS",
  "BUNGALOW", "BUNGALOWS"

) # we don't want these to count towards text-matching, as they are very common

noise_pattern <- paste(noise_words, collapse = "|")

rem_zoopla_3b <- mutate(rem_zoopla_3b,
  join_building_text = stringi::stri_replace_all_regex(building_text, noise_pattern, "") |> 
    stringi::stri_replace_all_regex("S\\b", "") |>
    stringi::stri_trim_both()
)

rem_ppd_3b <- mutate(rem_ppd_3b,
  join_building_text = stringi::stri_replace_all_regex(building_text, noise_pattern, "") |> 
    stringi::stri_replace_all_regex("S\\b", "") |>
    stringi::stri_trim_both()
)

matches_4 <- rem_zoopla_3b |> 
  filter(!is.na(join_building_text)) |> 
  group_by(postcode, join_building_text, unit_num) |> 
  filter(n()==1) |> 
  ungroup() |> 
  inner_join(
    rem_ppd_3b,
    by = c("postcode", "unit_num"),
    suffix = c("_z", "_p"),
    relationship = "many-to-many"
  ) |> 
  mutate(dist = stringdist::stringdist(join_building_text_z, join_building_text_p, method = "jw")) |> 
  filter(dist < 0.25) |> 
  select(-c("dist", "join_building_text_z", "join_building_text_p"))


# Append all matched rows ------------------------------------------------

df_combined <- matches_1 |> 
  bind_rows(matches_2) |> 
  bind_rows(matches_3) |> 
  bind_rows(matches_4) |> 
  launder_data() |> # clean up to only the stuff we need 
  mutate(unique_id = row_number()) # assign a unique address id for each address in the ppd-ctb dataset

df_out_scraper <- df_combined |> 
  select(
    c(unique_id, postcode, paon, saon, street,
      unit_id_p, building_id_p,
      unit_text_p, unit_num, building_text_p, building_num_p,
      address)
  ) |> 
  rename_with(~ str_remove(., "_p$"))



df_out_main <- df_combined |> 
  select(unique_id, postcode, pcu_sector, pcu_outcode, pcu_district, pcu_incode, county_p, city,
    
           epc_list, property_type, furnished_state,
           num_bed_first, num_bed_last, bed_flag, 
           num_floors_min, num_floors_max,
           num_bathrooms_min, num_bathrooms_max,
           num_receptions_min, num_receptions_max,
           category
        )




write_parquet(
  x = df_out_scraper,
  sink = "clean_data/3ai_ppd_zoopla.parquet",
  compression = "snappy"
)

saveRDS(df_out_main, file = "clean_data/3aii_ppd_zoopla.rds", compress = T)


