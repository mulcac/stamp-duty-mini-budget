rm(list=ls())
library(tidyverse)
library(fuzzyjoin)

df_ppd <- read_rds("clean_data/2a_ppd_prices.rds")

df_zoopla <- read_rds("clean_data/2b_zoopla.rds")


# 1: Exact Matches -------------------------------------------------------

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
  filter(dist < 0.25)


# Append all matched rows ------------------------------------------------

df_combined <- matches_1 |> 
  bind_rows(matches_2) |> 
  bind_rows(matches_3) |> 
  bind_rows(matches_4)



df_out <- df_combined |> 
  launder_data()


saveRDS(df_out, file = "clean_data/3a_ppd_zoopla.rds", compress = T)

write_parquet(
  x = df_out,
  sink = "clean_data/3a_ppd_zoopla.parquet",
  compression = "snappy"
)