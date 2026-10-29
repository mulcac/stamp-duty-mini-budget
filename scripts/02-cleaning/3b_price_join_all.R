rm(list=ls())
source("scripts/cleaning/2_cleaning_functions.R")

library(tidyverse)
library(fuzzyjoin)
library(arrow)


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
  filter(dist < 0.25) |> 
  select(-c("dist", "join_building_text_z", "join_building_text_p"))


# Append all matched rows ------------------------------------------------

df_combined <- matches_1 |> 
  bind_rows(matches_2) |> 
  bind_rows(matches_3) |> 
  bind_rows(matches_4) |> 
  launder_data() |> # clean up to only the stuff we need 
  mutate(unique_id = row_number()
) |>
  mutate(transaction_id = create_transaction_id(datetime, postcode, paon, saon)) # assign a unique address id for each address in the ppd-ctb dataset

df_out_scraper <- df_combined |> 
  select(
    c(unique_id, transaction_id, datetime, postcode, paon, saon, street,
      unit_id_p, building_id_p,
      unit_text_p, unit_num, building_text_p, building_num_p,
      address)
  ) |> 
  rename_with(~ str_remove(., "_p$"))


df_out_main <- df_combined |> 
  select(unique_id, transaction_id, price, datetime, postcode, pcu_sector, pcu_outcode, pcu_district, pcu_incode, county_p, city,
          paon, saon, street,

    
           epc_list, type, newbuild, furnished_state,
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


# SECTION 2: JOINING WITH CTB --------------------------------------------

rm(list=ls())
source("scripts/cleaning/2_cleaning_functions.R")

library(tidyverse)
# import 3ai, address ctbs and postcode ctbs
df_main <- read_rds("clean_data/3aii_ppd_zoopla.rds")

df_ctb_addresses <- read_rds("raw_data/scraped_address_level.rds")


df_with_safe_ctb <- df_main |> 
  left_join(df_ctb_addresses,
            by = c("transaction_id", "paon", "saon", "datetime", "postcode") # only transaction_id needed, but this is a check
  ) # this is now the full DF, EXCEPT the addresses that we need to match with their CTB from the postcode-grouped data


df_ctb_postcodes <- read_rds("raw_data/scraped_pc_level.rds") |> 
  select(c("search_postcode", "scraped_address", "scraped_band")) |> 
    mutate(
  across(
    where(is.character),
    ~ str_replace_all(.x, "[^A-Za-z0-9 ,-]", "") |> 
      toupper() # capitalize all letters
  )) |> 
  mutate(
    property_number = stringi::stri_extract_first_regex(scraped_address, "^[^,]+") |> 
                     stringi::stri_trim_both()
  ) |> 
  rename(postcode = search_postcode)



# we are aiming to fill as many addresses in this with matched ctb from df_ctb_postcodes
df_ppd_unmatched <- df_with_safe_ctb |> 
  filter(is.na(scraped_band)) |> 
  select(-c("scraped_band", "scraped_address")) |> 
    mutate(
    postcode = postcode,
    building_id = paon,
    unit_id = saon
  ) |>
  split_text_num() |> 
  launder_data()



# Re-purposed (and adapted) zoopla address matching code ------------------------------------------------

n_chunks <- 100
df_list <- df_ctb_postcodes |> 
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
# re-combine the chunks
df_ctb_processed <- bind_rows(results) |> 
  split_text_num() |> 
  distinct(postcode, building_id, unit_id, .keep_all = TRUE) |> 
  launder_data()

# 1: Exact Matches -------------------------------------------------------

keys_1 <- c("postcode", "building_text", "building_num", "unit_text", "unit_num")

matches_1 <- df_ctb_processed |> 
  group_by(postcode, building_text, building_num, unit_text, unit_num) |>
  filter(n()==1) |> 
  ungroup() |> 
  inner_join( 
  df_ppd_unmatched, 
  by = keys_1,
  relationship = "one-to-many",
  suffix = c("_ctb", "_ppd")
) # 24k exact matches

rem_ppd_1 <- anti_join(df_ppd_unmatched, matches_1, by = keys_1)

# 2: Allowing unit_text to vary (e.g. flat vs apartment) -----------------

keys_2 <- c("postcode", "building_text", "building_num", "unit_num")

matches_2 <- df_ctb_processed |> 
  group_by(postcode, building_text, building_num, unit_num) |>  # remove small number of duplicates by these ids (difficult to separate even manually)
  filter(n()==1) |> 
  ungroup() |> 
  inner_join(
  rem_ppd_1, 
  by = keys_2,
  relationship = "one-to-many",
  suffix = c("_ctb", "_ppd")
) # 1780 matches

rem_ppd_2 <- anti_join(df_ppd_unmatched, matches_2, by = keys_2)

# 3: Allowing only one match of building text or number --------------------

matches_3a <- df_ctb_processed |> 
  filter(!is.na(building_text)) |> 
  group_by(postcode, building_text, unit_num) |>
  filter(n()==1) |> 
  ungroup() |> 
  inner_join(
    rem_ppd_2,
    by = c("postcode", "building_text", "unit_num"),
    relationship = "one-to-many",
    suffix = c("_ctb", "_ppd")  
  ) # 4773 matches

rem_ppd_3a <- anti_join(rem_ppd_2, matches_3a, by = c("postcode", "building_text", "unit_num"))

matches_3b <- df_ctb_processed |> 
  filter(!is.na(building_num)) |> 
  group_by(postcode, building_num, unit_num) |>
  filter(n()==1) |> 
  ungroup() |> 
  inner_join(
    rem_ppd_3a,
    by = c("postcode", "building_num", "unit_num"),
    relationship = "one-to-many",
    suffix = c("_ctb", "_ppd")  
  ) # 29k matches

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

 df_ctb_processed <- mutate(df_ctb_processed,
  join_building_text = stringi::stri_replace_all_regex(building_text, noise_pattern, "") |> 
    stringi::stri_replace_all_regex("S\\b", "") |>
    stringi::stri_trim_both()
)

rem_ppd_3b <- mutate(rem_ppd_3b,
  join_building_text = stringi::stri_replace_all_regex(building_text, noise_pattern, "") |> 
    stringi::stri_replace_all_regex("S\\b", "") |>
    stringi::stri_trim_both()
)

matches_4 <- df_ctb_processed |> 
  filter(!is.na(join_building_text)) |> 
  group_by(postcode, join_building_text, unit_num) |> 
  filter(n()==1) |> 
  ungroup() |> 
  inner_join(
    rem_ppd_3b,
    by = c("postcode", "unit_num"),
    suffix = c("_ctb", "_ppd"),
    relationship = "many-to-many"
  ) |> 
  mutate(dist = stringdist::stringdist(join_building_text_ctb, join_building_text_ppd, method = "jw")) |> 
  filter(dist < 0.22) |> 
  select(-c("dist", "join_building_text_ctb", "join_building_text_ppd")) |> 
  distinct(transaction_id, .keep_all = T)

ctb_postcode_matches <- matches_1 |> 
  bind_rows(matches_2) |> 
  bind_rows(matches_3) |> 
  bind_rows(matches_4) |> 
  select(-ends_with("_ppd"), -ends_with("_ctb")) # 63k out of 126k found matches

df_ctb_fully_joined <- ctb_postcode_matches |> 
  bind_rows(df_with_safe_ctb) |> 
  filter(!is.na(scraped_band)) |> 
  select(
    -c(scraped_address, property_number, chunk, case_id, building_num, building_text,
    unit_num, unit_text, epc_list, furnished_state)
  ) |> 
  mutate(
    lprice = log(price),

    month = as.Date(floor_date(datetime, "month")),
    quarter = as.Date(floor_date(datetime, "quarter")),

    ctb = if_else(scraped_band == "DELETED", NA_character_, scraped_band), # means we have some NAs for CTB - approx 11k

    num_bed = case_when(
      num_bed_first == num_bed_last ~ num_bed_first,
      (num_bed_first != num_bed_last & num_bed_first == 0) | (is.na(num_bed_first) & !is.na(num_bed_last)) ~ num_bed_last,
      num_bed_first != num_bed_last & num_bed_last == 0 | (is.na(num_bed_last) & !is.na(num_bed_first)) ~ num_bed_first,
      .default = num_bed_last # probably want num_bed <10
    ),

    num_bath = case_when(
      num_bathrooms_min == num_bathrooms_max ~ num_bathrooms_max,
      (num_bathrooms_min != num_bathrooms_max & num_bathrooms_min == 0) | (is.na(num_bathrooms_min) & !is.na(num_bathrooms_max)) ~ num_bathrooms_max,
      (num_bathrooms_min != num_bathrooms_max & num_bathrooms_max == 0) | (is.na(num_bathrooms_max) & !is.na(num_bathrooms_min)) ~ num_bathrooms_min,
      .default = num_bathrooms_max
    ),

    num_receptions = case_when(
      num_receptions_min == num_receptions_max ~ num_receptions_max,
      (num_receptions_min != num_receptions_max & num_receptions_min == 0) | (is.na(num_receptions_min) & !is.na(num_receptions_max)) ~ num_receptions_max,
      (num_receptions_min != num_receptions_max & num_receptions_max == 0) | (is.na(num_receptions_max) & !is.na(num_receptions_min)) ~ num_receptions_min,
      .default = num_receptions_max
    )
  ) |> 
  select(-c(scraped_band, num_bed_first, num_bed_last, num_bathrooms_min, num_bathrooms_max, bed_flag, num_receptions_max, num_receptions_min, num_floors_min, num_floors_max)) |> 
  filter(!is.na(num_bed), !is.na(num_bath), !is.na(num_receptions), !is.na(ctb))

 
# SECTION 3: JOINING WITH THE ONS AND FCA DATA ---------------------------

df_ons_lookup <- read_rds("clean_data/2c_ons_lookup.rds")
df_ons_ruc <- read_rds("clean_data/2c_ons_ruc.rds")


df_ons <- df_ctb_fully_joined |> 
  left_join(
    df_ons_ruc,
    by = "postcode",
    relationship = "many-to-one"
  ) |> 
  left_join(
    df_ons_lookup,
    by = c("postcode", "district"),
    relationship = "many-to-one"
  )

df_fca <- read_rds("clean_data/2c_fca.rds")

df_final <- df_ons |> 
  left_join(
    df_fca,
    by = join_by(region == postcode_region, quarter == quarter_date),
    relationship = "many-to-many"
  ) |> 
  select(-ends_with(c(".x", ".y")))
  

write_rds(x = df_final,
          file = "clean_data/4_price_master.rds", 
          compress = "gz"
)
