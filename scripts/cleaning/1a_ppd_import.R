# Import PPD files -------------------------------------------------------

rm(list=ls())
library(tidyverse)

# chosen variables - edit as needed
col_names <- c("id", "price", "datetime", "postcode", "type", "newbuild", "duration", "paon", 
               "saon", "street", "locality", "city", "district", "county", "ppd_cat", "record_status")

# read in - should be quick
df_2021 <- read_csv("raw_data/pp-2021-part2.csv", col_names = col_names)
df_2022 <- read_csv("raw_data/pp-2022.csv", col_names = col_names)
df_2023 <- read_csv("raw_data/pp-2023.csv", col_names = col_names)

# combine into one long data frame
df_long <- df_2021 |> 
  bind_rows(df_2022) |> 
  bind_rows(df_2023) |> 
  mutate(
    postcode = str_replace(postcode, " ", ""),
    month = as.Date(floor_date(datetime, "month")),
    quarter =as.Date(floor_date(datetime, "quarter"))
  )

# save compressed version for cleaning script
saveRDS(df_long, "int_data/1a_ppd.rds", compress = T)
#saveRDS(df_long, "clean_data/1a_ppd_volume.rds", compress = T)