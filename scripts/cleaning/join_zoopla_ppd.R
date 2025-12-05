rm(list=ls())
library(tidyverse)
library(fuzzyjoin)


ppd_df <- read_rds("clean_data/ppd_21-23.rds")

zoopla_df <- read_rds("clean_data/zoopla_compressed.rds")



ppd_counties <- ppd_df |> 
  distinct(county)

zoopla_counties <- zoopla_df |> 
  distinct(county) |> 
  mutate(county = toupper(county))


 only_zoopla_counties <- anti_join(zoopla_counties, ppd_counties, by = "county")

shared_counties <- inner_join(zoopla_counties, ppd_counties, by = "county")


combined_1 <- ppd_df |> 
  left_join(
    zoopla_df,
    by = c("")
  )




