rm(list=ls())
library(tidyverse)
library(fs)
library(arrow)


ad_files <- dir_ls("raw_data/scraping_results_address/", regexp = "scraped_results_chunk_\\d+\\.csv")

# 2. Read them into a list and bind them
df <- ad_files |> 
  map(read_csv) |> 
  list_rbind(names_to = "source_file")



df_success_out <- df |> 
  filter(error_flag == 0)


saveRDS(df_success_out, file = "raw_data/scraped_address_ctb.rds", compress = T)

names(df_success_out)

?write_rds

df_failed <- df |> 
  filter(error_flag != 0)

df_failed$error_flag |> table() # fairly even split


df_failed_pc <- df_failed |> distinct(postcode)

# write_parquet(x = df_failed_pc, 
#               sink = "raw_data/postcodes_try_again.parquet",
#               compression = "snappy"

# )


pattern <- "(pc_results|failed_results)_chunk_\\d+\\.csv"
pc_files <- dir_ls("raw_data/scraping_results_pc/", regexp = pattern)

# To import and merge them all:
df_pc <- pc_files |> 
  map(read_csv) |> 
  list_rbind(names_to = "source_file")


write_rds(x = df_pc,
          path = "raw_data/scraped_pc_level.rds", 
          compress = "gz"
)

# write_parquet(x = df_pc, 
#               sink = "raw_data/postcode_ctb_full.parquet",
#               compression = "snappy"

# )


#no_ctb <- read_rds("clean_data/3aii_ppd_zoopla.rds")
# filter to the failed cases

# export failed cases to csv to run pc_scraper on



# import all postcode data
# save as an RDS file


