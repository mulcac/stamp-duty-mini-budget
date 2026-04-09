library(tidyverse)
library(modelsummary)


df_long <- read_rds("clean_data/4_volume_master.rds")


twfe_alt_params <- function(
  treated_date = as.Date("2022-10-01"),
  treat_threshold = 125000,

  start_date = as.Date("2022-01-01"),
  end_date = as.Date("2023-06-30"),

  lower_price = 75000,
  upper_price = 175000,

  buffer = 0

) {
  df_twfe <- df_long |> 
    filter(
      price <= upper_price & price >= lower_price &
      !(price >= treat_threshold - buffer & price <= treat_threshold + buffer) &
      month >= start_date & month <= end_date
    ) |> 
    mutate(treated = if_else(price >= treat_threshold, 1, 0)) |> 
    filter(!is.na(region)) |> 
    group_by(month, treated, region) |> 
    summarise(volume = n(), .groups = "drop") |> 
    mutate(
      lvolume = log(volume),
      post = if_else(month >= treat_date, 1, 0)
    )
  
  current_twfe <- df_twfe |> 
    feols(lvolume ~ treated:post | region + month + treated, cluster = ~region, data = _)
  

  return(current_twfe)

}


# varying buffer width
md_default <- twfe_alt_params()
summary(md_default)

md_buffer_2000 <- twfe_alt_params(buffer = 2000)
summary(md_buffer_2000)

md_buffer_5000 <- twfe_alt_params(buffer = 5000)
summary(md_buffer_5000)

md_buffer_10000 <- twfe_alt_params(buffer = 10000)
summary(md_buffer_10000)


# control group only: placebo treatment
md_treat_100k <- twfe_alt_params(
  upper_price = 125000,
  treat_threshold = 100000
)
summary(md_treat_100k)

md_treat_110k <- twfe_alt_params(
  upper_price = 125000,
  treat_threshold = 110000
)
summary(md_treat_110k)


# early treatment / pre-treatment only
md_june_treat <- twfe_alt_params(treated_date = as.Date("2022-06-01"))
summary(md_june_treat)

md_july_treat <- twfe_alt_params(treated_date = as.Date("2022-07-01"))
summary(md_july_treat)




# Generate tables --------------------------------------------------------

# decide what is necessary when write-up reaches this stage

