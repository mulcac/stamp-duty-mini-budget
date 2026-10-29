##############################################################################
##############################################################################

# VOLUME ROBUSTNESS CHECKS

##############################################################################
##############################################################################

rm(list=ls())
library(tidyverse)
library(fixest)
library(modelsummary)

data_path <- "clean_data/4_volume_master.rds" # CHANGE WITH PROVIDED FILES

df_long <- read_rds(data_path)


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
      post = if_else(month >= treated_date, 1, 0)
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
md_treat_90k <- twfe_alt_params(
  upper_price = 125000,
  treat_threshold = 90000
)
summary(md_treat_90k)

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


# Generate tables --------------------------------------------------------

gm_fixed <- list(
  list("raw" = "nobs", "clean" = "Observations", "fmt" = 0),
  list("raw" = "r.squared", "clean" = "R$^2$", "fmt" = 3)
)

modelsummary(
  list(
    "None" = md_default,
    "£2,000" = md_buffer_2000,
    "£5,000" = md_buffer_5000,
    "£10,000" = md_buffer_10000
  ),
  output = "latex",
  tabularray = TRUE,
  escape = FALSE, 
  stars = c('+' = .1, '*' = .05, '**' = .01, '***' = .001),
  coef_map = c("treated:post" = "Treated $\\times$ Post"),
  gof_map = gm_fixed,         # Only the bottom two rows
  fmt = 4,
  align = "lcccc",
  title = "Volume Results with varying buffer width"
)


modelsummary(
  list(
    "£90,000" = md_treat_90k,
    "£100,000" = md_treat_100k,
    "£110,000" = md_treat_110k
  ),
  output = "latex",
  tabularray = TRUE,
  escape = FALSE, 
  stars = c('+' = .1, '*' = .05, '**' = .01, '***' = .001),
  coef_map = c("treated:post" = "Treated $\\times$ Post"),
  gof_map = gm_fixed,         # Only the bottom two rows
  fmt = 4,
  align = "lccc",
  title = "Volume Results with Placebo Treatment (Control Only)"
)

