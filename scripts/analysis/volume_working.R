rm(list=ls())
library(tidyverse)
library(fixest)
library(scales)


# Set parameters and import ----------------------------------------------

# FIXED - do not edit
treat_date <- as.Date("2022-10-01")
treat_threshold <- 125000

# 9 months either side of treatment
start_date <- as.Date("2022-01-01")
end_date <- as.Date("2023-06-30")

lower_price <- 75000  # to avoid non-sale transfers
upper_price <- 175000

df_long <- read_rds("clean_data/4_volume_master.rds")

df_intro_plot <- df_long |> 
  mutate(month = floor_date(datetime, "month")) |> 
  filter(month >= start_date) |> 
  group_by(month) |> 
  summarise(volume = n(), .groups = "drop") |> 
  mutate(lvolume = log(volume))



df_intro_plot |> 
  ggplot(aes(x = month, y = volume)) +
  geom_line(color = "black", linewidth = 1) +
  labs(x = NULL, y = NULL) +
  geom_vline(
    xintercept = treat_date, 
    linetype = "dashed", 
    color = "black", 
    linewidth = 0.8
  ) +
  theme_minimal() +
  scale_x_date(date_labels = "%b %Y")


