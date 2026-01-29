rm(list=ls())
library(tidyverse)
library(fixest)



# Set parameters for the analysis ----------------------------------------

start_date <- as.Date("2021-09-01")
treat_date <- as.Date("2022-09-01")
end_date <- as.Date("2023-12-01")



df <- readRDS("clean_data/2a_ppd_volume.rds")

# Parallel Trend Plot ----------------------------------------------------
df_twfe <- df |> 
  group_by(month, treated) |> 
  summarise(volume = sum(volume), .groups = "drop") |> 
  mutate(lvolume = log(volume))

df_twfe |> 
  ggplot(aes(x = month, y = volume, color = factor(treated))) +
  geom_line() +
  scale_color_manual(
    values = c("0" = "blue", "1" = "red"), 
    labels = c("Price < £125,000", "Price > £125,000"),
    name = ""
  ) +
    geom_vline(
    xintercept = treat_date, 
    linetype = "dashed", 
    color = "black", 
    linewidth = 0.8
  ) +
  labs(x = NULL, y = "Monthly Transactions") +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank(),
    panel.grid.minor.y = element_blank(),
    axis.line.x = element_line(color = "black"),
    axis.line.y = element_line(color = "black")
  )

df_twfe |> 
  ggplot(aes(x = month, y = lvolume, color = factor(treated))) +
  geom_line() +
  scale_color_manual(
    values = c("0" = "blue", "1" = "red"), 
    labels = c("Price < £125,000", "Price > £125,000"),
    name = ""
  ) +
  geom_vline(
    xintercept = treat_date, 
    linetype = "dashed", 
    color = "black", 
    linewidth = 0.8
  ) +
  labs(x = NULL, y = "Log Monthly Transactions") +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank(),
    panel.grid.minor.y = element_blank(),
    axis.line.x = element_line(color = "black"),
    axis.line.y = element_line(color = "black")
  ) # comment on how pre-trends validity depends on when you start the time window, and justify choice


# TWFE Model -------------------------------------------------------------

model_twfe <- df_twfe |> 
  mutate(post = if_else(month >= treat_date, 1, 0)) %>%
  feols(lvolume ~ treated:post | month + treated, data = .)

summary(model_twfe)

model_twfe_2 <- df_twfe |> 
  mutate(post = if_else(month >= treat_date, 1, 0)) |> 
  filter(month >= start_date & month <= end_date) %>%
  feols(lvolume ~ treated:post | month + treated, data = .)

summary(model_twfe_2)


# Triple Difference Models -----------------------------------------------

df_ddd_house <- df |> 
  group_by(month, treated, is_house) |> 
  summarise(volume = sum(volume), .groups = "drop") |> 
  mutate(lvolume = log(volume),
          post = if_else(month >= treat_date, 1, 0))

model_ddd_house <- feols(lvolume ~ treated:post:is_house | month + treated + is_house, data = df_ddd_house)

summary(model_ddd_house)


df_ddd_new <- df |> 
  group_by(month, treated, newbuild) |> 
  summarise(volume = sum(volume), .groups = "drop") |> 
  mutate(lvolume = log(volume),
         post = if_else(month >= treat_date, 1, 0))

model_ddd_new <- feols(lvolume ~ treated:post:newbuild | month + treated + newbuild, data = df_ddd_new)

summary(model_ddd_new)

# could add an urban / rural DDD, but will need to use ONS classifiers (probably by postcode), and join in the import/cleaning files


# Dynamic DiD Model ------------------------------------------------------
library(did) # need to decide whether to use this, or do manually. Look at EC338 problem sets for guidance


df_event <- df |> 
  group_by(month, treated) |> 
  summarise(volume = sum(volume), .groups = "drop") |> 
  mutate(lvolume = log(volume))


