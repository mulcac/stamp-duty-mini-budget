rm(list=ls())

library(tidyverse)
library(fixest)

df_all_controls <- read_rds("clean_data/4_price_master.rds") |> filter(price < 10000000)

df_ppd_only <- read_rds("int_data/1a_ppd.rds") |> filter(price < 10000000)


df_all_controls$price |> summary()

df_ppd_only |> 
  filter(price < 1500000) |> 
  ggplot(aes(x=price)) +
  geom_histogram(binwidth = 50000)


df_all_controls |> 
  filter(price < 1500000) |> 
  ggplot(aes(x=price)) +
  geom_histogram(binwidth = 50000)


df_combined <- bind_rows(
  df_ppd_only |> mutate(source = "PPD Only"),
  df_all_controls |> mutate(source = "All Controls")
)


df_combined |> 
  filter(price < 1500000 & datetime < as.Date("2022-09-01")) |> 
  ggplot(aes(x = price, fill = source)) +
  geom_histogram(binwidth = 10000, position = "identity", alpha = 0.5) +
  scale_fill_manual(values = c("PPD Only" = "#69b3a2", "All Controls" = "#404080")) +
  theme_minimal() +
  labs(
    title = "Price Distribution Comparison (pre-treatment)",
    x = "Price",
    y = "Count",
    fill = "Dataset"
  ) +
  geom_vline(xintercept = 125000, linetype = "dashed", color = "black", size = 0.5) +
  geom_vline(xintercept = 250000, linetype = "dashed", color = "blue", size = 0.5)


names(df_ppd_only)
names(df_all_controls)
