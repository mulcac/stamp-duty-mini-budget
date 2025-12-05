rm(list=ls())
library(tidyverse)

col_names <- c("id", "price", "datetime", "postcode", "type", "newbuild", "duration", "paon", 
               "saon", "street", "locality", "city", "district", "county", "ppd_cat", "record_status")


df_2021 <- read_csv("data/raw_data/pp-2021-part2.csv", col_names = col_names)
df_2022 <- read_csv("data/raw_data/pp-2022.csv", col_names = col_names)
df_2023 <- read_csv("data/raw_data/pp-2023.csv", col_names = col_names)


df_long <- df_2021 %>% 
  bind_rows(df_2022) %>% 
  bind_rows(df_2023)

df_volume <- df_long %>% 
  mutate(
    treated = if_else(price >= 125000, 1, 0),
    month = floor_date(datetime, "month")
  ) %>% 
  group_by(month, treated) %>% 
  summarise(volume = n(), .groups = "drop") %>% 
  mutate(
    lvolume = log(volume)
  )

# parallel trends holds in logs, not in levels
df_volume %>% 
  ggplot(aes(x = month, y = lvolume, color = factor(treated))) +
  geom_smooth()

df_volume %>% 
  ggplot(aes(x = month, y = volume, color = factor(treated))) +
  geom_smooth()



