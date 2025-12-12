rm(list=ls())

df <- readRDS("clean_data/2a_ppd_volume.rds")

# parallel trends holds in logs, not in levels
df |> 
  ggplot(aes(x = month, y = lvolume, color = factor(treated))) +
  geom_smooth()

df |> 
  ggplot(aes(x = month, y = volume, color = factor(treated))) +
  geom_smooth()
