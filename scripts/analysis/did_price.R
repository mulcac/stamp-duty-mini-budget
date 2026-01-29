rm(list=ls())

library(tidyverse)
library(fixest)

start_date <- as.Date("2022-01-01")
treat_date <- as.Date("2022-10-01") # actual date was 2022-09-23, but want the treat month to be October
end_date <- as.Date("2023-12-31")

treat_threshold <- 125000 # below this always exempt from SDLT
lower_price <- 10000 # to avoid non-sale transfers
upper_price <- 10000000

df_master <- read_rds("clean_data/4_price_master.rds")

df <- df_master |> 
  mutate(
    treated = if_else(price >= treat_threshold, 1, 0),
    month = floor_date(datetime, "month"),
    post = if_else(month >= treat_date, 1, 0)
  ) |> 
  filter(price >= lower_price & price <= upper_price)

# pre-trends plot w/o controls
df |> 
  group_by(treated, month) |> 
  summarise(avg_lprice = mean(lprice)) |> 
  ggplot(aes(x = month, y = avg_lprice, color = factor(treated))) +
  geom_line() +
  scale_color_manual(
    values = c("0" = "blue", "1" = "red"), 
    labels = c("Price < £125,000", "Price > £125,000"),
    name = ""
  ) +
  labs(x = NULL, y = "Average Log Price") +
  geom_vline(
    xintercept = treat_date, 
    linetype = "dashed", 
    color = "black", 
    linewidth = 0.8
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank(),
    panel.grid.minor.y = element_blank(),
    axis.line.x = element_line(color = "black"),
    axis.line.y = element_line(color = "black")
  )





model_did <- df |> 
  filter(month >= start_date) |> 
  feols(lprice ~ treated:post + num_bed + num_bath + num_receptions | treated + ctb + pcu_outcode + month)

summary(model_did)
coefficients(model_did)



# Parallel-trends with controls -----------------------------------------------

df_resid <- df |> 
  filter(
    month >= start_date 
      #& month < treat_date
    )

model_resid <- feols(lprice ~ treated + num_bed + num_bath + num_receptions | 
                       ctb + pcu_outcode, 
                     data = df_resid)


summary(model_resid)


df_plot <- df_resid |>
  group_by(pcu_outcode) |>
  filter(n() > 1) |>
  ungroup()


#df_plot$adj_lprice <- resid(model_resid)

df_plot <- df_resid[obs(model_resid), ]

# 3. Assign the residuals
df_plot$adj_lprice <- resid(model_resid)



df_plot |> 
  group_by(treated, month) |> 
  summarise(
    mean_res = mean(adj_lprice),
    se_res = sd(adj_lprice) / sqrt(n()),
    .groups = "drop"
  ) |> 
  ggplot(aes(x = month, y = mean_res, color = factor(treated), fill = factor(treated))) +
  geom_ribbon(aes(ymin = mean_res - 1.96 * se_res, 
                  ymax = mean_res + 1.96 * se_res), 
              alpha = 0.2, color = NA) +
  geom_line(size = 1) +
  scale_color_manual(
    values = c("0" = "blue", "1" = "red"), 
    labels = c("Price < £125,000", "Price > £125,000"),
    name = NULL
  ) +
  scale_fill_manual(
    values = c("0" = "blue", "1" = "red"), 
    labels = c("Price < £125,000", "Price > £125,000"),
    name = NULL
  ) +
  geom_vline(xintercept = as.Date("2022-10-01"), linetype = "dashed") +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank(),
    panel.grid.minor.y = element_blank(),
    axis.line.x = element_line(color = "black"),
    axis.line.y = element_line(color = "black")
  )

