rm(list=ls())

library(tidyverse)
library(fixest)

# FIXED - do not edit
treat_date <- as.Date("2022-10-01")
treat_threshold <- 125000

# TO VARY - find optimal combination
start_date <- as.Date("2022-01-01")
end_date <- as.Date("2023-06-30")

lower_price <- 75000
upper_price <- 175000


df_in <- read_rds("clean_data/4_price_master.rds")

df_master <- df_in |> 
  mutate(
    treated = if_else(price >= 125000, 1, 0),
    post = if_else(month >= treat_date, 1, 0)
  )



plot_parallel_trends <- function(df, pmin, pmax, pre = 9, post = 0, buffer_width = 0) {

  sample_start <- treat_date %m-% months(pre)
  sample_end   <- treat_date %m+% months(post)
  
  df_temp <- df |> 
    filter(price >= pmin, price <= pmax,
           month >= sample_start, month <= sample_end,
            (price > treat_threshold + buffer_width | price < treat_threshold - buffer_width)
          )
  
  res_mod <- feols(lprice ~ treated + num_bed + num_bath + num_receptions | 
                     ctb + type, 
                   data = df_temp)
  
  df_temp <- df_temp[obs(res_mod), ]
  df_temp$adj_lprice <- resid(res_mod)
  
  plot_data <- df_temp |> 
    group_by(treated, month) |> 
    summarise(
      mean_res = mean(adj_lprice),
      se_res = sd(adj_lprice) / sqrt(n()),
      .groups = "drop"
    )
  
  ggplot(plot_data, aes(x = month, y = mean_res, color = factor(treated), fill = factor(treated))) +
    geom_ribbon(aes(ymin = mean_res - 1.96 * se_res, 
                    ymax = mean_res + 1.96 * se_res), 
                alpha = 0.2, color = NA) +
    geom_line(linewidth = 1) +

    labs(
      title = paste0("Parallel Trends: £", format(pmin, big.mark=","), " to £", format(pmax, big.mark=",")),
      subtitle = "Residuals controlled for beds, baths, receptions, type, and CTB",
      y = "Adjusted Log Price", x = NULL
    ) +
    scale_color_manual(values = c("0" = "blue", "1" = "red"), 
                       labels = c("Control", "Treated"),
                      name = NULL) +
    scale_fill_manual(values = c("0" = "blue", "1" = "red"), 
                      labels = c("Control", "Treated"),
                    name = NULL) +
    geom_vline(xintercept = as.Date("2022-09-22"), linetype = "dashed") +
    theme_minimal() +
    theme(legend.position = "bottom")
}

plot_parallel_trends(df_master, pmin = lower_price, pmax = upper_price, buffer_width = 0, post = -1) # pre-treatment only


plot_parallel_trends(df_master, pmin = lower_price, pmax = upper_price, buffer_width = 2000, post = 6) # whole sample

df_sample <- df_master |> 
  filter(
    (month >= start_date & month <= end_date),
    (price >= 75000 & price <= 175000),
    !(price >= 127000 & price <= 123000)
  )

model_did <- df_sample |> 
  feols(lprice ~ treated:post + num_bed + num_bath + num_receptions | treated + month +ctb + pcu_outcode + type,
  cluster = ~ctb)

summary(model_did)
coefficients(model_did)



