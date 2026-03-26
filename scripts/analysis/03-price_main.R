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


df_in <- read_rds("clean_data/4_price_master.rds") |> filter(
  !(ctb %in% c("F", "G", "H"))
 )

df_master <- df_in |> 
  mutate(
    treated = if_else(price >= 125000, 1, 0),
    post = if_else(month >= treat_date, 1, 0),

    is_house = if_else(type %in% c("D", "S", "T"), 1, 0),
    newbuild = if_else(newbuild == "Y", 1, 0)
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
    group_by(treated, month,) |> 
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
      #title = paste0("Parallel Trends: £", format(pmin, big.mark=","), " to £", format(pmax, big.mark=",")),
      #subtitle = "Residuals controlled for beds, baths, receptions, type, and CTB",
      y = "Mean Price Residual", x = NULL
    ) +
    scale_color_manual(values = c("0" = "blue", "1" = "red"), 
                       labels = c("Control", "Treated"),
                      name = NULL) +
    scale_fill_manual(values = c("0" = "blue", "1" = "red"), 
                      labels = c("Control", "Treated"),
                    name = NULL) +
    scale_x_date(date_labels = "%b %y", date_breaks = "2 months") +
    geom_vline(xintercept = as.Date("2022-09-22"), linetype = "dashed") +
    theme_minimal() +
    theme(
          legend.position = "right",
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank(),
    panel.grid.minor.y = element_blank(),
    axis.line.x = element_line(color = "black"),
    axis.line.y = element_line(color = "black")
    )
}

plot_parallel_trends(df_master, pmin = lower_price, pmax = upper_price, buffer_width = 0, post = -1) # pre-treatment only


price_did_trends_plot <- plot_parallel_trends(df_master, pmin = lower_price, pmax = upper_price, buffer_width = 2000, post = 9) # whole sample

ggsave(
  "output/graphs/price_did_trends_plot.png", 
  plot = price_did_trends_plot,
  width = 7,      # Smaller width = larger text relative to plot
  height = 3.5,
  dpi = 300,       # High resolution for projection
  bg = "white"     # Ensures no transparency issues on slides
)


# TWFE Models ------------------------------------------------------------

df_sample <- df_master |> 
  filter(
    (month >= start_date & month <= end_date),
    (price >= 75000 & price <= 175000),
    !(price >= 127000 & price <= 123000)
  ) |> 
  mutate(
    impulse_dummy = if_else((month == as.Date("2022-07-01") & treated==1), 1, 0)
  )

model_did_impulse <- df_sample |> 
  feols(lprice ~ treated:post + num_bed + num_bath + num_receptions + impulse_dummy + variable_share | treated + month + ctb + pcu_outcode + type,
  cluster = ~county_p)
summary(model_did_impulse)
# only significant at 5% because of SE clustering

model_did <- df_sample |> 
  feols(lprice ~ treated:post + num_bed + num_bath + num_receptions + variable_share | treated + month + ctb + pcu_outcode + type,
  cluster = ~county_p)
summary(model_did)


# Triple Diff Models -----------------------------------------------------

model_triple_house <- df_sample |> 
  feols(lprice ~ treated:post:is_house + treated:post + treated:is_house + post:is_house + num_bed + num_bath + num_receptions + variable_share | treated + month + ctb + pcu_outcode + type,
  cluster = ~county_p)
summary(model_triple_house)
wald(model_triple_house, keep = "treated:post")

model_triple_newbuild <- df_sample |> 
  feols(lprice ~ treated:post:newbuild + treated:post + treated:newbuild + post:newbuild + num_bed + num_bath + num_receptions + variable_share | treated + month + ctb + pcu_outcode + type + newbuild,
  cluster = ~county_p)
summary(model_triple_newbuild)


library(modelsummary)
cm <- c(
  "treated:post:is_house" = "Treated × Post × House",
  "treated:post:newbuild" = "Treated × Post × New-build",
  "treated:post"          = "Treated × Post (Baseline)"
)

# 2. Put models in a list
triple_models <- list(
  "House dummy" = model_triple_house,
  "New-build dummy"  = model_triple_newbuild
)

gm <- list(
  list("raw" = "nobs", "clean" = "Observations", "fmt" = 0),
  list("raw" = "r.squared", "clean" = "R$^2$", "fmt" = 3)
)

modelsummary(
  triple_models,
  coef_map = cm,
  stars = TRUE,
  gof_map = gm,  # This replaces gof_omit and kills the FE rows
  output = "output/tables/triple_diff_price_results.tex",
  tabularonly = TRUE,
  escape = FALSE # Set to FALSE so the R^2 LaTeX renders correctly
)


# Event Study ------------------------------------------------------------

df_es <- df_sample |> 
  mutate(
    rel_period = (interval(as.Date("2022-10-01"), month) %/% months(1)),
    event_bin = case_when(
      rel_period <= -6 ~ "pre6plus",
      rel_period == -5 ~ "pre5",
      rel_period == -4 ~ "pre4",
      rel_period == -3 ~ "pre3",
      rel_period == -2 ~ "pre2",
      rel_period == -1 ~ "pre1",   
      rel_period == 0  ~ "post0",  
      rel_period == 1  ~ "post1",
      rel_period == 2  ~ "post2",
      rel_period == 3  ~ "post3",
      rel_period == 4  ~ "post4",
      rel_period == 5  ~ "post5",
      rel_period >= 6  ~ "post6plus"
    )
  )

bin_names <- unique(df_es$event_bin)

for(b in bin_names) {
  if(b != "pre1") {
    new_col_name <- paste0("treat_", b)
    df_es[[new_col_name]] <- as.numeric(df_es$event_bin == b & df_es$treated == 1)
  }
}


ordered_levels <- c("pre6plus", "pre5", "pre4", "pre3", "pre2", 
                    "post0", "post1", "post2", "post3", "post4", "post5", "post6plus")


treat_vars <- paste0("treat_", ordered_levels)

treat_vars <- treat_vars[treat_vars %in% names(df_es)]



form <- as.formula(paste("lprice ~", paste(treat_vars, collapse = " + "), 
                         "+ num_bed + num_bath + num_receptions | 
                         month + treated + pcu_outcode + type + ctb"))

model_manual <- feols(form, data = df_es)
model_manual <- feols(form, data = df_es, cluster = ~county_p)



coefplot(model_manual, keep = treat_vars)


actual_coefs <- names(coef(model_manual))
target_vars <- actual_coefs[actual_coefs %in% treat_vars]

clean_labels <- target_vars %>%
  gsub("treat_pre", "-", .) %>% 
  gsub("treat_post", "", .) %>%
  gsub("plus", "+", .)


my_dict <- setNames(clean_labels, target_vars)


# Plot Event Study Coefficients ------------------------------------------
png("output/graphs/price_eventstudy.png", 
    width = 6, height = 4, units = "in", res = 300)

coefplot(model_manual, 
         dict = my_dict, 
         drop = setdiff(actual_coefs, target_vars),
         pt.join = FALSE,
         main = "")
dev.off()


# Sample summary statistics ----------------------------------------------


library(modelsummary)

df_balance <- df_sample |> 
  mutate(
    treated = factor(treated, labels = c("Control", "Treated")),
    type = factor(type, labels = c("Detached", "Flat", "Other", "Semi", "Terraced")),
    ctb = factor(ctb)
  ) |> 
  select(
    `Sale Price (£)` = price, 
    `Bedrooms` = num_bed, 
    `Urban (%)` = is_urban, 
    `Type` = type, 
    `CTB` = ctb, 
    treated
  )

datasummary_balance(
  ~treated,
  data = df_balance,
  dinm = FALSE,
  fmt = 2,
  output = "output/tables/price_balance_table.tex",
  # THESE PREVENT THE CRASH:
  tabularonly = TRUE, 
  longtable = FALSE,
  escape = TRUE
)
