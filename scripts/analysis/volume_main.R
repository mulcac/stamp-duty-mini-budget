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



# plot (log) total monthly transactions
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



# Define dataset for analysis --------------------------------------------

df_master <- df_long |> 
  filter(
    price <= upper_price & price >= lower_price &
    month >= start_date & month <= end_date
  ) |> 
  mutate(
    treated = if_else(price >= treat_threshold, 1, 0),
    
    is_house = if_else(type %in% c("D", "S", "T"), 1, 0),
    newbuild = if_else(newbuild == "Y", 1, 0)
  )

df_twfe <- df_master |> 
  filter(!(price <= 127000 & price >= 123000) & !is.na(region)) |> 
  group_by(month, treated, region) |> 
  summarise(
    volume = n(),
    median_ltv =  mean(median_ltv),
    variable_share = mean(variable_share),
    bank_rate = mean(bank_rate),
    .groups = "drop") |> 
  mutate(
    lvolume = log(volume),
    post = if_else(month >= treat_date, 1, 0)
  )



volume_did_trends_plot <- df_twfe |> 
  ggplot(aes(x = month, y = lvolume, color = factor(treated), group = factor(treated))) +
  stat_summary(fun = mean, geom = "line", linewidth = 1) +
  stat_summary(fun.data = mean_se, geom = "ribbon", alpha = 0.1, aes(fill = factor(treated), color = NULL)) +
  scale_color_manual(values = c("0" = "blue", "1" = "red"), 
                     labels = c("Control", "Treated"),
                     name = NULL) +
  scale_fill_manual(values = c("0" = "blue", "1" = "red"), 
                    labels = c("Control", "Treated"),
                    name = NULL) +
  scale_x_date(date_labels = "%b %y", date_breaks = "2 months", limits = c(start_date, end_date)) +
  geom_vline(
    xintercept = as.numeric(treat_date), 
    linetype = "dashed", 
    color = "black", 
    linewidth = 0.8
  ) +
  labs(
    #title = "Average Transaction Volume Trends by Region",
    x = NULL, 
    y = "Mean Log Monthly Transactions"
  ) +
  theme_minimal() +
  theme(
    legend.position = "right",
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank(),
    panel.grid.minor.y = element_blank(),
    axis.line.x = element_line(color = "black"),
    axis.line.y = element_line(color = "black")
  )

ggsave(
  "output/graphs/volume_did_trends_plot.png", 
  plot = volume_did_trends_plot,
  width = 7,      # Smaller width = larger text relative to plot
  height = 3.5,
  dpi = 300,       # High resolution for projection
  bg = "white"     # Ensures no transparency issues on slides
)


# TWFE Models ------------------------------------------------------------

model_twfe_vol_1 <- df_twfe |> 
  feols(lvolume ~ treated:post | region + month + treated, data = _)

summary(model_twfe_vol_1)


model_twfe_vol_2 <- df_twfe |> 
  feols(lvolume ~ treated:post + bank_rate:treated | region + month + treated, data = _)

summary(model_twfe_vol_2)























# Triple Diff Models -----------------------------------------------------


df_triple_house <- df_master |> 
  filter(!(price <= 127000 & price >= 123000) & !is.na(region)) |> 
  group_by(month, treated, is_house, region) |> 
  summarise(
    volume = n(),
    median_ltv =  mean(median_ltv),
    variable_share = mean(variable_share),
    bank_rate = mean(bank_rate),
    .groups = "drop") |> 
  mutate(
    lvolume = log(volume),
    post = if_else(month >= treat_date, 1, 0)
  )

df_triple_newbuild <- df_master |> 
  filter(!(price <= 127000 & price >= 123000) & !is.na(region)) |> 
  group_by(month, treated, newbuild, region) |> 
  summarise(
    volume = n(),
    median_ltv =  mean(median_ltv),
    variable_share = mean(variable_share),
    bank_rate = mean(bank_rate),
    .groups = "drop") |> 
  mutate(
    lvolume = log(volume),
    post = if_else(month >= treat_date, 1, 0)
  )

model_triple_house <- df_triple_house |> 
  feols(lvolume ~ treated:post:is_house + treated:post + treated:is_house + post:is_house | region + month + treated + is_house, data = _)

summary(model_triple_house)


model_triple_newbuild <- df_triple_newbuild |> 
  feols(lvolume ~ treated:post:newbuild + treated:post + treated:newbuild + post:newbuild  | region + month + treated + newbuild, data = _)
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
  output = "output/tables/triple_diff_volume_results.tex",
  tabularonly = TRUE,
  escape = FALSE # Set to FALSE so the R^2 LaTeX renders correctly
)


# Event Study ------------------------------------------------------------

df_es <- df_twfe |> 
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

# 2. Create the Treated Interactions manually
# This creates a column for each bin that is 1 ONLY if it is that month AND treated
bin_names <- unique(df_es$event_bin)

for(b in bin_names) {
  # We skip pre1 as it is the reference category
  if(b != "pre1") {
    new_col_name <- paste0("treat_", b)
    df_es[[new_col_name]] <- as.numeric(df_es$event_bin == b & df_es$treated == 1)
  }
}


ordered_levels <- c("pre6plus", "pre5", "pre4", "pre3", "pre2", 
                    "post0", "post1", "post2", "post3", "post4", "post5", "post6plus")


treat_vars <- paste0("treat_", ordered_levels)

treat_vars <- treat_vars[treat_vars %in% names(df_es)]

form <- as.formula(paste("lvolume ~", paste(treat_vars, collapse = " + "), 
                         "+ variable_share | month + treated + region"))

model_manual <- feols(form,  data = df_es)


coefplot(model_manual, keep = treat_vars)


actual_coefs <- names(coef(model_manual))
target_vars <- actual_coefs[actual_coefs %in% treat_vars]

clean_labels <- target_vars %>%
  gsub("treat_pre", "-", .) %>% 
  gsub("treat_post", "", .) %>%
  gsub("plus", "+", .)


my_dict <- setNames(clean_labels, target_vars)


# Plot Event Study Coefficients ------------------------------------------
png("output/graphs/volume_eventstudy.png", 
    width = 6, height = 4, units = "in", res = 300)

coefplot(model_manual, 
         dict = my_dict, 
         drop = setdiff(actual_coefs, target_vars),
         pt.join = FALSE,
         main = "")
dev.off()









