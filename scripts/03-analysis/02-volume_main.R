##############################################################################
##############################################################################

# MAIN VOLUME ANALYSIS

##############################################################################
##############################################################################

rm(list=ls())
library(tidyverse)
library(fixest)
library(scales)
library(modelsummary)
library(fastDummies)

data_path <- "clean_data/4_volume_master.rds" # CHANGE WITH PROVIDED FILES

# Set parameters and import ----------------------------------------------

# FIXED - do not edit
treat_date <- as.Date("2022-10-01")
treat_threshold <- 125000

# 9 months either side of treatment
start_date <- as.Date("2022-01-01")
end_date <- as.Date("2023-06-30")

lower_price <- 75000  # to avoid non-sale transfers
upper_price <- 175000

df_long <- read_rds(data_path)
# EVENTUALLY ADD BUFFER CODE HERE


# Intro Plot -------------------------------------------------------------

# plot (log) total monthly transactions vs BofE base rate
df_intro_plot <- df_long |> 
mutate(month = floor_date(datetime, "month")) |> 
filter(month >= start_date) |> 
group_by(month) |> 
summarise(
  volume = n(), 
  bank_rate = first(bank_rate),
  .groups = "drop"
) |> 
mutate(lvolume = log(volume))


volume_base_rate_plot <- df_intro_plot |> 
ggplot(aes(x = month)) +
geom_line(aes(y = volume), color = "black", linewidth = 1) +
geom_step(aes(y = bank_rate * 10000), color = "blue", linewidth = 1) +
geom_vline(xintercept = treat_date, linetype = "dashed") +
labs(x = NULL) +
scale_y_continuous(
  name = "Monthly transaction volume",
  sec.axis = sec_axis(~ . / 10000, name = "Bank of England Base Rate (%)")
) +
scale_x_date(date_labels = "%b %Y") +
theme_minimal() +
theme(
  axis.title.y.right = element_text(color = "blue"),
  axis.text.y.right = element_text(color = "blue")
)

ggsave("output/graphs/monthly_transactions_base_rate.png", 
        plot = volume_base_rate_plot,
        width = 8, height = 4, dpi = 300, bg = "white")



# Define datasets for analysis --------------------------------------------

# long form dataset filtered to price range and with treatment variables defined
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

# aggregated by treatment status only (Huang and Milcheva)
df_twogroup <- df_master |> 
  group_by(month, treated) |> 
  summarise(volume = n(), .groups = "drop") |> 
  mutate(
    lvolume = log(volume),
    post = if_else(month >= treat_date, 1, 0)
  )

# aggregated by region x treatment (Besley et al. - clustered SEs by region)
df_regions <- df_master |> 
  filter(!is.na(region)) |> 
  group_by(month, treated, region) |> 
  summarise(volume = n(), .groups = "drop") |> 
  mutate(
    lvolume = log(volume),
    post = if_else(month >= treat_date, 1, 0)
  )

# aggregated by £5k price bins (Best & Kleven - cluster SEs by price bin)
df_price_bins <- df_master |> 
  filter(!is.na(price)) |> 
  mutate(price_bin = floor(price / 5000) * 5000 ) |> 
  group_by(month, treated, price_bin) |> 
  summarise(volume = n(), .groups = "drop") |> 
  mutate(
    lvolume = log(volume),
    post = if_else(month >= treat_date, 1, 0)
  )

df_house <- df_master |> 
  group_by(month, treated, is_house) |> 
  summarise(volume = n(), .groups = "drop") |> 
  mutate(
    lvolume = log(volume),
    post = if_else(month >= treat_date, 1, 0)
  )

df_urban <- df_master |> 
  group_by(month, treated, is_urban) |> 
  summarise(volume = n(), .groups = "drop") |> 
  mutate(
    lvolume = log(volume),
    post = if_else(month >= treat_date, 1, 0)
  )



# Summary Stats for Volume data ---------------------------------------

# LONG FORM SUMMARY STATS

# PPD balance table - to compare with the full PPD-CTB-Zoopla price dataset
df_summarytable <- df_master |>
  dummy_cols(select_columns = c("type"), 
             remove_first_dummy = FALSE)

df_summarytable <- df_summarytable |>
  mutate(lprice = log(price)) |> 
  rename(
    type_detached = type_D,
    type_flat     = type_F,
    type_semi     = type_S,
    type_terraced = type_T
  )

label_dictionary <- c(
  "price"          = "Price (£)",
  "lprice"         = "log(Price)",
  "type_detached"  = "Detached",
  "type_flat"      = "Flat",
  "type_semi"      = "Semi-Detached",
  "type_terraced"  = "Terraced",
  "is_urban"       = "Urban"
)

existing_vars <- names(label_dictionary)[names(label_dictionary) %in% names(df_summarytable)]

form_final <- as.formula(paste(
  paste0("Heading('", label_dictionary, "') * ", names(label_dictionary), collapse = " + "), 
  "~ factor(treated) * (N + Mean + SD + Min + Max)"
))

datasummary(
  formula = form_final,
  data = df_summarytable,
  output = "latex", 
  title = "Descriptive Statistics by Treatment Group (PPD Only; Full Sample)",
  # Custom formatting for large numbers and decimals
  fmt = 2,
  coef_map = label_dictionary,
)



df_master |> 
  select(c(price, treated)) |> 
    datasummary(
      price + treated ~ Mean + SD + Min + Max + N, 
      data = _,
      output = "latex",
      fmt = 2,
      title = "Summary Statistics for PPD Disaggregated Dataset",
    )

# REGIONAL SUMMARY STATS
# Define region metadata for the note
n_reg <- n_distinct(df_regions$region)
n_mon <- n_distinct(df_regions$month)

# Run the summary with explicit column selection
df_regions |>
  select(volume, lvolume) |>
  datasummary(
    volume + lvolume ~ Mean + SD + Min + Max + N, 
    data = _,
    output = "latex",
    fmt = 2,
    title = "Summary Statistics for Region-Aggregated Volume Dataset",
    notes = paste0("Total Regions: ", n_reg, "; Total Months: ", n_mon)
  )



# Bunching Plot ---------------------------------------------------------

volume_bunching_plot <- df_master |> 
  mutate(post = factor(if_else(datetime >= treat_date, "Post", "Pre"),
                       levels = c("Pre", "Post"))) |> 
  ggplot(aes(x = price, color = post)) +
  geom_density(linewidth = 1, adjust = 1.3, alpha = 0.8) +
  geom_vline(xintercept = treat_threshold, linetype = "dashed") +
  scale_x_continuous(labels = label_dollar(prefix = "£")) +
  scale_color_brewer(palette = "Set1") +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    panel.grid.minor = element_blank(),
    panel.grid.major = element_blank(),
    plot.title = element_text(face = "bold"),
    axis.line = element_line(),
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank()
  ) +
  labs(
    x = "Price",
    y = "Relative density",
    color = NULL,
    fill = NULL
  )

  ggsave("output/graphs/volume_bunching_plot.png", 
  plot = volume_bunching_plot,
  width = 6, height = 4, dpi = 300, bg = "white")


# Plot Trends by Group ---------------------------------------------------

volume_did_trends_plot <- df_regions |> 
  ggplot(aes(x = month, y = lvolume, color = factor(treated), group = factor(treated))) +
  stat_summary(fun = mean, geom = "line", linewidth = 1) +
  scale_color_manual(values = c("0" = "blue", "1" = "red"), 
                     labels = c("From £75,000 to £125,000", "From £125,000 to £175,000"),
                     name = NULL) +
  scale_x_date(date_labels = "%b %y", date_breaks = "2 months", limits = c(start_date, end_date)) +
  geom_vline(
    xintercept = as.Date("2022-09-22"), 
    linetype = "dashed", 
    color = "black"
  ) +
  labs(
    x = NULL, 
    y = "Mean Log Monthly Transactions"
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

ggsave(
  "output/graphs/volume_did_trends_plot.png", 
  plot = volume_did_trends_plot,
  width = 7,      # Smaller width = larger text relative to plot
  height = 4,
  dpi = 300,       # High resolution for projection
  bg = "white"     # Ensures no transparency issues on slides
)


# TWFE Models ------------------------------------------------------------

md_twfe_vol_twogroup <- df_twogroup |> 
  feols(lvolume ~ treated:post | month + treated, data = _)
  
md_twfe_vol_regions <- df_regions |> 
  feols(lvolume ~ treated:post | region + month + treated, cluster = ~region, data = _)

md_twfe_vol_pricebins <- df_price_bins |> 
  feols(lvolume ~ treated:post | price_bin + month, cluster = ~price_bin, data = _)

summary(md_twfe_vol_twogroup)
summary(md_twfe_vol_regions)
summary(md_twfe_vol_pricebins)


# regional only specification
modelsummary(
  md_twfe_vol_regions,
  output = "latex",
  stars = TRUE,
  coef_map = list("treated:post" = "Treated $\\times$ Post"),
  include_fe = TRUE, 
  gof_map = list(
    list("raw" = "nobs", "clean" = "Observations", "fmt" = 0),
    list("raw" = "FE: region", "clean" = "Region Fixed Effects", "fmt" = function(x) ifelse(x, "Yes", "No")),
    list("raw" = "FE: month", "clean" = "Month Fixed Effects", "fmt" = function(x) ifelse(x, "Yes", "No")),
    list("raw" = "r.squared", "clean" = "R-squared", "fmt" = 3)
  ),
  fmt = 3,
  siunitx = FALSE,
  escape = FALSE,
  title = "Volume TWFE Results",
  notes = "Standard errors clustered at the regional level"
)


# aggregation comparison table
fe_rows_vol_comp <- tribble(
  ~term,           ~None,  ~Region, ~"Price Band",
  "Month FE",      "X",    "X",     "X",
  "Region FE",     " ",    "X",     " ",
  "Price Band FE", " ",    " ",     "X"
)

gm_fixed <- list(
  list("raw" = "nobs", "clean" = "Observations", "fmt" = 0),
  list("raw" = "r.squared", "clean" = "R$^2$", "fmt" = 3)
)

modelsummary(
  list(
    "None"       = md_twfe_vol_twogroup,
    "Region"     = md_twfe_vol_regions,
    "Price Band" = md_twfe_vol_pricebins
  ),
  output = "latex",
  tabularray = TRUE,
  escape = FALSE,
  stars = c('+' = .1, '*' = .05, '**' = .01, '***' = .001),
  coef_map = c("treated:post" = "Treated $\\times$ Post"),
  gof_map = gm_fixed,         # Only Obs and R2
  add_rows = fe_rows_vol_comp, # Manual "X" marks sit above Obs
  fmt = 3,
  align = "lccc",
  title = "Volume TWFE Results by Aggregation Level",
  notes = list("+ p < 0.1, * p < 0.05, ** p < 0.01, *** p < 0.001", 
               "Standard errors are clustered at the level of aggregation.")
)



# Event Study ------------------------------------------------------------

  # using the regional aggregation

df_es <- df_regions |> 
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

# create the Treated Interactions manually
# creates a column for each bin that is 1 ONLY if it is that month AND treated
bin_names <- unique(df_es$event_bin)

for(b in bin_names) {
  # skip pre1 as it is the reference category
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
                         " | month + treated + region"))

model_manual <- feols(form,  data = df_es)


coefplot(model_manual, keep = treat_vars)


actual_coefs <- names(coef(model_manual))
target_vars <- actual_coefs[actual_coefs %in% treat_vars]

clean_labels <- target_vars %>%
  gsub("treat_pre", "-", .) %>% 
  gsub("treat_post", "", .) %>%
  gsub("plus", "+", .)


my_dict <- setNames(clean_labels, target_vars)



png("output/graphs/volume_eventstudy.png", 
    width = 6, height = 4, units = "in", res = 300)

coefplot(model_manual, 
         dict = my_dict, 
         drop = setdiff(actual_coefs, target_vars),
         pt.join = FALSE,
         main = "")
dev.off()

# Triple Diff Models -----------------------------------------------------
  # using the regional aggregation


model_triple_house <- df_house |> 
  feols(lvolume ~ treated:post:is_house + treated:post + treated:is_house + post:is_house | month + treated + is_house, data = _)

summary(model_triple_house)

model_triple_urban <- df_urban |> 
  feols(lvolume ~ treated:post:is_urban + treated:post + treated:is_urban + post:is_urban | month + treated + is_urban, data = _)

summary(model_triple_urban)


cm <- c(
  "treated:post:is_house" = "Treated × Post × House",
  "treated:post:is_urban" = "Treated × Post × Urban",
  "treated:is_house"      = "Treated × House",
  "treated:is_urban"      = "Treated × Urban",
  "treated:post"          = "Treated × Post"
)

# 2. Put models in a list
triple_models <- list(
  "House dummy" = model_triple_house,
  "Urban dummy"  = model_triple_urban
)

gm <- list(
  list("raw" = "nobs", "clean" = "Observations", "fmt" = 0),
  list("raw" = "r.squared", "clean" = "R$^2$", "fmt" = 3)
)

modelsummary(
  triple_models,
  coef_map = cm,
  stars = TRUE,
  gof_map = gm,
  output = "latex",
  title = "Volume Triple Difference Coefficients",
  tabularonly = TRUE,
  escape = FALSE # Set to FALSE so the R^2 LaTeX renders correctly
)
