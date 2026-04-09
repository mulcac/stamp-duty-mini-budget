rm(list=ls())

library(tidyverse)
library(fixest)
library(modelsummary)
library(fastDummies)

# Set parameters and import ----------------------------------------------
# FIXED - do not edit
treat_date <- as.Date("2022-10-01")
treat_threshold <- 125000

# 9 months either side of treatment
start_date <- as.Date("2022-01-01")
end_date <- as.Date("2023-06-30")

lower_price <- 75000
upper_price <- 175000

df_in <- read_rds("clean_data/4_price_master.rds") |> filter(
  !(ctb %in% c("F", "G", "H")) # remove the most expensive council tax bands; likely to be anomalous housing
 )

df_master <- df_in |> 
  filter(
    price <= upper_price & price >= lower_price &
    month >= start_date & month <= end_date
    ) |> 
  mutate(
    treated = if_else(price >= 125000, 1, 0),
    post = if_else(month >= treat_date, 1, 0),

    is_house = as.factor(if_else(type %in% c("D", "S", "T"), 1, 0))
  )


# Summary Stats for Price Data -------------------------------------------

# median ltv, variable_share (region x quarter)


library(modelsummary)
library(fastDummies)
library(dplyr)

# 1. Create Dummies
df_summarytable <- df_master |>
  dummy_cols(select_columns = c("type", "ctb"), 
             remove_first_dummy = FALSE)

# 2. Explicit Rename (Matching your specific labels)
# Note: Ensure these names match the ones in the grep list from earlier
df_summarytable <- df_summarytable |>
  rename(
    type_detached = type_D,
    type_flat     = type_F,
    type_semi     = type_S,
    type_terraced = type_T,
    ctb_a         = ctb_A,
    ctb_b         = ctb_B,
    ctb_c         = ctb_C,
    ctb_d         = ctb_D,
    ctb_e         = ctb_E
  )

# 3. Define Dictionary (Keys must match the RENAME above exactly)
label_dictionary <- c(
  "price"          = "Price (£)",
  "lprice"         = "log(Price)",
  "num_bed"        = "Bedrooms",
  "num_bath"       = "Bathrooms",
  "num_receptions" = "Reception rooms",
  "type_detached"  = "Detached",
  "type_flat"      = "Flat",
  "type_semi"      = "Semi-Detached",
  "type_terraced"  = "Terraced",
  "ctb_a"          = "Band A",
  "ctb_b"          = "Band B",
  "ctb_c"          = "Band C",
  "ctb_d"          = "Band D",
  "ctb_e"          = "Band E",
  "is_urban"       = "Urban",
  "median_ltv"     = "Median LTV ratio (region x quarter)",
  "variable_share" = "Region share of variable-rate mortgages"
)

# 4. Filter for only existing variables (Prevents 'Object Not Found' errors)
existing_vars <- names(label_dictionary)[names(label_dictionary) %in% names(df_summarytable)]

# 5. Build Formula
# Using 'All(existing_vars)' is a cleaner way to handle character vectors in datasummary
form_balance <- as.formula(paste(
  paste(existing_vars, collapse = " + "), 
  "~ factor(treated) * (N + Mean + SD + Min + Max)"
))

# 6. Generate the Table
datasummary(
  formula = form_balance,
  data = df_summarytable,
  output = "latex", 
  title = "Descriptive Statistics by Treatment Group (Complete Price Dataset Only)",
  # coef_map renames the rows based on the dictionary
  coef_map = label_dictionary,
  # Custom formatting for large numbers and decimals
  fmt = 3
)


# 1. Ensure the dictionary is set up correctly
label_dictionary <- c(
  "price"          = "Price (£)",
  "lprice"         = "log(Price)",
  "num_bed"        = "Bedrooms",
  "num_bath"       = "Bathrooms",
  "num_receptions" = "Reception rooms",
  "type_detached"  = "Detached",
  "type_flat"      = "Flat",
  "type_semi"      = "Semi-Detached",
  "type_terraced"  = "Terraced",
  "ctb_a"          = "Band A",
  "ctb_b"          = "Band B",
  "ctb_c"          = "Band C",
  "ctb_d"          = "Band D",
  "ctb_e"          = "Band E",
  "is_urban"       = "Urban",
  "median_ltv"     = "Median LTV ratio",
  "variable_share" = "Variable-rate share"
)

# 2. Use the 'Arguments' feature in datasummary to force the names
# We use 'Heading()' in the formula to rename them on the fly
# This is more reliable than coef_map for descriptive tables
form_final <- as.formula(paste(
  paste0("Heading('", label_dictionary, "') * ", names(label_dictionary), collapse = " + "), 
  "~ factor(treated) * (N + Mean + Median + SD + Min + Max)"
))

# 3. Generate the table
datasummary(
  formula = form_final,
  data = df_summarytable,
  output = "latex", 
  title = "Price Dataset Summary Statistics By Treatment Status",
  fmt = 3
)



# Plot Trends by Group ---------------------------------------------------

get_residual_plot_data <- function(df_input) {

  res_mod <- feols(lprice ~ treated + num_bed + num_bath + num_receptions | 
                     ctb + type, 
                   data = df_input)
  
  df_filtered <- df_input[obs(res_mod), ]
  df_filtered$adj_lprice <- resid(res_mod)
  
  plot_data <- df_filtered |> 
    group_by(treated, month) |> 
    summarise(
      mean_res = mean(adj_lprice, na.rm = TRUE),
      se_res = sd(adj_lprice, na.rm = TRUE) / sqrt(n()),
      .groups = "drop"
    ) 
  
  return(plot_data)
}
# 1: Normalised DiD trends by group (no controls other than a time-invariant intercept)  
price_unconditional_trends_plot <- df_master |> 
  group_by(month, treated) |> 
  summarise(mean_lprice = mean(lprice, na.rm = TRUE), .groups = "drop") |> 
  group_by(treated) |> 
  # Normalize: Subtract the value of the first month from all months
  mutate(indexed_price = mean_lprice - first(mean_lprice[order(month)])) |> 
  ggplot(aes(x = month, y = indexed_price, color = factor(treated))) +
  geom_line(linewidth = 1) +
  geom_vline(xintercept = treat_date, linetype = "dashed", color = "grey50") +
  scale_color_manual(values = c("0" = "blue", "1" = "red"), 
                    labels = c("From £75,000 to £125,000", "From £125,000 to £175,000"),
                    name = NULL) +
    scale_x_date(date_labels = "%b %y", date_breaks = "2 months") +
  theme_minimal() +
  labs(
    y = "Change in Log Price (Relative to Start)",
    x = NULL
  ) +
  theme(
    legend.position = "bottom",
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank(),
    panel.grid.minor.y = element_blank(),
    axis.line.x = element_line(color = "black"),
    axis.line.y = element_line(color = "black")
  )


# 2: Residuals after controls applied (no DiD coefficient)
plot_data_2 <- get_residual_plot_data(df_master)

 price_conditional_trends_plot <- ggplot(plot_data_2, aes(x = month, y = mean_res, color = factor(treated), fill = factor(treated))) +
  geom_line(linewidth = 1) +
  labs(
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
  scale_color_manual(values = c("0" = "blue", "1" = "red"), 
                  labels = c("From £75,000 to £125,000", "From £125,000 to £175,000"),
                  name = NULL) +
  theme_minimal() +
  theme(
        legend.position = "bottom",
  panel.grid.major.x = element_blank(),
  panel.grid.minor.x = element_blank(),
  panel.grid.minor.y = element_blank(),
  axis.line.x = element_line(color = "black"),
  axis.line.y = element_line(color = "black")
  )
  
# 3: Pre-trends only, with controls
plot_data_3 <- df_master |> 
  filter(month < treat_date) |> # model estimated on strictly pre-treatment data
  get_residual_plot_data()
  
 price_pre_trends_plot <- ggplot(plot_data_3, aes(x = month, y = mean_res, color = factor(treated), fill = factor(treated))) +
  geom_line(linewidth = 1) +
  labs(
    y = "Mean Price Residual", x = NULL
  ) +
  scale_color_manual(values = c("0" = "blue", "1" = "red"), 
                      labels = c("Control", "Treated"),
                    name = NULL) +
  scale_fill_manual(values = c("0" = "blue", "1" = "red"), 
                    labels = c("Control", "Treated"),
                  name = NULL) +
  scale_x_date(
    date_labels = "%b %y", 
    date_breaks = "2 months",
    expand = expansion(mult = c(0.05, 0.1)) # Adds 10% extra space to the right
  ) +
  geom_vline(xintercept = as.Date("2022-09-22"), linetype = "dashed") +
  scale_color_manual(values = c("0" = "blue", "1" = "red"), 
                  labels = c("From £75,000 to £125,000", "From £125,000 to £175,000"),
                  name = NULL) +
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
  "output/graphs/price_unconditional_trends_plot .png", 
  plot = price_unconditional_trends_plot ,
  width = 7,      # Smaller width = larger text relative to plot
  height = 4,
  dpi = 300,       # High resolution for projection
  bg = "white"     # Ensures no transparency issues on slides
)
ggsave(
  "output/graphs/price_conditional_trends_plot .png", 
  plot = price_conditional_trends_plot ,
  width = 7,      # Smaller width = larger text relative to plot
  height = 4,
  dpi = 300,       # High resolution for projection
  bg = "white"     # Ensures no transparency issues on slides
)
ggsave(
  "output/graphs/price_pre_trends_plot .png", 
  plot = price_pre_trends_plot ,
  width = 7,      # Smaller width = larger text relative to plot
  height = 4,
  dpi = 300,       # High resolution for projection
  bg = "white"     # Ensures no transparency issues on slides
)
  

# TWFE Models ------------------------------------------------------------

# Main TWFE (no controls, main controls, extra controls, main controls + impulse dummy)

md_twfe_no_controls <- df_master |> 
  feols(lprice ~ treated:post | treated + month + ctb, 
    data = _)
summary(md_twfe_no_controls)

md_twfe_primary_controls <- df_master |> 
  feols(lprice ~ treated:post + num_bed + num_bath + num_receptions | treated + month + ctb + pcu_outcode + type,  
    cluster = ~pcu_outcode, data = _)
summary(md_twfe_primary_controls)

md_twfe_extra_controls <- df_master |> 
  feols(lprice ~ treated:post + num_bed + num_bath + num_receptions + median_ltv + variable_share | treated + month + ctb + pcu_outcode + type,  
    cluster = ~pcu_outcode, data = _)
summary(md_twfe_extra_controls)

md_twfe_impulse <- df_master |> 
  mutate(impulse_dummy = if_else((month == as.Date("2022-07-01") & treated==1), 1, 0)) |> 
  feols(lprice ~ treated:post + num_bed + num_bath + num_receptions + impulse_dummy | treated + month + ctb + pcu_outcode + type, 
    cluster = ~pcu_outcode, data = _)
summary(md_twfe_impulse)



fe_rows <- tribble(
  ~term, ~Base, ~Primary, ~Extra, ~Impulse,
  "Month FE", "X", "X", "X", "X",
  "Council Tax Band FE", "X", "X", "X", "X",
  "Outcode FE", " ", "X", "X", "X",
  "Property Type FE", " ", "X", "X", "X"
)

gm_fixed <- list(
  list("raw" = "nobs", "clean" = "Observations", "fmt" = 0),
  list("raw" = "r.squared", "clean" = "R$^2$", "fmt" = 3)
)

modelsummary(
  list(
    "Base" = md_twfe_no_controls,
    "Primary" = md_twfe_primary_controls,
    "Extra" = md_twfe_extra_controls,
    "Impulse" = md_twfe_impulse
  ),
  output = "latex",
  tabularray = TRUE,
  escape = FALSE, 
  stars = c('+' = .1, '*' = .05, '**' = .01, '***' = .001),
  coef_map = c("treated:post" = "Treated $\\times$ Post"),
  gof_map = gm_fixed,         # Only the bottom two rows
  add_rows = fe_rows,         # Manual FE rows (stacked above GOF)
  fmt = 4,
  align = "lcccc",
  title = "Price TWFE Results",
  notes = list("Standard errors clustered at the Postcode Outcode level")
)


# could do with a plot showing the mean/median value in the treated x post group to show average change vs average saving


# Event Study ------------------------------------------------------------

df_es <- df_master |> 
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

actual_coefs <- names(coef(model_manual))
target_vars <- actual_coefs[actual_coefs %in% treat_vars]

clean_labels <- target_vars %>%
  gsub("treat_pre", "-", .) %>% 
  gsub("treat_post", "", .) %>%
  gsub("plus", "+", .)

my_dict <- setNames(clean_labels, target_vars)


png("output/graphs/price_eventstudy.png", 
    width = 6, height = 4, units = "in", res = 300)

coefplot(model_manual, 
         dict = my_dict, 
         drop = setdiff(actual_coefs, target_vars),
         pt.join = FALSE,
         main = "")
dev.off()
  


# Triple Diff Models -----------------------------------------------------

df_master |>
  group_by(post, treated, is_urban) |>
  tally() |>
  mutate(pct = n / sum(n) * 100) |>
  arrange(post, treated, is_urban)

model_triple_house <- df_master |> 
  feols(lprice ~ treated:post:is_house + treated:post + treated:is_house + post:is_house + num_bed + num_bath + num_receptions + variable_share | treated + month + ctb + pcu_outcode + type,
  cluster = ~pcu_outcode)
summary(model_triple_house)
wald(model_triple_house, keep = "treated:post")

model_triple_urban <- df_master |> 
  feols(lprice ~ treated:post:is_urban + treated:post + treated:is_urban + post:is_urban + num_bed + num_bath + num_receptions + variable_share | treated + month + ctb + pcu_outcode + type + is_urban,
  cluster = ~pcu_outcode)
summary(model_triple_urban)

cm <- c(
  "treated:post:is_house1" = "Treated × Post × House",
  "treated:post:is_urban" = "Treated × Post × Urban",
  "treated:is_house1"      = "Treated × House",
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
  gof_map = gm,  # This replaces gof_omit and kills the FE rows
  output = "latex",
  title = "Price Triple Difference Coefficients",
  tabularonly = TRUE,
  escape = FALSE # Set to FALSE so the R^2 LaTeX renders correctly
)


