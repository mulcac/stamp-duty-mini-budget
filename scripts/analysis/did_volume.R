rm(list=ls())
library(tidyverse)
library(fixest)
library(scales)

df_long <- read_rds("int_data/1a_ppd.rds")

plot_start_date <- as.Date("2022-10-01")
plot_end_date <- as.Date("2023-12-31")

sample_start_date <- as.Date("2022-01-01")
treat_date <- as.Date("2022-10-01") # actual date was 2022-09-23, but want the treat month to be October
sample_end_date <- as.Date("2023-10-01")

treat_threshold <- 125000 # below this always exempt from SDLT
lower_price <- 0 # to avoid non-sale transfers
upper_price <- 10000000

df_intro_plot <- df_long |> 
  mutate(month = floor_date(datetime, "month")) |> 
  filter(month >= sample_start_date) |> 
  group_by(month) |> 
  summarise(volume = n(), .groups = "drop") |> 
  mutate(lvolume = log(volume))



df_intro_plot |> 
  ggplot(aes(x = month, y = volume)) +
  geom_line(color = "black", linewidth = 1) +
  labs(x = NULL, y = "Monthly Transactions") +
  # Vertical line for the treatment date
geom_vline(
    xintercept = treat_date, 
    linetype = "dashed", 
    color = "black", 
    linewidth = 0.8
  ) +
  annotate(
    "text", 
    x = treat_date, 
    y = Inf,                
    label = "Truss budget", 
    vjust = -0.5,            # Negative vjust moves it ABOVE the top boundary
    hjust = 0.5,             # 0.5 centers the text on the x-coordinate
    size = 5,
    fontface = "italic"
  ) +
  theme_minimal(base_size = 14) + # Boosts all font sizes (labels, axes, etc.)
  theme(
    legend.position = "bottom",
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank(),
    panel.grid.minor.y = element_blank(),
    axis.line.x = element_line(color = "black"),
    axis.line.y = element_line(color = "black"),
    # margin ensures the label or line near the edge isn't clipped
    plot.margin = margin(t = 10, r = 50, b = 10, l = 10, unit = "pt"),
    # Optional: specifically make axis titles even larger if needed
    axis.title.y = element_text(size = 14)
  ) +
  scale_y_continuous(labels = label_comma(), expand = expansion(mult = c(0, 0.1))) +
  scale_x_date(date_labels = "%b %Y")

intro_volume_plot <- df_intro_plot |> 
  ggplot(aes(x = month, y = volume)) +
  geom_line(color = "black", linewidth = 1) +
  labs(x = NULL, y = NULL) +
  geom_vline(
    xintercept = treat_date, 
    linetype = "dashed", 
    color = "black", 
    linewidth = 0.8
  ) +
  annotate(
    "text", 
    x = treat_date, 
    y = Inf,                
    label = "Truss budget", 
    vjust = -0.5,
    hjust = 0.5,
    size = 8,
    color = "black"
  ) +
  theme_minimal(base_size = 22) +
  theme(
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank(),
    panel.grid.minor.y = element_blank(),
    axis.line.x = element_line(color = "black"),
    axis.line.y = element_line(color = "black"),
    plot.margin = margin(t = 30, r = 40, b = 10, l = 10, unit = "pt")
  ) +
  scale_y_continuous(labels = label_comma()) +
  scale_x_date(date_labels = "%b %Y") +
  coord_cartesian(clip = "off")


ggsave(
  "output/graphs/intro_volume_ts.png", 
  plot = intro_volume_plot,
  width = 8,      # Smaller width = larger text relative to plot
  height = 3.5,
  dpi = 300,       # High resolution for projection
  bg = "white"     # Ensures no transparency issues on slides
)
  
  

df_master <- df_long |> 
  filter(price <= upper_price & price >= lower_price) |> 
  mutate(
    treated = if_else(price >= treat_threshold, 1, 0),
    #month = floor_date(datetime, "month"),
    
    is_house = if_else(type %in% c("D", "S", "T"), 1, 0),
    newbuild = if_else(newbuild == "Y", 1, 0)
  ) 


# TWFE setup ----------------------------------------------------

df_twfe <- df_master |> 
  group_by(month, treated) |> 
  summarise(volume = n(), .groups = "drop") |> 
  mutate(lvolume = log(volume))

# plotting pre-trends (in log volumes - doesn't hold in levels)
df_twfe |> 
  ggplot(aes(x = month, y = lvolume, color = factor(treated))) +
  geom_line() +
  scale_color_manual(
    values = c("0" = "blue", "1" = "red"), 
    labels = c("£100,000 < Price < £125,000", "£150,000 > Price > £125,000"),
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
  )


# TWFE Model -------------------------------------------------------------

model_twfe <- df_twfe |> 
  filter(month >= sample_start_date & month <= sample_end_date) |> 
  mutate(post = if_else(month >= treat_date, 1, 0)) |> 
  feols(lvolume ~ treated:post | month + treated, data = _)

summary(model_twfe) # insignificant coefficient 0.101
  # upper bound on the effect is approx 0.22 (LOG INTERPRETATION NEEDED)


# Triple Difference Models -----------------------------------------------

# using H = 1 if the property is a house, 0 otherwise
df_ddd_house <- df_master |> 
  filter(month >= sample_start_date & month <= sample_end_date) |> 
  group_by(month, treated, is_house) |> 
  summarise(volume = n(), .groups = "drop") |> 
  mutate(lvolume = log(volume),
          post = if_else(month >= treat_date, 1, 0))

model_ddd_house <- feols(lvolume ~ treated:post + post:is_house + treated:is_house + treated:post:is_house | month + treated + is_house, data = df_ddd_house)

summary(model_ddd_house) # needs proper interpretation

# using H = 1 if the property is a new-build property, 0 otherwise
df_ddd_new <- df_master |> 
  filter(month >= sample_start_date & month <= sample_end_date) |> 
  group_by(month, treated, newbuild) |> 
  summarise(volume = n(), .groups = "drop") |> 
  mutate(lvolume = log(volume),
         post = if_else(month >= treat_date, 1, 0))

#model_ddd_new <- feols(lvolume ~ treated:post:newbuild | month + treated + newbuild, data = df_ddd_new)

model_ddd_new <- feols(lvolume ~ treated:post + post:newbuild + treated:newbuild + treated:post:newbuild | month + treated + newbuild, data = df_ddd_new)

summary(model_ddd_new)



# Event Study ------------------------------------------------------------

df_es <- df_twfe |> 
  filter(month >= sample_start_date & month <= sample_end_date) |> 
  mutate(
    # Calculate relative periods (Oct 2022 = 0)
    rel_period = (interval(treat_date, month) %/% months(1)),
    
    # Create period names (pre1 = Sept, post0 = Oct, etc.)
    period_name = case_when(
      rel_period < 0  ~ paste0("pre", abs(rel_period)),
      rel_period >= 0 ~ paste0("post", rel_period)
    ),
    val = 1
  ) |> 
  # Pivot to wide format
  pivot_wider(names_from = period_name, values_from = val, values_fill = 0) |> 
  # interact all 'pre' and 'post' columns EXCEPT 'pre1' (Sept 2022)
  mutate(across(
    (starts_with("pre") | starts_with("post")) & !matches("^pre1$"), 
    ~ .x * treated,
    .names = "treat_{.col}"
  ))

# currently not working - negative degrees of freedom. 
  # would need to use a longer sample, or reduce number of vars, with a generic (treat:pre9plus) to give positive dof
pre_vars <- c(paste0("pre", 9:2))
post_vars <- c(paste0("post", 0:12))
prepost_vars <- c(pre_vars, post_vars)

interaction_vars <- paste0("treat_", prepost_vars)

# Run the model using the .[vars] macro
model_es <- feols(
  lvolume ~ .[interaction_vars] | month + treated, 
  data = df_es
)

summary(model_es)


coefplot(model_es)
