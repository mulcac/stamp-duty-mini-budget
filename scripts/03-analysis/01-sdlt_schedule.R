##############################################################################
##############################################################################

# PLOTTING THE SDLT SCHEDULE

##############################################################################
##############################################################################

rm(list=ls())

library(tidyverse)
library(scales)

# Function to calculate SDLT
calculate_sdlt <- function(price, thresholds, rates) {
  tax <- 0
  for (i in 1:length(rates)) {
    lower <- thresholds[i]
    upper <- ifelse(i < length(thresholds), thresholds[i+1], Inf)
    if (price > lower) {
      taxable_amount <- min(price, upper) - lower
      tax <- tax + (taxable_amount * rates[i])
    }
  }
  return(tax)
}

# Define Brackets
# Pre-Sept 2022: 0% up to 125k, 2% to 250k, 5% to 925k, 10% to 1.5m, 12% above
pre_truss_thresh <- c(0, 125000, 250000, 925000, 1500000)
pre_truss_rates  <- c(0, 0.02, 0.05, 0.10, 0.12)

# Post-Sept 2022: 0% up to 250k, 5% to 925k, 10% to 1.5m, 12% above
post_truss_thresh <- c(0, 250000, 925000, 1500000)
post_truss_rates  <- c(0, 0.05, 0.10, 0.12)


prices <- seq(0, 400000, by = 5000)

plot_data <- data.frame(Price = prices) |> 
  rowwise() |> 
  mutate(
    Pre = calculate_sdlt(Price, pre_truss_thresh, pre_truss_rates),
    Post = calculate_sdlt(Price, post_truss_thresh, post_truss_rates)
  ) |> 
  pivot_longer(cols = c(Pre, Post), names_to = "Policy", values_to = "SDLT")



sdlt_schedule_plot <- ggplot(plot_data, aes(x = Price, y = SDLT, color = Policy, linetype = Policy)) +
  geom_line(linewidth = 1.2) + 
  scale_x_continuous(
    labels = label_currency(prefix = "£", scale_cut = cut_short_scale()),
    expand = expansion(mult = c(0, 0.1)) 
  ) +
  scale_y_continuous(
    labels = label_currency(prefix = "£", scale_cut = cut_short_scale())
  ) +
  labs(x = "Sale Price", y = "Tax Liability") +
  theme_minimal() + 
  scale_color_manual(values = c("Pre" = "#e41a1c", "Post" = "#377eb8")) +
  geom_vline(xintercept = 125000, linetype = "dashed", alpha = 0.6, linewidth = 1)


ggsave(
  "output/graphs/SDLT_schedule_change.png", 
  plot = sdlt_schedule_plot,
  width = 6,      # Smaller width = larger text relative to plot
  height = 4,    # 4:3 Aspect Ratio
  dpi = 300,       # High resolution for projection
  bg = "white"     # Ensures no transparency issues on slides
)
