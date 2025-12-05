library(tidyverse)
library(fuzzyjoin)


ppd_df <- read_rds("clean_data/ppd_21-23.rds")

summary(ppd_df$price)

