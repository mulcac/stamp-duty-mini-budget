rm(list=ls())
options(max.deparse.length = Inf) 

# Ensure wide regression tables don't wrap and break formatting
options(width = 120) 

# Ensure R keeps the original source code formatting
options(keep.source = TRUE)

log_file <- paste0("output/analysis_log_", format(Sys.time(), "%Y-%m-%d_%H%M"), ".txt")

sink(log_file, append = FALSE, split = TRUE)

cat("
================================================================================
REQUIRED PACKAGES:
tidyverse, scales, fixest, modelsummary, fastDummies

DATA REPLICATION NOTICE:
Two datasets required for replication are produced by the cleaning pipeline, given necessary raw data:
1. volume_data_replication.rds
2. price_data_replication.rds
================================================================================
\n")

source("scripts/03-analysis/01-sdlt_schedule.R", echo = TRUE, max.deparse.length = Inf)

source("scripts/03-analysis/02-volume_main.R", echo = TRUE, max.deparse.length = Inf)

source("scripts/03-analysis/03-price_main.R", echo = TRUE, max.deparse.length = Inf)

source("scripts/03-analysis/04-volume_checks.R", echo = TRUE, max.deparse.length = Inf)

source("scripts/03-analysis/05-price_checks.R", echo = TRUE, max.deparse.length = Inf)


sink()
