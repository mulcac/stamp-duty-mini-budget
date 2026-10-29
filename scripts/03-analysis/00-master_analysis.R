rm(list=ls())
options(max.deparse.length = Inf) 

# 2. Ensure wide regression tables don't wrap and break formatting
options(width = 120) 

# 3. Ensure R keeps the original source code formatting
options(keep.source = TRUE)

log_file <- paste0("output/analysis_log_", format(Sys.time(), "%Y-%m-%d_%H%M"), ".txt")

sink(log_file, append = FALSE, split = TRUE)

cat("
================================================================================
REQUIRED PACKAGES:
tidyverse, scales, fixest, modelsummary, fastDummies

DATA REPLICATION NOTICE:
Two datasets required for replication are supplied in the Zip folder:
1. volume_data_replication.rds
2. price_data_replication.rds

Separately is combined_dataset.csv, containing both datasets for visual inspection
(Distinguished by the variable ``source'')

LOG FILE DISCREPANCIES:
Please note the following changes from the internal production files:
- Zoopla variables (UBDC) have been randomised following the same distribution 
  to comply with data access agreements.
- Dates have been filtered to the sample window 
  to minimise file size. This only affects Figure 2.
================================================================================
\n")

source("scripts/03-analysis/01-sdlt_schedule.R", echo = TRUE, max.deparse.length = Inf)

source("scripts/03-analysis/02-volume_main.R", echo = TRUE, max.deparse.length = Inf)

source("scripts/03-analysis/03-price_main.R", echo = TRUE, max.deparse.length = Inf)

source("scripts/03-analysis/04-volume_checks.R", echo = TRUE, max.deparse.length = Inf)

source("scripts/03-analysis/05-price_checks.R", echo = TRUE, max.deparse.length = Inf)


sink()
