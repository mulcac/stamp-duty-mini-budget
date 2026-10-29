rm(list=ls())

source("scripts/02-cleaning/1a_ppd_import.R")
source("scripts/02-cleaning/1b_zoopla_import.R")
source("scripts/02-cleaning/1c_ctb_import.R")



source("scripts/02-cleaning/2a_ppd_clean.R")
source("scripts/02-cleaning/2b_zoopla_clean.R")
source("scripts/02-cleaning/2c_ons_clean.R")
source("scripts/02- cleaning/2d_fca_clean.R")


source("scripts/02-cleaning/3_join_all.R")

