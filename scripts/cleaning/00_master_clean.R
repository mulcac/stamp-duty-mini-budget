rm(list=ls())

source("scripts/cleaning/1a_ppd_import.R")
source("scripts/cleaning/1b_zoopla_import.R")
source("scripts/cleaning/1c_ctb_import.R")



source("scripts/cleaning/2a_ppd_clean.R")
source("scripts/cleaning/2b_zoopla_clean.R")
source("scripts/cleaning/2c_ons_clean.R")
source("scripts/cleaning/2d_fca_clean.R")


source("scripts/cleaning/3_join_all.R")

