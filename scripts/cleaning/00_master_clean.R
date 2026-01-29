rm(list=ls())

source("scripts/cleaning/1a_ppd_import.R")
source("scripts/cleaning/1b_zoopla_import.R")
source("scripts/cleaning/1c_ctb_import.R")



source("scripts/cleaning/2a_ppd_clean.R")
source("scripts/cleaning/2b_zoopla_clean.R")


source("scripts/cleaning/3a_join_ppd_zoopla.R")
source("scripts/cleaning/3b_join_ppd_ctb.R")
