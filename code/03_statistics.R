# libraries ---------------------------------------------------------------

if (!require("pacman")) install.packages("pacman")
pacman::p_load(
  tidyverse)

# import_data -------------------------------------------------------------

data <- readRDS(
  "data/rds/data_procesada.rds"
)