# libraries ---------------------------------------------------------------

if (!require("pacman")) install.packages("pacman")
pacman::p_load(
  tidyverse)

# import_data -------------------------------------------------------------

data <- readRDS(
  "data/rds/02_data_wrangling.rds"
)

muestras  <- data[[1]]
