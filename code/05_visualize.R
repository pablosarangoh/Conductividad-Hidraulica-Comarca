
# libraries ---------------------------------------------------------------

if (!require("pacman")) install.packages("pacman")
pacman::p_load(
  tidyverse,
  rstatix)

# import_data -------------------------------------------------------------

data <- readRDS(
  "data/rds/04_statistical_analysis.rds"
)

muestras  <- data[[1]]
muestras_filtradas  <- data[[2]] # Elimina el factor Naturally regenerating de la columna Tratamientos
comparaciones  <- data[[3]] # Resultados de test de Dunn
