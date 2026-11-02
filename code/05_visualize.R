
# libraries ---------------------------------------------------------------

if (!require("pacman")) install.packages("pacman")
pacman::p_load(
  tidyverse,
  patchwork)

# import_data -------------------------------------------------------------

data <- readRDS(
  "data/rds/04_statistical_analysis.rds"
)

muestras  <- data[[1]]
muestras_filtradas  <- data[[2]] # Elimina el factor Naturally regenerating de la columna Tratamientos
comparaciones  <- data[[3]] # Resultados de test de Dunn



# format_data -------------------------------------------------------------


muestras_viz <- muestras |> 
  mutate(
    Par = as.numeric(as.character(Par)),
    Par = case_when(
      Propietario == "Bosque Pino Monjas" ~ 1,
      Propietario == "Bosque Pino Simon" ~ 2,
      Propietario == "Bosque Pino Epitafio Batata" ~ 3,
      Propietario == "Bosque Pino Peñon" ~ 4,
      Propietario == "Bosque Pino Pedro" ~ 5,
      Propietario == "Bosque Pino Escuela" ~ 6,
      TRUE ~ Par
    ), 
    Tratamiento = fct_relevel(Tratamiento, 
                              "Degraded",
                              "Plantations",
                              "Naturally regenerating",
                              "Pines") 
  )


