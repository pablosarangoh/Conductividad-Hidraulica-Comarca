
# libraries ---------------------------------------------------------------

if (!require("pacman")) install.packages("pacman")
pacman::p_load(
  readxl, 
  tidyverse)


# import data -------------------------------------------------------------


# Ingreso los datos crudos de volumen

muestras <- read_excel("data/xlsx/Raw_data_volume_comarca.xlsx", 
                       sheet = "Volumen")

# Convierto las columnas al tipo de variable que requiero

muestras <- muestras |>
  mutate(
    Propietario = as.factor(Propietario),
    Par = as.factor(Par),
    Sitio = as.factor(Sitio),
    Tratamiento = as.factor(Tratamiento),
    Profundidad_cm = as.factor(Profundidad_cm),
    Muestra = as.factor(Muestra),
    Lectura = as.numeric(Lectura),
    Volumen_ml = as.numeric(Volumen_ml)
  )

# Seria bueno poner un data dictionary para que la gente entienda mis variables 
str(muestras)

# import parameters -------------------------------------------------------


# Creo los parámetros para el cálculo de Ks

parametros <- tibble(
  Carga_hidraulica_cm = 110,
  Longitud_cm         = 6, # Longitud del cilindro muestreador
  Diametro_interno_cm = 8.5, # Diametro interno del cilindro muestreador
  Area_transversal_cm2= pi * (Diametro_interno_cm/2)^2, # Area del cilindro muestreador
  Tiempo_lectura_s    = 60
)

str(parametros)



# save import data  -------------------------------------------------------

saveRDS(
  list(
    muestras <- muestras,
    parametros <- parametros
  ),
  "data/rds/datos_importados.rds"
)

