
# libraries ---------------------------------------------------------------

if (!require("pacman")) install.packages("pacman")
pacman::p_load(
  tidyverse,
  Hmisc)

options(prType = 'html')

# import_data -------------------------------------------------------------

data <- readRDS(
  "data/rds/01_import.rds"
)

muestras  <- data[[1]]
parametros <- data[[2]]


# transform_data ----------------------------------------------------------

# Calculo el volumen promedio para cada una de las muestras
muestras <- muestras |> 
  group_by(Propietario, Par, Sitio, Tratamiento, Profundidad_cm, Muestra) |> 
  summarise(
    Volumen_promedio_ml = mean(Volumen_ml, na.rm = TRUE),
    .groups = "drop"
  ) 

# Obtengo el caudal y el Ks para cada una de las muestras 

muestras <- muestras |> 
  mutate(
    Q_ml_s = Volumen_promedio_ml / parametros$Tiempo_lectura_s,
    Ks_cm_s = Q_ml_s * parametros$Longitud_cm /
      (parametros$Area_transversal_cm2 * parametros$Carga_hidraulica_cm),
    Ks_mm_h = Ks_cm_s * 36000
  )

muestras <- muestras |> 
  mutate(
    Tratamiento = fct_relevel(Tratamiento,  # Cambiar el orden de los factores de tratamiento
                              "Degraded",
                              "Plantations",
                              "Naturally regenerating",
                              "Pines"),
    Tratamiento = fct_recode(  # Abreviar los factores de tratamientos 
      Tratamiento,
      D = "Degraded",
      PT = "Plantations",
      NG = "Naturally regenerating",
      PP = "Pines"
  ))
  

# export_data -------------------------------------------------------------

saveRDS(
  list(
    muestras <- muestras
    ),
  "data/rds/02_data_wrangling.rds"
)


# create_labels_for_variable_dictionary -----------------------------------

# Etiquetas para los datos de las muestras

label(muestras$Propietario) <- "Name of the landowner associated with the sampling site."
label(muestras$Par) <- "Identifier of the plantation–degraded land pair (Ex. GG - Plantantion, GG1 - Degraded, GG2 - Naturally regenating)."
label(muestras$Sitio) <- "Unique identifier of the sampling site."
label(muestras$Tratamiento) <- "Land-use category: Plantations, Degraded, Naturally regenerating, or Pines."
label(muestras$Profundidad_cm) <- "Soil sampling depth, represented by the lower boundary of the sampled interval (6 or 12 cm)."
units(muestras$Profundidad_cm) <- "cm"
label(muestras$Muestra) <- "Identifier of the soil core within each sampling site and depth."
label(muestras$Volumen_promedio_ml) <- "Mean	volume of water collected during a measurement interval."
units(muestras$Volumen_promedio_ml) <- "ml"
label(muestras$Q_ml_s) <- "Volumetric discharge of water."
units(muestras$Q_ml_s) <- "ml/s"
label(muestras$Ks_cm_s) <- 	"Saturated hydraulic conductivity calculated using Darcy's Law"
units(muestras$Ks_cm_s) <- "cm/s"
label(muestras$Ks_mm_h) <- "Saturated hydraulic conductivity converted to millimeters per hour."
units(muestras$Ks_mm_h) <- "mm/h"

# Etiquetas para los datos de los parametros 

label(parametros$Carga_hidraulica_cm) <- "Hydraulic head difference between the water inlet and outlet reference levels."
units(parametros$Carga_hidraulica_cm) <- "cm"
label(parametros$Longitud_cm) <- "Length of the soil core used in the hydraulic conductivity calculation."
units(parametros$Longitud_cm) <- "cm"
label(parametros$Diametro_interno_cm) <- "Internal diameter of the soil core."
units(parametros$Longitud_cm) <- "cm"
label(parametros$Area_transversal_cm2) <- "Cross-sectional area of the soil core."
units(parametros$Area_transversal_cm2) <- "cm2"
label(parametros$Tiempo_lectura_s) <- "Time required to measure the water volume per soil core."
units(parametros$Tiempo_lectura_s) <- "s"


# create_variable_dictionary ----------------------------------------------

variables_dictionary_muestras <- contents(muestras)
variables_dictionary_parametros <- contents(parametros)


# export_variable_dictionaries --------------------------------------------


# Muestras
cat(
  Hmisc::html(variables_dictionary_muestras),
  file = "data/html/variables_dictionary_muestras.html"
)

# Paramatros
cat(
  Hmisc::html(variables_dictionary_parametros),
  file = "data/html/variables_dictionary_parametros.html"
)

# Abrirlos en el navegador

browseURL("data/html/variables_dictionary_muestras.html")
browseURL("data/html/variables_dictionary_parametros.html")
