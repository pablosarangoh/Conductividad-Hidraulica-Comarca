# libraries ---------------------------------------------------------------

if (!require("pacman")) install.packages("pacman")
pacman::p_load(
  tidyverse)

# import_data -------------------------------------------------------------

data <- readRDS(
  "data/rds/02_data_wrangling.rds"
)

muestras  <- data[[1]]



# normality_test ----------------------------------------------------------

muestras |> 
  group_by(Tratamiento) |> 
  summarise(
    p_value = shapiro.test(Ks_mm_h)$p.value
  ) |> 
  ungroup()

# p<0.05 los datos no siguen una distribucion normal 


# exclude_outliers_by_IQR -------------------------------------------------

muestras <- muestras |> 
  drop_na(Ks_mm_h) |> 
  group_by(Tratamiento, Profundidad_cm) |> 
  filter(
    !Ks_mm_h %in% boxplot.stats(Ks_mm_h)$out
  ) |> 
  ungroup()

