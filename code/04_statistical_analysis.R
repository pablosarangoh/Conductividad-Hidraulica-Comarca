
# libraries ---------------------------------------------------------------

if (!require("pacman")) install.packages("pacman")
pacman::p_load(
  tidyverse,
  rstatix)

# import_data -------------------------------------------------------------

data <- readRDS(
  "data/rds/02_data_wrangling.rds"
)

muestras  <- data[[1]]


# exclude_outliers_by_IQR -------------------------------------------------

muestras <- muestras |> 
  drop_na(Ks_mm_h) |> 
  group_by(Tratamiento, Profundidad_cm) |> 
  filter(
    !Ks_mm_h %in% boxplot.stats(Ks_mm_h)$out
  ) |> 
  ungroup()


# eliminate_factor --------------------------------------------------------

muestras_filtradas <- muestras |> 
  filter(Tratamiento != "Naturally regenerating") |> 
  droplevels()

levels(muestras_filtradas$Tratamiento)

# normality_test ----------------------------------------------------------

muestras_filtradas |> 
  group_by(Tratamiento) |> 
  summarise(
    p_value = shapiro.test(Ks_mm_h)$p.value
  ) |> 
  ungroup()

# p<0.05 los datos no siguen una distribucion normal 


# obtain_median_data ------------------------------------------------------

muestras_filtradas <- muestras_filtradas |>
  group_by(Propietario, Par, Sitio, Tratamiento, Profundidad_cm) |>
  summarise(
    Ks_mm_h_mediana = median(Ks_mm_h, na.rm = TRUE),
    .groups = "drop"
  )


# anova_model -------------------------------------------------------------

anova_modelo <- aov(
  Ks_mm_h_mediana ~ Tratamiento,
  data = muestras_filtradas
)

summary(anova_modelo)


# normality_test_residuals ------------------------------------------------

shapiro.test(anova_modelo$residuals)

# p<0.05 los reisudos no siguen una distribucion normal


# non_parametric_kruskal_test ---------------------------------------------

kruskal.test(
  Ks_mm_h_mediana ~ Tratamiento,
  data = muestras_filtradas
)


# post_hoc_test -----------------------------------------------------------

comparaciones <- muestras_filtradas |>
  group_by(Profundidad_cm) |>
  dunn_test(
    Ks_mm_h_mediana ~ Tratamiento,
    p.adjust.method = "holm"
  ) |>
  add_significance("p.adj")

comparaciones


# export_data -------------------------------------------------------------

saveRDS(
  list(
    muestras <- muestras,
    muestras_filtradas <- muestras_filtradas,
    comparaciones <- comparaciones
  ),
  "data/rds/04_statistical_analysis.rds"
)

