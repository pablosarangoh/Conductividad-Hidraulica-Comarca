# libraries ---------------------------------------------------------------

if (!require("pacman")) install.packages("pacman")
pacman::p_load(
  tidyverse,
  gt)

# import_data -------------------------------------------------------------

data <- readRDS(
  "data/rds/02_data_wrangling.rds"
)

muestras <- data[[1]]



# descriptive_statistics_total --------------------------------------------

estadisticas_totales <- muestras |> 
  summarise(
    n = sum(!is.na(Ks_mm_h)),
    Avg = mean(Ks_mm_h, na.rm = TRUE),
    Median = median(Ks_mm_h, na.rm = TRUE),
    SD = sd(Ks_mm_h, na.rm = TRUE),
    Min = min(Ks_mm_h, na.rm = TRUE),
    Max = max(Ks_mm_h, na.rm = TRUE),
    Q1 = quantile(Ks_mm_h, 0.25, na.rm = TRUE),
    Q3 = quantile(Ks_mm_h, 0.75, na.rm = TRUE),
    IQR = IQR(Ks_mm_h, na.rm = TRUE),
    .groups = "drop"
  )

estadisticas_totales



# descriptive_statistics_by_depth -----------------------------------------

estadisticas_profundidad <- muestras |> 
  group_by(Profundidad_cm) |> 
  summarise(
    n = sum(!is.na(Ks_mm_h)),
    Avg = mean(Ks_mm_h, na.rm = TRUE),
    Median = median(Ks_mm_h, na.rm = TRUE),
    SD = sd(Ks_mm_h, na.rm = TRUE),
    Min = min(Ks_mm_h, na.rm = TRUE),
    Max = max(Ks_mm_h, na.rm = TRUE),
    Q1 = quantile(Ks_mm_h, 0.25, na.rm = TRUE),
    Q3 = quantile(Ks_mm_h, 0.75, na.rm = TRUE),
    IQR = IQR(Ks_mm_h, na.rm = TRUE),
    .groups = "drop"
  )

estadisticas_profundidad


# descriptive_statistics --------------------------------------------------

estadisticas <- muestras |>
  group_by(Tratamiento, Profundidad_cm) |>
  summarise(
    n = sum(!is.na(Ks_mm_h)),
    Avg = mean(Ks_mm_h, na.rm = TRUE),
    Median = median(Ks_mm_h, na.rm = TRUE),
    SD = sd(Ks_mm_h, na.rm = TRUE),
    Min = min(Ks_mm_h, na.rm = TRUE),
    Max = max(Ks_mm_h, na.rm = TRUE),
    Q1 = quantile(Ks_mm_h, 0.25, na.rm = TRUE),
    Q3 = quantile(Ks_mm_h, 0.75, na.rm = TRUE),
    IQR = IQR(Ks_mm_h, na.rm = TRUE),
    .groups = "drop"
  ) |>
  pivot_longer(
    cols = -c(Tratamiento, Profundidad_cm),
    names_to = "Estadística",
    values_to = "Valor"
  ) |>
  mutate(
    Columna = paste(Tratamiento, Profundidad_cm, "cm")
  ) |>
  select(Estadística, Columna, Valor) |>
  pivot_wider(
    names_from = Columna,
    values_from = Valor
  ) |>
  mutate(
    Estadística = factor(
      Estadística,
      levels = c(
        "n", "Min", "Q1", "Median", "Avg",
        "SD", "Q3", "Max", "IQR"
      )
    )
  ) |>
  arrange(Estadística)


# arrange_table -----------------------------------------------------------

estadisticas_gt <- estadisticas |>
  gt(rowname_col = "Estadística") |>
  tab_spanner(
    label = "Plantations",
    columns = starts_with("Plantations")
  ) |>
  tab_spanner(
    label = "Degraded",
    columns = starts_with("Degraded")
  ) |>
  tab_spanner(
    label = "Pines",
    columns = starts_with("Pines")
  ) |>
  tab_spanner(
    label = "Naturally regenerating",
    columns = starts_with("Naturally")
  ) |> 
  cols_label(
    `Plantations 6 cm` = "6 cm",
    `Plantations 12 cm` = "12 cm",
    `Degraded 6 cm` = "6 cm",
    `Degraded 12 cm` = "12 cm",
    `Pines 6 cm` = "6 cm",
    `Pines 12 cm` = "12 cm",
    `Naturally regenerating 6 cm` = "6 cm", 
    `Naturally regenerating 12 cm` = "12 cm"
  ) |>
  fmt_number(
    columns = where(is.numeric),
    decimals = 1
  ) |>
  tab_header(
    title = "Summary statistics",
    subtitle = "Saturated hydraulic conductivity (mm/h)"
  ) |>
  tab_options(
    table.font.size = px(13),
    data_row.padding = px(5)
  )

estadisticas_gt


# export_statistics -------------------------------------------------------

saveRDS(
  list(
    estadisticas_gt <- estadisticas_gt
  ),
  "data/rds/03_descriptive_statistics.rds"
)

