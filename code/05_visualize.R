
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

# create_graphics ---------------------------------------------------------


grafico <- muestras_viz |>
  
  # Obtener los datos para cada Par que contiene todos los tratamientos para ese par
  
  filter(!is.na(Par)) |>
  distinct(Par) |>
  arrange(Par) |>
  pull(Par) |>
  map(\(par_actual) {
    
    datos_par <- muestras_viz |>
      filter(Par == par_actual)
    
    nombre_propietario <- datos_par |>
      filter(Tratamiento != "Pines") |>
      pull(Propietario) |>
      unique() |>
      first()
  
    
  # Crear el grafico 
    ggplot(
      datos_par,
      aes(x = Tratamiento, y = Ks_mm_h, fill = Tratamiento)
    ) +
      geom_boxplot(
        colour = "black",
        linewidth = 0.5
      ) +
      facet_wrap(
        ~ Profundidad_cm,
        nrow = 1,
        labeller = labeller(
          Profundidad_cm = c(
            "6" = "0–6 cm",
            "12" = "6–12 cm"
          )
        )
      ) +
      scale_fill_manual(
        values = c(
          "Plantations" = "#4c956c",
          "Degraded" = "#FEFEE3",
          "Pines" = "#457b9d"
        )
      ) +
      scale_y_log10() +
      labs(
        title = paste("Pair", nombre_propietario),
        x = "Land Use",
        y = "Ks (mm/h)"
      ) +
      theme_bw() +
      theme(
        legend.position = "none",
        axis.text.x = element_text(
          angle = 45,
          hjust = 1
        ),
        plot.title = element_text(
          hjust = 0.5,
          face = "bold"
        )
      )
  })

