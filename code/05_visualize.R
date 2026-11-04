
# libraries ---------------------------------------------------------------

if (!require("pacman")) install.packages("pacman")
pacman::p_load(
  tidyverse,
  patchwork,
  ggpubr)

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

# boxplot_structure -------------------------------------------------------

my_comparisons <- list(
  c("Plantations", "Degraded"),
  c("Plantations", "Pines"),
  c("Degraded", "Pines")
)

boxplots <- function(escala = "log") {
  
  boxplot_estructura <- muestras_viz |>
    filter(!is.na(Par)) |>
    distinct(Par) |>
    arrange(Par) |>
    pull(Par) |>
    map(\(par_actual) {
      
      datos_par <- muestras_viz |>
        filter(Par == par_actual)
      
      nombre <- datos_par |>
        filter(Tratamiento != "Pines") |>
        pull(Propietario) |>
        first()
      
      p <- ggplot(datos_par,
                  aes(
                    x = Tratamiento, 
                    y = Ks_mm_h, 
                    fill = Tratamiento)) +
        geom_boxplot(
          colour = "black", 
          linewidth = 0.5) +
        facet_wrap(~ Profundidad_cm, 
                   nrow = 1,
                   scales = "free_y",
                   labeller = labeller(
                     Profundidad_cm = c(
                       "6" = "0 – 6 cm",
                       "12" = "6 – 12 cm"))) +
        
        stat_compare_means(
          comparisons = my_comparisons,
          method.args = list(exact = FALSE),
          p.adjust.method = "holm"
        ) +
        stat_compare_means(
          method = "kruskal.test",
          label.y = max(datos_par$Ks_mm_h, na.rm = TRUE) * 1.5
        ) +
      
        scale_fill_manual(
          values = c(
          "Plantations" = "#4c956c",
          "Degraded" = "#FEFEE3",
          "Pines" = "#457b9d"
        )) +
        labs(
          title = nombre, 
          x = NULL, 
          y = "Ks (mm/h)") +
        theme_bw() + 
        theme(
          text = element_text(size = 23),
          plot.title = element_text(size = 24),
          plot.subtitle = element_text(size = 22),
          axis.title = element_text(size = 22),
          axis.text = element_text(size = 20),
          strip.text = element_text(size = 21), 
          legend.position = "none",
          axis.text.x = element_text(
            angle = 45,
            hjust = 1
          )) +
        theme(legend.position = "none") 
      
      if (escala == "log") p <- p + scale_y_log10()
      
      p
    })
  
  wrap_plots(boxplot_estructura, nrow = 2, ncol = 3) +
    plot_annotation(
      subtitle = "Comparación por uso de suelo y profundidad",
      theme = theme(
        plot.title = element_text(size = 30, face = "bold"),
        plot.subtitle = element_text(size = 25)
      ))
}


# plot_boxplots -----------------------------------------------------------

# Escala lograrítmica

boxplots("log") + 
  plot_annotation(title = "Conductividad Hidráulica Saturada (Ks) - Escala Logarítmica")


# Escala lograrítmica

boxplots("lineal") + 
  plot_annotation(title = "Conductividad Hidráulica Saturada (Ks) - Escala Linela")



# boxplots_by_treatment ---------------------------------------------------


muestras_filtradas <- muestras_filtradas |> 
  mutate(
    Tratamiento = fct_relevel(Tratamiento, 
                              "Degraded",
                              "Plantations",
                              "Pines") 
  )


ggboxplot(
  muestras_filtradas,
  x = "Tratamiento", 
  y = "Ks_mm_h_mediana"
) +
  stat_compare_means()



ggplot(
  muestras_filtradas,
  aes(
    x = Tratamiento,
    y = Ks_mm_h_mediana,
    fill = Tratamiento
  )
) +
  geom_boxplot(
    staplewidth = 0.2,
    colour = "black",
    linewidth = 0.5
  ) +
  
  scale_fill_manual(
    values = c(
      "Plantations" = "#4c956c",
      "Degraded" = "#FEFEE3",
      "Pines" = "#457b9d"
    )) +
  
  scale_x_discrete(drop = FALSE) +
  scale_y_continuous(
    expand = expansion(mult = c(0.02, 0.12))
  ) +
  #scale_y_log10() +
  facet_wrap(
    ~ Profundidad_cm,
    nrow = 1,
    labeller = labeller(
      Profundidad_cm = c("6" = "0 – 6 cm", "12" = "6 – 12 cm"))) +
  labs(
    x = "Land Use",
    y = "Ks (mm/h)",
    title = "Saturated hydraulic conductivity by land use",
    subtitle = "Site-level medians by soil depth"
  ) +
  theme_bw() +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold"),
    axis.text.x = element_text(
      angle = 45,
      hjust = 1
    ))



