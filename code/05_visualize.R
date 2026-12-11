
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
    Par = case_when(  # Añadir cada plantacion de pino a un plot del proyecto para comparar
      Propietario == "Bosque Pino Monjas" ~ 1,
      Propietario == "Bosque Pino Simon" ~ 2,
      Propietario == "Bosque Pino Epitafio Batata" ~ 3,
      Propietario == "Bosque Pino Peñon" ~ 4,
      Propietario == "Bosque Pino Pedro" ~ 5,
      Propietario == "Bosque Pino Escuela" ~ 6,
      TRUE ~ Par
    )
  )

my_comparisons <- list(
  c("Plantations", "Degraded"),
  c("Plantations", "Pines"),
  c("Degraded", "Pines")
)



# boxplot_function_by_sites_treatment_and_depth_vs_Ks ---------------------


boxplots <- function(escala = "log") {
  
  y_label <- if (escala == "log") {  # Definir una etiqueta para el eje Y dependiendo de la escala
    "Ks (mm/h) - Log Scale"
  } else {
    "Ks (mm/h) - Linear Scale"
  }
  
  
  boxplot <- muestras_viz |> 
    distinct(Par) |>  # Imprimir el código numérico de cada sitio
    arrange(Par) |>  # Ordenar los números de mayor a menor
    pull(Par) |>  # Obtener un vector con los números ordenados
    map(\(Par_actual) {  # Aplicar una función anónima con argumento Par_actual
      
      ### DATA 
      datos_pareados <- muestras_viz |> 
        filter(Par == Par_actual)  # Filtrar por número de Par actual
      
      ### MAPPING 
      plot <- ggplot(  # Crear el ggplot: Tratamiento vs Ks (mm/h)
        datos_pareados,
        aes(
          x = Tratamiento,
          y = Ks_mm_h,
          fill = Tratamiento
        )
      ) +
        
        ### LAYERS 
        geom_boxplot() +  # Crear el objeto boxplot
        
        ### SCALES
        scale_fill_manual( # Pintar los boxplots con los siguientes colores 
          values = c(
            "D"  = "#FEFEE3",
            "PT" = "#4c956c",
            "NG" = "#B9A7D8",
            "PP" = "#457b9d"
          )
        ) +
        
        labs( # Añadir los ejes a los gráficos 
          x = NULL,
          y = y_label
        ) +
        
        ### FACETS 
        facet_wrap( # Dividir el boxplot por profundidad uno junto al otro
          ~ Profundidad_cm,
          nrow = 1,
          labeller = labeller( # Cambiar el título de profundidades de cada subplot 
            Profundidad_cm = c(
              "6" = "0 – 6 cm",
              "12" = "6 – 12 cm"
            )
          )
        ) +
        
        ### THEME 
        theme_bw() +  # Aplicar el tema blanco y negro 
        theme(
          legend.position = "none",  # Quitar la leyenda de los gráficos
            axis.text.x = element_text(size = 14),  # Grupos en eje X
            axis.text.y = element_text(size = 14),  # Valores eje Y
            axis.title.x = element_text(size = 16), # Título eje X
            axis.title.y = element_text(size = 16), # Título eje Y
            strip.text = element_text(size = 16)   # Facets (0–6 cm, 6–12 cm)
        )
      
      if (escala == "log") {  # Cambiar la escala del gráficos 
        plot <- plot + scale_y_log10()
      }
      
      plot 
      
    })
  
  wrap_plots(  # Dibujar los gráficos en 3 filas y 2 columnas
    boxplot, 
    nrow = 3,
    ncol = 2
  ) +
    
    theme(  # Separar las columnas 
      plot.margin = margin(
        t = 10,
        r = 30,
        b = 10,
        l = 60
      )
    ) +
    
    plot_annotation(  # Colocar una anotación en la parte superior izquierda 
      tag_levels = "A"
    )
  
}


# plot_boxplots -----------------------------------------------------------

log <- boxplots("log")  # Plotear en escala logaritmica 
linear <- boxplots("linear")  # Plotear en escala lineal


# export_plots ------------------------------------------------------------

# Escala logarítima
ggsave(
  filename = "img/plot_boxplot_by_sites_treatment_and_depth_vs_Ks_scale_log10.png", 
  plot     = log,                             
  width    = 16,                            
  height   = 9,                             
  dpi      = 300                             
)

# Escala lineal
ggsave(
  filename = "img/plot_boxplot_by_sites_treatment_and_depth_vs_Ks_scale_linear.png", 
  plot     = linear,                             
  width    = 16,                            
  height   = 9,                             
  dpi      = 300                             
)



# boxplots_by_treatment ---------------------------------------------------

ggboxplot(
  muestras_filtradas,
  x = "Tratamiento", 
  y = "Ks_mm_h_mediana"
) +
  stat_compare_means()


segmentos <- data.frame(
  Profundidad_cm = c(6, 12, 12),
  x = c(2, 1, 2),
  xend = c(3, 3, 3),
  y = c(1500, 900, 1500),
  yend = c(1500, 900, 1500),
  label = c("**", "*", "*"),
  y_text = c(1700, 1100, 1700)
)


plotcito <- ggplot(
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
  
  scale_fill_manual( # Pintar los boxplots con los siguientes colores 
    values = c(
      "D"  = "#FEFEE3",
      "PT" = "#4c956c",
      "PP" = "#457b9d"
    )
  )  +
  
  scale_y_log10() +
  facet_wrap(
    ~ Profundidad_cm,
    nrow = 1,
    labeller = labeller(
      Profundidad_cm = c(
        "6" = "0 – 6 cm", 
        "12" = "6 – 12 cm"))) +
  
  geom_segment(
    data = segmentos,
    aes(
      x = x,
      xend = xend,
      y = y,
      yend = yend
    ),
    inherit.aes = FALSE
  ) +
  
  geom_text(
    data = segmentos,
    aes(
      x = (x + xend) / 2,
      y = y_text,
      label = label
    ),
    inherit.aes = FALSE,
    size = 8
  ) +
  
  labs(
    x = NULL,
    y = "Ks (mm/h) - Log Scale",
    title = NULL,
    subtitle = NULL
  ) +
  theme_bw() +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold"),
      axis.text.x = element_text(size = 14),  # Grupos en eje X
      axis.text.y = element_text(size = 14),  # Valores eje Y
      axis.title.x = element_text(size = 16), # Título eje X
      axis.title.y = element_text(size = 16), # Título eje Y
      strip.text = element_text(size = 16)   # Facets (0–6 cm, 6–12 cm)
    )

plotcito


ggsave(
  filename = "img/plot_boxplot_treatment_and_depth_vs_Ks_scale_log.png", 
  plot     = plotcito,                             
  width    = 16,                            
  height   = 9,                             
  dpi      = 300                             
)


