# ─────────────────────────────────────────────────────────────────────────────
# server.R - Lógica del servidor
# Dashboard: Producción de Café en Colombia
# ─────────────────────────────────────────────────────────────────────────────

library(shiny)

server <- function(input, output) {

  output$dona_inicio <- renderPlot({
    grafico_dona(data, "region", "Participación por Región")
  })

  output$tabla_region_inicio <- renderTable({
    freq_tabla(data, "region")
  }, striped = TRUE, hover = TRUE, bordered = TRUE)

  output$barras_region <- renderPlot({
    grafico_barras(data, "region", "Distribución por Región")
  })

  output$barras_produccion <- renderPlot({
    grafico_barras(data, "cat_produccion", "Distribución por Categoría de Producción")
  })

  output$barras_rendimiento <- renderPlot({
    grafico_barras(data, "cat_rendimiento", "Distribución por Rendimiento")
  })

  output$linea_region_prod <- renderPlot({
    datos_2024 <- data %>% filter(ano == 2024)
    grafico_linea_grupo(
      df           = datos_2024,
      x_var        = "region",
      grupo_var    = "cat_produccion",
      titulo       = "Producción por Región y Categoría (2024)",
      x_label      = "Región",
      y_label      = "Número de cosechas",
      legend_label = "Categoría"
    )
  })

  output$tabla_cruzada <- DT::renderDataTable({
    data_2024 <- data %>% filter(ano == 2024)
    tabla_cruzada_dt(data_2024, "region", "cat_produccion")
  })

  output$barras_eje <- renderPlot({
    grafico_barras_agrupadas(
      df           = datos_eje,
      x_var        = "municipio",
      grupo_var    = "variable",
      titulo       = "Área Cosechada vs Sembrada por Municipio",
      x_label      = "Municipio",
      y_label      = "Área (Ha)",
      legend_label = "Variable"
    )
  })

  output$barras_rendimiento_region <- renderPlot({
    datos_rend <- data %>%
      filter(ano == 2020) %>%
      group_by(region) %>%
      summarise(promedio_rendimiento = mean(rendimiento, na.rm = TRUE), .groups = "drop")

    grafico_barras_simple(
      df       = datos_rend,
      x_var    = "region",
      y_var    = "promedio_rendimiento",
      titulo   = "Rendimiento Promedio por Región (2020)",
      x_label  = "Región",
      y_label  = "Rendimiento (kg/Ha)"
    )
  })

  output$boxplot_region <- renderPlot({
    grafico_boxplot(
      df         = data,
      x_var      = "region",
      y_var      = "produccion",
      titulo     = "Distribución de Producción por Región",
      x_label    = "Región",
      y_label    = "Producción",
      subtitulo  = "El diamante blanco representa la media"
    )
  })

  output$histograma <- renderPlot({
    grafico_histograma(
      df        = data %>% filter(produccion > 0),
      var       = "produccion",
      titulo    = "Distribución de la Producción",
      x_label   = "Producción (kg)",
      binwidth  = 500
    )
  })

  output$densidad <- renderPlot({
    grafico_densidad(
      df      = data %>% filter(produccion > 0),
      var     = "produccion",
      titulo  = "Densidad de la Producción",
      x_label = "Producción (kg)"
    )
  })

  output$ecdf <- renderPlot({
    grafico_ecdf(
      df      = data %>% filter(produccion > 0),
      var     = "produccion",
      titulo  = "Función de Distribución Empírica (ECDF)",
      x_label = "Producción (kg)"
    )
  })

  output$tabla_summary <- DT::renderDataTable({
    tabla_summary_dt(data, "region", "produccion")
  })

  output$tabla_ic <- DT::renderDataTable({
    tabla_ic_dt(data)
  })

  set.seed(5)
  muestra <- sample(data$produccion, 5000)
  shapiro_test <- shapiro.test(muestra)
  p_value <- shapiro_test$p.value

  output$shapiro_resultado <- renderUI({
    tagList(
      p(strong("Variable:"), "Producción"),
      p(strong("Muestra:"), "5,000 observaciones"),
      p(strong("Estadístico W:"), round(shapiro_test$statistic, 4)),
      p(strong("p-value:"), format.pval(p_value, digits = 4)),
      hr(),
      p(strong("Conclusión:"), if(p_value <= 0.05) {
        span("Los datos NO siguen una distribución normal (α = 0.05)", style = "color: red; font-weight: bold;")
      } else {
        span("Los datos siguen una distribución normal (α = 0.05)", style = "color: green; font-weight: bold;")
      })
    )
  })

  output$shapiro_interpretacion <- renderUI({
    tagList(
      p("La prueba de Shapiro-Wilk evalúa si una muestra proviene de una distribución normal."),
      p("Con un p-value de ", strong(format.pval(p_value, digits = 4)), ", ",
        if(p_value <= 0.05) {
          span("se rechaza la hipótesis nula.", style = "color: red;")
        } else {
          span("no se rechaza la hipótesis nula.", style = "color: green;")
        }),
      p("Esto significa que la variable producción ",
        if(p_value <= 0.05) {
          span("NO tiene una distribución normal.", style = "font-weight: bold;")
        } else {
          span("tiene una distribución normal.", style = "font-weight: bold;")
        }),
      hr(),
      p(strong("Nota:"), "Para análisis paramétricos, considerar transformaciones o pruebas no paramétricas.")
    )
  })
}
