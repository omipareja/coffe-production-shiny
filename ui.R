# ─────────────────────────────────────────────────────────────────────────────
# ui.R - Interfaz de usuario
# Dashboard: Producción de Café en Colombia
# ─────────────────────────────────────────────────────────────────────────────

library(shiny)
library(shinydashboard)
library(DT)

ui <- dashboardPage(
  skin = "blue",

  dashboardHeader(
    title = "Producción de Café en Colombia",
    titleWidth = 300
  ),

  dashboardSidebar(
    width = 250,
    sidebarMenu(
      menuItem("Inicio", tabName = "inicio", icon = icon("home"), selected = TRUE),
      menuItem("Análisis", tabName = "analisis", icon = icon("chart-bar")),
      menuItem("Eje Cafetero", tabName = "eje", icon = icon("map-marker-alt")),
      menuItem("Estadístico", tabName = "estadistico", icon = icon("calculator"))
    )
  ),

  dashboardBody(
    tags$head(
      tags$link(rel = "stylesheet", type = "text/css", href = "custom.css")
    ),

    tabItems(
      tabItem(tabName = "inicio",
        fluidRow(
          valueBox(
            value  = format(round(resumen_kpi$total_produccion / 1e6, 1), decimal.mark = ","),
            subtitle = "Millones de kg - Producción Total",
            icon    = icon("coffee"),
            width   = 3,
            color   = "aqua"
          ),
          valueBox(
            value  = resumen_kpi$num_regiones,
            subtitle = "Regiones Productoras",
            icon    = icon("map"),
            width   = 3,
            color   = "green"
          ),
          valueBox(
            value  = format(round(resumen_kpi$prom_rendimiento, 2), decimal.mark = ","),
            subtitle = "kg/Ha - Rendimiento Promedio",
            icon    = icon("tachometer-alt"),
            width   = 3,
            color   = "yellow"
          ),
          valueBox(
            value  = format(resumen_kpi$num_registros, big.mark = ","),
            subtitle = "Registros en la Base de Datos",
            icon    = icon("database"),
            width   = 3,
            color   = "red"
          )
        ),

        fluidRow(
          box(
            title = "Participación por Región",
            status = "primary",
            solidHeader = FALSE,
            width = 8,
            plotOutput("dona_inicio", height = "450px")
          ),
          box(
            title = "Regiones",
            status = "primary",
            width = 4,
            background = "light-blue",
            tableOutput("tabla_region_inicio")
          )
        )
      ),

      tabItem(tabName = "analisis",
        fluidRow(
          box(
            title = "Distribución por Región",
            status = "primary",
            solidHeader = FALSE,
            width = 6,
            plotOutput("barras_region", height = "350px")
          ),
          box(
            title = "Distribución por Categoría de Producción",
            status = "info",
            solidHeader = FALSE,
            width = 6,
            plotOutput("barras_produccion", height = "350px")
          )
        ),

        fluidRow(
          box(
            title = "Distribución por Categoría de Rendimiento",
            status = "info",
            solidHeader = FALSE,
            width = 6,
            plotOutput("barras_rendimiento", height = "350px")
          ),
          box(
            title = "Producción por Categoría y Región (2024)",
            status = "primary",
            solidHeader = FALSE,
            width = 6,
            plotOutput("linea_region_prod", height = "350px")
          )
        ),

        fluidRow(
          box(
            title = "Tabla Cruzada: Producción por Región",
            status = "primary",
            solidHeader = FALSE,
            width = 12,
            DT::dataTableOutput("tabla_cruzada")
          )
        )
      ),

      tabItem(tabName = "eje",
        fluidRow(
          box(
            title = "Área Sembrada vs Cosechada - Top 10 Municipios",
            status = "primary",
            solidHeader = FALSE,
            width = 12,
            plotOutput("barras_eje", height = "450px")
          )
        ),

        fluidRow(
          box(
            title = "Rendimiento Promedio por Región (2020)",
            status = "info",
            solidHeader = FALSE,
            width = 12,
            plotOutput("barras_rendimiento_region", height = "350px")
          )
        )
      ),

      tabItem(tabName = "estadistico",
        fluidRow(
          box(
            title = "Distribución de Producción por Región (Boxplot)",
            status = "primary",
            solidHeader = FALSE,
            width = 12,
            plotOutput("boxplot_region", height = "400px")
          )
        ),

        fluidRow(
          box(
            title = "Histograma de Producción",
            status = "info",
            solidHeader = FALSE,
            width = 4,
            plotOutput("histograma", height = "300px")
          ),
          box(
            title = "Densidad Kernel",
            status = "info",
            solidHeader = FALSE,
            width = 4,
            plotOutput("densidad", height = "300px")
          ),
          box(
            title = "Función de Distribución Empírica (ECDF)",
            status = "info",
            solidHeader = FALSE,
            width = 4,
            plotOutput("ecdf", height = "300px")
          )
        ),

        fluidRow(
          box(
            title = "Medidas Descriptivas por Región",
            status = "primary",
            solidHeader = FALSE,
            width = 12,
            DT::dataTableOutput("tabla_summary")
          )
        ),

        fluidRow(
          box(
            title = "Intervalos de Confianza al 95% por Región",
            status = "primary",
            solidHeader = FALSE,
            width = 12,
            DT::dataTableOutput("tabla_ic")
          )
        ),

        fluidRow(
          box(
            title = "Prueba de Normalidad - Shapiro-Wilk",
            status = "warning",
            solidHeader = FALSE,
            width = 6,
            htmlOutput("shapiro_resultado")
          ),
          box(
            title = "Interpretación",
            status = "warning",
            solidHeader = FALSE,
            width = 6,
            htmlOutput("shapiro_interpretacion")
          )
        )
      )
    )
  )
)
