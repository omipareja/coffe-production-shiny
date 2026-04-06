# ─────────────────────────────────────────────────────────────────────────────
# global.R - Carga de datos y funciones auxiliares
# Dashboard: Producción de Café en Colombia
# ─────────────────────────────────────────────────────────────────────────────

library(shiny)
library(shinydashboard)
library(plotly)
library(tidyverse)
library(janitor)
library(DT)
library(flextable)
library(dplyr)
library(stringr)

# ── Paleta de colores compartida ─────────────────────────────────────────────
PALETA <- c(
  "#2C7BB6", "#D7191C", "#1A9641", "#FDAE61", "#ABD9E9", "#762A83",
  "#F46D43", "#74ADD1", "#A6D96A", "#D9EF8B", "#FEE08B", "#9970AB"
)

# ── Carga y limpieza de datos ────────────────────────────────────────────────
data <- read.csv("./datos.csv") %>%
  clean_names() %>%
  mutate(
    cat_produccion = case_when(
      produccion < 1600                      ~ "Bajo",
      produccion >= 1600 & produccion < 5200 ~ "Medio",
      produccion >= 5200                     ~ "Alto"
    ),
    cat_rendimiento = case_when(
      rendimiento < 1.0                       ~ "Bajo",
      rendimiento >= 1.0 & rendimiento < 2.16 ~ "Medio",
      rendimiento >= 2.16                    ~ "Alto"
    ),
    region = case_when(
      departamento %in% c("CALDAS", "QUINDIO", "RISARALDA") ~ "Eje Cafetero",
      departamento %in% c("ANTIOQUIA", "CUNDINAMARCA", "BOYACA", "HUILA", "NARIÑO", "NORTE DE SANTANDER", "SANTANDER", "TOLIMA") ~ "Andina",
      departamento %in% c("BOLIVAR", "CESAR", "CORDOBA", "LA GUAJIRA", "MAGDALENA", "SUCRE") ~ "Caribe",
      departamento %in% c("CAUCA", "CHOCO", "VALLE DEL CAUCA") ~ "Pacífica",
      departamento %in% c("ARAUCA", "CASANARE", "META") ~ "Orinoquía",
      departamento %in% c("CAQUETA", "GUAVIARE", "PUTUMAYO") ~ "Amazonía",
      TRUE ~ "Sin clasificar"
    )
  )

# ── Estilo base para flextable ───────────────────────────────────────────────
ft_estilo <- function(ft) {
  ft %>%
    theme_booktabs() %>%
    bold(part = "header") %>%
    bg(part = "header", bg = "#2C7BB6") %>%
    color(part = "header", color = "white") %>%
    fontsize(size = 11, part = "all") %>%
    align(align = "center", part = "all") %>%
    autofit()
}

# ── Tema visual para ggplot2 ────────────────────────────────────────────────
tema_base <- function(angulo_x = 0) {
  theme_minimal(base_size = 13) +
    theme(
      plot.title       = element_text(face = "bold", hjust = 0.5, margin = margin(b = 4)),
      plot.subtitle    = element_text(hjust = 0.5, color = "gray50", margin = margin(b = 10)),
      legend.position  = "top",
      panel.grid.minor = element_blank(),
      plot.margin      = margin(10, 10, 10, 10),
      axis.text.x      = element_text(angle = angulo_x, hjust = if (angulo_x > 0) 1 else 0.5)
    )
}

# ── Tabla de frecuencias ─────────────────────────────────────────────────────
freq_tabla <- function(df, columna) {
  fa <- table(df[[columna]])
  fr <- round(prop.table(fa) * 100, 1)
  data.frame(
    Categoría          = names(fa),
    `Frec. Absoluta`   = as.numeric(fa),
    `Frec. Relativa %` = as.numeric(fr),
    `Frec. Acumulada`  = cumsum(as.numeric(fa)),
    `Frec. Rel. Ac. %` = cumsum(as.numeric(fr)),
    check.names = FALSE
  )
}

# ── Gráfico de barras (ggplot2) ─────────────────────────────────────────────
grafico_barras <- function(df, columna, titulo = NULL) {
  datos  <- freq_tabla(df, columna)
  titulo <- titulo %||% paste("Distribución de", columna)

  ggplot(datos, aes(x = reorder(Categoría, -`Frec. Absoluta`), y = `Frec. Absoluta`)) +
    geom_col(fill = PALETA[1], color = "white", width = 0.7) +
    geom_text(
      aes(label = paste0(`Frec. Absoluta`, "\n(", `Frec. Relativa %`, "%)")),
      vjust = -0.3, size = 3.2, color = "gray25"
    ) +
    labs(title = titulo, subtitle = "Colombia", x = NULL, y = "Frecuencia absoluta") +
    tema_base(angulo_x = 40) +
    theme(panel.grid.major.x = element_blank())
}

# ── Gráfico de dona (ggplot2) ───────────────────────────────────────────────
grafico_dona <- function(df, grupo_var, titulo, subtitulo = "Colombia") {
  datos <- df %>%
    group_by(.data[[grupo_var]]) %>%
    summarise(total = sum(produccion, na.rm = TRUE), .groups = "drop") %>%
    mutate(
      pct        = round(total / sum(total) * 100, 1),
      etiqueta   = paste0(pct, "%"),
      pos        = cumsum(total) - total / 2
    )

  ggplot(datos, aes(x = 2, y = total, fill = .data[[grupo_var]])) +
    geom_bar(stat = "identity", width = 1, color = "white") +
    geom_text(aes(y = pos, label = etiqueta), x = 2.5, color = "black", fontface = "bold", size = 3.8) +
    coord_polar(theta = "y") +
    xlim(0.5, 2.5) +
    scale_fill_manual(values = PALETA) +
    labs(title = titulo, subtitle = subtitulo, fill = str_to_title(grupo_var)) +
    tema_base() +
    theme(legend.position = "right")
}

# ── Gráfico de líneas por grupo (ggplot2) ───────────────────────────────────
grafico_linea_grupo <- function(df, x_var, grupo_var, titulo, x_label, y_label, legend_label, top_n = NULL) {
  datos <- df %>% count(.data[[x_var]], .data[[grupo_var]])

  if (!is.null(top_n)) {
    top_cats <- datos %>%
      group_by(.data[[x_var]]) %>%
      summarise(total = sum(n), .groups = "drop") %>%
      slice_max(total, n = top_n) %>%
      pull(.data[[x_var]])
    datos <- datos %>% filter(.data[[x_var]] %in% top_cats)
  }

  ggplot(datos, aes(
    x     = .data[[x_var]],
    y     = n,
    color = .data[[grupo_var]],
    group = .data[[grupo_var]]
  )) +
    geom_line(linewidth = 1.2) +
    geom_point(size = 4) +
    scale_color_manual(values = PALETA[1:3]) +
    labs(
      title    = titulo,
      subtitle = "Colombia",
      x        = x_label,
      y        = y_label,
      color    = legend_label
    ) +
    tema_base(angulo_x = 40)
}

# ── Gráfico de barras agrupadas (ggplot2) ───────────────────────────────────
grafico_barras_agrupadas <- function(df, x_var, grupo_var, titulo, x_label, y_label, legend_label) {
  datos <- df %>%
    pivot_longer(cols = c(area_cosechada, area_sembrada), names_to = "variable", values_to = "valor")

  ggplot(datos, aes(x = .data[[x_var]], y = valor, fill = variable)) +
    geom_col(position = "dodge") +
    geom_text(
      aes(label = format(round(valor, 1), big.mark = ",")),
      position = position_dodge(width = 0.9),
      vjust    = -0.5,
      size     = 3,
      fontface = "bold"
    ) +
    scale_fill_manual(values = c("area_cosechada" = PALETA[1], "area_sembrada" = PALETA[3]), labels = c("Área Cosechada", "Área Sembrada")) +
    labs(title = titulo, x = x_label, y = y_label, fill = legend_label) +
    tema_base(angulo_x = 45)
}

# ── Gráfico de barras simple (ggplot2) ─────────────────────────────────────
grafico_barras_simple <- function(df, x_var, y_var, titulo, x_label, y_label) {
  ggplot(df, aes(x = .data[[x_var]], y = .data[[y_var]], fill = .data[[x_var]])) +
    geom_col() +
    scale_fill_manual(values = PALETA) +
    labs(title = titulo, x = x_label, y = y_label) +
    tema_base(angulo_x = 45) +
    theme(legend.position = "none")
}

# ── Boxplot (ggplot2) ────────────────────────────────────────────────────────
grafico_boxplot <- function(df, x_var, y_var, titulo, x_label, y_label, subtitulo = NULL) {
  ggplot(df, aes(x = .data[[x_var]], y = .data[[y_var]], fill = .data[[x_var]])) +
    geom_boxplot(alpha = 0.7, outlier.color = "red", outlier.shape = 16, outlier.size = 2) +
    stat_summary(fun = mean, geom = "point", shape = 23, size = 3, fill = "white") +
    scale_fill_manual(values = PALETA) +
    labs(title = titulo, subtitle = subtitulo, x = x_label, y = y_label, fill = x_label) +
    tema_base(angulo_x = 45) +
    theme(legend.position = "none")
}

# ── Histograma (ggplot2) ───────────────────────────────────────────────────
grafico_histograma <- function(df, var, titulo, x_label, binwidth = 500) {
  ggplot(df, aes(x = .data[[var]])) +
    geom_histogram(binwidth = binwidth, fill = PALETA[1], color = "white") +
    labs(title = titulo, x = x_label, y = "Frecuencia") +
    tema_base()
}

# ── Densidad kernel (ggplot2) ─────────────────────────────────────────────
grafico_densidad <- function(df, var, titulo, x_label) {
  ggplot(df, aes(x = .data[[var]])) +
    geom_density(fill = PALETA[1], alpha = 0.5) +
    labs(title = titulo, x = x_label, y = "Densidad") +
    tema_base()
}

# ── ECDF (ggplot2) ─────────────────────────────────────────────────────────
grafico_ecdf <- function(df, var, titulo, x_label) {
  ggplot(df, aes(x = .data[[var]])) +
    stat_ecdf(geom = "step", color = PALETA[1], linewidth = 1.2) +
    labs(title = titulo, x = x_label, y = "Proporción acumulada") +
    tema_base()
}

# ── Tabla summary (DT datatable) ───────────────────────────────────────────
tabla_summary_dt <- function(df, grupo_var, valor_var) {
  df %>%
    group_by(.data[[grupo_var]]) %>%
    summarise(
      Min      = min(.data[[valor_var]], na.rm = TRUE),
      Q1       = quantile(.data[[valor_var]], 0.25),
      Mediana  = median(.data[[valor_var]]),
      Q3       = quantile(.data[[valor_var]], 0.75),
      Max      = max(.data[[valor_var]], na.rm = TRUE),
      Media    = round(mean(.data[[valor_var]], na.rm = TRUE), 2),
      Total    = sum(.data[[valor_var]], na.rm = TRUE),
      IQR      = IQR(.data[[valor_var]]),
      Desv_std = round(sd(.data[[valor_var]], na.rm = TRUE), 2),
      CV       = round((sd(.data[[valor_var]], na.rm = TRUE) / mean(.data[[valor_var]], na.rm = TRUE)) * 100, 2),
      .groups  = "drop"
    ) %>%
    arrange(desc(Total)) %>%
    datatable(
      options = list(pageLength = 10, dom = "tip"),
      rownames = FALSE
    )
}

# ── Tabla cruzada (DT datatable) ────────────────────────────────────────────
tabla_cruzada_dt <- function(df, var1, var2, titulo = NULL) {
  tabla <- df %>%
    count(.data[[var1]], .data[[var2]]) %>%
    pivot_wider(names_from = .data[[var2]], values_from = n) %>%
    rename(Region = 1)

  datatable(tabla, options = list(pageLength = 10, dom = "tip"), rownames = FALSE)
}

# ── Tabla IC (DT datatable) ─────────────────────────────────────────────────
tabla_ic_dt <- function(df) {
  ic <- df %>%
    group_by(region) %>%
    summarise(
      n      = n(),
      Media  = round(mean(produccion, na.rm = TRUE), 2),
      SD     = round(sd(produccion, na.rm = TRUE), 2),
      Error  = round(qt(0.975, df = n - 1) * (SD / sqrt(n)), 2),
      IC_inf = round(Media - Error, 2),
      IC_sup = round(Media + Error, 2),
      .groups = "drop"
    )

  datatable(ic, options = list(pageLength = 10, dom = "tip"), rownames = FALSE,
            colnames = c("Región", "n", "Media", "SD", "Error Est.", "IC Inferior", "IC Superior"))
}

# ── Datos Eje Cafetero ──────────────────────────────────────────────────────
datos_eje <- data %>%
  filter(region == "Eje Cafetero") %>%
  group_by(municipio) %>%
  summarise(
    area_cosechada = sum(area_cosechada, na.rm = TRUE),
    area_sembrada  = sum(area_sembrada, na.rm = TRUE),
    .groups        = "drop"
  ) %>%
  head(10)

# ── Resumen general para KPI ─────────────────────────────────────────────────
resumen_kpi <- list(
  total_produccion = sum(data$produccion, na.rm = TRUE),
  num_regiones     = n_distinct(data$region),
  prom_rendimiento = mean(data$rendimiento, na.rm = TRUE),
  num_registros    = nrow(data)
)
