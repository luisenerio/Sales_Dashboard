# =============================================================================
# PANEL EJECUTIVO SUPERSTORE
# Stack: shiny + bslib (Bootstrap 5, claro) | echarts4r | reactable | dplyr + lubridate
# =============================================================================

library(shiny)
library(bslib)
library(echarts4r)
library(reactable)
library(dplyr)
library(lubridate)
library(readr)
library(scales)
library(htmltools)
library(tidyr)

# =============================================================================
# 1. PALETA "THE ECONOMIST"
# =============================================================================
ECON <- list(
  bg = "#F9F6F0", panel = "#FFFFFF", red = "#E3120B", blue = "#006BA2",
  blue_light = "#A8C8E8", amber = "#F5A623", text = "#121212",
  text_muted = "#5A5A5A", border = "#D9D9D9"
)
CHART_PALETTE <- unname(c(ECON$red, ECON$blue, ECON$blue_light, ECON$amber))

# =============================================================================
# 2. CARGA Y LIMPIEZA DE DATOS
# =============================================================================
DATA_FILE <- if (file.exists("Sample - Superstore.csv")) "Sample - Superstore.csv" else "Sample_-_Superstore.csv"

superstore <- read_csv(DATA_FILE, show_col_types = FALSE, locale = locale(encoding = "Latin1")) %>%
  rename(
    Fecha_Pedido = `Order Date`, Fecha_Envio = `Ship Date`, Segmento = Segment,
    Categoria = Category, Subcategoria = `Sub-Category`, Ventas = Sales,
    Beneficio = Profit, Cantidad = Quantity, Descuento = Discount,
    ID_Pedido = `Order ID`, ID_Cliente = `Customer ID`,
    Nombre_Cliente = `Customer Name`, Nombre_Producto = `Product Name`
  ) %>%
  mutate(
    Fecha_Pedido = mdy(Fecha_Pedido),
    Fecha_Envio  = mdy(Fecha_Envio),
    Ventas = as.numeric(Ventas), Beneficio = as.numeric(Beneficio),
    Cantidad = as.numeric(Cantidad), Descuento = as.numeric(Descuento),
    Clave = format(Fecha_Pedido, "%Y-%m")
  ) %>%
  filter(!is.na(Fecha_Pedido))

FECHA_MAX  <- max(superstore$Fecha_Pedido, na.rm = TRUE)
FECHA_MIN  <- min(superstore$Fecha_Pedido, na.rm = TRUE)
REGIONES   <- sort(unique(superstore$Region))
SEGMENTOS  <- sort(unique(superstore$Segmento))
CATEGORIAS <- sort(unique(superstore$Categoria))
ANIOS_DISP <- sort(unique(year(superstore$Fecha_Pedido)))
MESES_DISP <- setNames(1:12, c("Enero","Febrero","Marzo","Abril","Mayo","Junio",
                               "Julio","Agosto","Septiembre","Octubre","Noviembre","Diciembre"))

# --- Pronóstico precalculado (ver precalcular_pronostico.R) ---
# Si no existe el .rds, la pestaña de pronóstico mostrará un aviso.
PRONOSTICO <- if (file.exists("pronostico.rds")) readRDS("pronostico.rds") else NULL
SEG_FC <- if (!is.null(PRONOSTICO)) sort(unique(PRONOSTICO$Segmento)) else character(0)
REG_FC <- if (!is.null(PRONOSTICO)) sort(unique(PRONOSTICO$Region))   else character(0)

# =============================================================================
# 3. FORMATEO
# =============================================================================
fmt_dinero <- function(x) paste0("$", comma(round(x)))
fmt_pct    <- function(x) paste0(round(x, 1), "%")
fmt_entero <- function(x) comma(round(x))

# =============================================================================
# 4. TEMA Y CSS
# =============================================================================
tema_econ <- bs_theme(
  version = 5, bg = ECON$bg, fg = ECON$text, primary = ECON$red, secondary = ECON$blue,
  base_font = font_collection("Arial", "sans-serif"),
  heading_font = font_collection("Georgia", "serif")
)

css_personalizado <- sprintf("
  body { background-color: %s; color: %s; }
  .app-header { background: %s; border-bottom: 3px solid %s; padding: 14px 24px 12px 24px; }
  .app-header .app-title { font-family: Georgia, serif; font-weight: 700; font-size: 26px; color: %s; margin: 0; }
  .app-header .app-sub { font-family: Arial, sans-serif; font-size: 13px; color: %s; margin: 2px 0 0 0; }
  .app-header .masthead-tag { display: inline-block; background: %s; color: #fff; font-weight: 700; font-size: 11px; letter-spacing: 1px; text-transform: uppercase; padding: 3px 9px; margin-bottom: 6px; }
  .kpi-card { background: %s; border: 1px solid %s; border-left: 4px solid %s; padding: 14px 18px; height: 100%%; }
  .kpi-label { font-size: 12px; text-transform: uppercase; letter-spacing: 0.6px; color: %s; margin-bottom: 6px; }
  .kpi-value { font-family: Georgia, serif; font-size: 30px; font-weight: 700; color: %s; line-height: 1.05; }
  .kpi-sub { font-size: 12px; color: %s; margin-top: 4px; }
  .panel-card { background: %s; border: 1px solid %s; padding: 16px 18px 10px 18px; height: 100%%; }
  .panel-title { font-family: Georgia, serif; font-size: 16px; font-weight: 700; color: %s; margin: 0 0 2px 0; }
  .panel-desc { font-size: 12px; color: %s; margin: 0 0 12px 0; border-bottom: 1px solid %s; padding-bottom: 8px; }
  .filter-title { font-family: Georgia, serif; font-weight: 700; font-size: 15px; color: %s; border-bottom: 2px solid %s; padding-bottom: 6px; margin-bottom: 14px; }
  .nav-tabs .nav-link { font-weight: 700; font-size: 13px; color: %s; border: none; border-bottom: 3px solid transparent; border-radius: 0; }
  .nav-tabs .nav-link.active { color: %s; background: transparent; border-bottom: 3px solid %s; }
  .nav-tabs { border-bottom: 1px solid %s; }
  /* --- Selectores de la pestaña Pronóstico --- */
  .fc-selector { background: %s; border: 1px solid %s; border-left: 4px solid %s; padding: 14px 18px; height: 100%%; overflow: visible; }
  .fc-selector-label { font-family: Georgia, serif; font-weight: 700; font-size: 14px; color: %s; margin-bottom: 8px; }
  /* Evitar que los contenedores recorten el menú desplegable */
  .fc-selector, .fc-selector .shiny-input-container { overflow: visible !important; }
  .selectize-dropdown { z-index: 9999 !important; }
",
                             ECON$bg, ECON$text, ECON$panel, ECON$red, ECON$text, ECON$text_muted, ECON$red,
                             ECON$panel, ECON$border, ECON$red, ECON$text_muted, ECON$text, ECON$text_muted,
                             ECON$panel, ECON$border, ECON$text, ECON$text_muted, ECON$border,
                             ECON$text, ECON$red, ECON$text_muted, ECON$red, ECON$red, ECON$border,
                             ECON$panel, ECON$border, ECON$red, ECON$text
)

tarjeta_kpi <- function(etiqueta, valor_output, sub_output = NULL) {
  div(class = "kpi-card",
      div(class = "kpi-label", etiqueta), div(class = "kpi-value", valor_output),
      if (!is.null(sub_output)) div(class = "kpi-sub", sub_output))
}
tarjeta_panel <- function(titulo, desc, ...) {
  div(class = "panel-card", div(class = "panel-title", titulo), div(class = "panel-desc", desc), ...)
}

# =============================================================================
# 5. UI
# =============================================================================
ui <- page_fluid(
  theme = tema_econ,
  tags$head(tags$style(HTML(css_personalizado))),
  div(class = "app-header",
      span(class = "masthead-tag", "Superstore"),
      h1(class = "app-title", "Panel Ejecutivo de Ventas"),
      p(class = "app-sub", "Rendimiento comercial · ingresos, rentabilidad y clientes")),
  layout_sidebar(
    sidebar = sidebar(
      width = 280, bg = ECON$panel,
      div(class = "filter-title", "Filtros Globales"),
      div(style = "font-size:12px; text-transform:uppercase; letter-spacing:0.5px; color:#5A5A5A; margin-bottom:4px;", "Período"),
      selectInput("f_anio", NULL, choices = ANIOS_DISP, selected = max(ANIOS_DISP)),
      selectInput("f_mes", NULL, choices = MESES_DISP, selected = month(FECHA_MAX)),
      checkboxGroupInput("f_region", "Región", choices = REGIONES, selected = REGIONES),
      checkboxGroupInput("f_segmento", "Segmento", choices = SEGMENTOS, selected = SEGMENTOS),
      checkboxGroupInput("f_categoria", "Categoría", choices = CATEGORIAS, selected = CATEGORIAS),
      hr(),
      actionButton("reset", "Restablecer Filtros", class = "btn btn-outline-secondary btn-sm w-100"),
      div(style = sprintf("font-size:11px;color:%s;margin-top:14px;", ECON$text_muted), textOutput("conteo_filas"))
    ),
    navset_tab(
      nav_panel("Resumen Ejecutivo",
                div(style = "padding-top:16px;"),
                layout_columns(
                  col_widths = c(2, 2, 3, 2, 3),
                  tarjeta_kpi("Ingresos Totales", textOutput("kpi_ingresos", inline = TRUE), uiOutput("kpi_ingresos_sub")),
                  tarjeta_kpi("Beneficio Total", textOutput("kpi_beneficio", inline = TRUE), uiOutput("kpi_beneficio_sub")),
                  tarjeta_kpi("Margen de Benef.", textOutput("kpi_margen", inline = TRUE), uiOutput("kpi_margen_sub")),
                  tarjeta_kpi("Pedidos Totales", textOutput("kpi_pedidos", inline = TRUE), uiOutput("kpi_pedidos_sub")),
                  tarjeta_kpi("Valor Prom. Pedido", textOutput("kpi_vpp", inline = TRUE), uiOutput("kpi_vpp_sub"))
                ),
                div(style = "height:16px;"),
                layout_columns(col_widths = 12,
                               tarjeta_panel("Ingresos y Beneficio — Últimos 12 meses",
                                             "Evolución mensual del periodo seleccionado hacia atrás",
                                             echarts4rOutput("graf_tendencia", height = "340px"))),
                div(style = "height:16px;"),
                layout_columns(col_widths = c(7, 5),
                               tarjeta_panel("Top 10 Subcategorías (Ingresos)", textOutput("desc_subcat", inline = TRUE),
                                             echarts4rOutput("graf_subcat", height = "360px")),
                               tarjeta_panel("Ingresos por Segmento", textOutput("desc_segmento", inline = TRUE),
                                             echarts4rOutput("graf_segmento", height = "360px"))),
                div(style = "height:16px;"),
                layout_columns(col_widths = 12,
                               tarjeta_panel("Composición de Ventas: Categoría → Subcategoría",
                                             textOutput("desc_treemap", inline = TRUE),
                                             echarts4rOutput("graf_treemap", height = "440px"))),
                div(style = "height:24px;")
      ),
      nav_panel("YTD (Acumulado)",
                div(style = "padding-top:16px;"),
                div(style = sprintf("font-size:13px;color:%s;margin-bottom:12px;font-style:italic;", ECON$text_muted),
                    textOutput("ytd_titulo", inline = TRUE)),
                layout_columns(
                  col_widths = c(2, 2, 3, 2, 3),
                  tarjeta_kpi("Ingresos YTD", textOutput("ytd_ingresos", inline = TRUE), uiOutput("ytd_ingresos_sub")),
                  tarjeta_kpi("Beneficio YTD", textOutput("ytd_beneficio", inline = TRUE), uiOutput("ytd_beneficio_sub")),
                  tarjeta_kpi("Margen YTD", textOutput("ytd_margen", inline = TRUE), uiOutput("ytd_margen_sub")),
                  tarjeta_kpi("Pedidos YTD", textOutput("ytd_pedidos", inline = TRUE), uiOutput("ytd_pedidos_sub")),
                  tarjeta_kpi("Valor Prom. Pedido", textOutput("ytd_vpp", inline = TRUE), uiOutput("ytd_vpp_sub"))
                ),
                div(style = "height:16px;"),
                layout_columns(col_widths = 12,
                               tarjeta_panel("Ingresos Acumulados — Año actual vs Año anterior",
                                             "Acumulado mes a mes desde enero hasta el mes seleccionado",
                                             echarts4rOutput("ytd_tendencia", height = "340px"))),
                div(style = "height:16px;"),
                layout_columns(col_widths = c(7, 5),
                               tarjeta_panel("Top 10 Subcategorías YTD (Ingresos)", textOutput("ytd_desc_subcat", inline = TRUE),
                                             echarts4rOutput("ytd_subcat", height = "360px")),
                               tarjeta_panel("Ingresos por Segmento YTD", textOutput("ytd_desc_segmento", inline = TRUE),
                                             echarts4rOutput("ytd_segmento", height = "360px"))),
                div(style = "height:24px;")
      ),
      nav_panel("Clientes y Productos",
                div(style = "padding-top:16px;"),
                div(style = sprintf("font-size:13px;color:%s;margin-bottom:12px;font-style:italic;", ECON$text_muted),
                    textOutput("cli_titulo", inline = TRUE)),
                layout_columns(col_widths = c(3, 3, 3, 3),
                               tarjeta_kpi("Clientes Únicos", textOutput("kpi_clientes", inline = TRUE), uiOutput("kpi_clientes_sub")),
                               tarjeta_kpi("Ingresos / Cliente", textOutput("kpi_ing_cliente", inline = TRUE), uiOutput("kpi_ing_cliente_sub")),
                               tarjeta_kpi("Pedidos / Cliente", textOutput("kpi_ped_cliente", inline = TRUE), uiOutput("kpi_ped_cliente_sub")),
                               tarjeta_kpi("Productos Vendidos", textOutput("kpi_productos", inline = TRUE), uiOutput("kpi_productos_sub"))),
                div(style = "height:16px;"),
                layout_columns(col_widths = c(7, 5),
                               tarjeta_panel("Top 20 Clientes por Ingresos", textOutput("desc_tabla_cli", inline = TRUE),
                                             reactableOutput("tabla_clientes")),
                               tarjeta_panel("Top 10 Productos por Ingresos", textOutput("desc_productos", inline = TRUE),
                                             echarts4rOutput("graf_productos", height = "460px"))),
                div(style = "height:24px;")
      ),
      nav_panel("Pronóstico",
                div(style = "padding-top:16px;"),
                div(style = sprintf("font-size:13px;color:%s;margin-bottom:12px;font-style:italic;", ECON$text_muted),
                    "Pronóstico Prophet a 6 meses · estacionalidad anual aditiva · banda de confianza 80%"),
                layout_columns(col_widths = c(3, 3, 6),
                               div(class = "fc-selector",
                                   div(class = "fc-selector-label", "Segmento"),
                                   selectInput("fc_seg", NULL, choices = SEG_FC, selected = SEG_FC[1], width = "100%")),
                               div(class = "fc-selector",
                                   div(class = "fc-selector-label", "Región"),
                                   selectInput("fc_reg", NULL, choices = REG_FC, selected = REG_FC[1], width = "100%")),
                               tarjeta_kpi("Pronóstico Σ 6 meses", textOutput("fc_total", inline = TRUE),
                                           "Suma de los próximos 6 meses")
                ),
                div(style = "height:16px;"),
                layout_columns(col_widths = 12,
                               tarjeta_panel("Histórico y Pronóstico Mensual",
                                             textOutput("fc_desc", inline = TRUE),
                                             echarts4rOutput("graf_forecast", height = "380px"))),
                div(style = "height:16px;"),
                layout_columns(col_widths = 12,
                               tarjeta_panel("Detalle del Pronóstico (6 meses)", "Valor estimado e intervalo de confianza",
                                             reactableOutput("tabla_forecast"))),
                div(style = "height:24px;")
      ),
      nav_panel("Operativo",
                div(style = "padding-top:16px;"),
                div(style = sprintf("font-size:13px;color:%s;margin-bottom:12px;font-style:italic;", ECON$text_muted),
                    "Vista operativa diaria y comparativo semanal (lunes a domingo)"),
                layout_columns(col_widths = c(4, 8),
                               div(class = "fc-selector",
                                   div(class = "fc-selector-label", "Fecha final"),
                                   dateInput("op_fecha", NULL, value = FECHA_MAX,
                                             min = FECHA_MIN, max = FECHA_MAX,
                                             format = "dd/mm/yyyy", language = "es", width = "100%")),
                               tarjeta_kpi("Ventas Semana Actual", textOutput("op_total", inline = TRUE),
                                           uiOutput("op_total_sub"))
                ),
                div(style = "height:16px;"),
                layout_columns(col_widths = 12,
                               tarjeta_panel("Ventas Diarias", textOutput("op_desc_diario", inline = TRUE),
                                             echarts4rOutput("graf_diario", height = "320px"))),
                div(style = "height:16px;"),
                layout_columns(col_widths = 12,
                               tarjeta_panel("Ingresos por Semana (lunes a domingo)",
                                             "Comparativo de las semanas seleccionadas",
                                             echarts4rOutput("graf_semanal", height = "340px"))),
                div(style = "height:24px;")
      )
    )
  )
)

# =============================================================================
# 6. SERVER
# =============================================================================
server <- function(input, output, session) {
  
  periodo <- reactive({
    anio <- as.integer(input$f_anio); mes <- as.integer(input$f_mes)
    base_fecha <- ymd(paste(anio, mes, "01"))
    list(actual   = base_fecha,
         anterior = base_fecha %m-% months(1),
         anio_ant = base_fecha %m-% years(1))
  })
  
  filtrar_mes <- function(fecha_mes) {
    req(input$f_region, input$f_segmento, input$f_categoria)
    superstore %>%
      filter(year(Fecha_Pedido) == year(fecha_mes),
             month(Fecha_Pedido) == month(fecha_mes),
             Region %in% input$f_region, Segmento %in% input$f_segmento,
             Categoria %in% input$f_categoria)
  }
  filtrado     <- reactive({ filtrar_mes(periodo()$actual) })
  filtrado_ant <- reactive({ filtrar_mes(periodo()$anterior) })
  filtrado_aa  <- reactive({ filtrar_mes(periodo()$anio_ant) })
  
  # Datos de TODO el año seleccionado (para gráficas de subcategoría y segmento)
  filtrado_anio <- reactive({
    req(input$f_region, input$f_segmento, input$f_categoria)
    superstore %>%
      filter(year(Fecha_Pedido) == as.integer(input$f_anio),
             Region %in% input$f_region, Segmento %in% input$f_segmento,
             Categoria %in% input$f_categoria)
  })
  
  # ---- YTD: acumulado desde enero hasta el mes seleccionado ----
  # Año actual (enero..mes_sel) y año anterior (mismo rango)
  ytd_actual <- reactive({
    req(input$f_region, input$f_segmento, input$f_categoria)
    superstore %>%
      filter(year(Fecha_Pedido) == as.integer(input$f_anio),
             month(Fecha_Pedido) <= as.integer(input$f_mes),
             Region %in% input$f_region, Segmento %in% input$f_segmento,
             Categoria %in% input$f_categoria)
  })
  ytd_prev <- reactive({
    req(input$f_region, input$f_segmento, input$f_categoria)
    superstore %>%
      filter(year(Fecha_Pedido) == (as.integer(input$f_anio) - 1),
             month(Fecha_Pedido) <= as.integer(input$f_mes),
             Region %in% input$f_region, Segmento %in% input$f_segmento,
             Categoria %in% input$f_categoria)
  })
  
  observeEvent(input$reset, {
    updateSelectInput(session, "f_anio", selected = max(ANIOS_DISP))
    updateSelectInput(session, "f_mes", selected = month(FECHA_MAX))
    updateCheckboxGroupInput(session, "f_region", selected = REGIONES)
    updateCheckboxGroupInput(session, "f_segmento", selected = SEGMENTOS)
    updateCheckboxGroupInput(session, "f_categoria", selected = CATEGORIAS)
  })
  
  output$conteo_filas <- renderText(paste0(fmt_entero(nrow(filtrado())), " filas seleccionadas"))
  
  # Construye una línea: "valor_comparado  ▲/▼ X.X% etiqueta"
  linea_comp <- function(actual, comparado, etiqueta, formato = "dinero") {
    fmt <- switch(formato,
                  dinero = fmt_dinero,
                  pct    = fmt_pct,
                  entero = fmt_entero,
                  fmt_dinero)
    if (is.na(comparado) || comparado == 0) {
      return(sprintf('<div style="font-size:11px;color:%s;">%s: s/d</div>', ECON$text_muted, etiqueta))
    }
    pct   <- 100 * (actual - comparado) / abs(comparado)
    arrow <- if (pct >= 0) "▲" else "▼"
    color <- if (pct >= 0) ECON$blue else ECON$red
    sprintf(
      '<div style="font-size:11px;color:%s;margin-top:2px;">%s: %s <span style="color:%s;font-weight:600;">%s %.1f%%</span></div>',
      ECON$text_muted, etiqueta, fmt(comparado), color, arrow, abs(pct)
    )
  }
  
  # Arma el bloque de dos comparativos (mes anterior + mismo mes año anterior)
  kpi_sub_doble <- function(val_actual, val_mes_ant, val_anio_ant, formato = "dinero") {
    HTML(paste0(
      linea_comp(val_actual, val_mes_ant,  "Mes ant.", formato),
      linea_comp(val_actual, val_anio_ant, "Año ant.", formato)
    ))
  }
  
  output$kpi_ingresos <- renderText(fmt_dinero(sum(filtrado()$Ventas, na.rm = TRUE)))
  output$kpi_ingresos_sub <- renderUI(
    kpi_sub_doble(sum(filtrado()$Ventas, na.rm = TRUE),
                  sum(filtrado_ant()$Ventas, na.rm = TRUE),
                  sum(filtrado_aa()$Ventas, na.rm = TRUE)))
  
  output$kpi_beneficio <- renderText(fmt_dinero(sum(filtrado()$Beneficio, na.rm = TRUE)))
  output$kpi_beneficio_sub <- renderUI(
    kpi_sub_doble(sum(filtrado()$Beneficio, na.rm = TRUE),
                  sum(filtrado_ant()$Beneficio, na.rm = TRUE),
                  sum(filtrado_aa()$Beneficio, na.rm = TRUE)))
  
  output$kpi_margen <- renderText({
    df <- filtrado(); ing <- sum(df$Ventas, na.rm = TRUE)
    fmt_pct(if (ing > 0) 100 * sum(df$Beneficio, na.rm = TRUE) / ing else 0)
  })
  output$kpi_margen_sub <- renderUI({
    cm <- function(df){ ing <- sum(df$Ventas,na.rm=TRUE); if(ing>0) 100*sum(df$Beneficio,na.rm=TRUE)/ing else 0 }
    kpi_sub_doble(cm(filtrado()), cm(filtrado_ant()), cm(filtrado_aa()), "pct")
  })
  
  output$kpi_pedidos <- renderText(fmt_entero(n_distinct(filtrado()$ID_Pedido)))
  output$kpi_pedidos_sub <- renderUI(
    kpi_sub_doble(n_distinct(filtrado()$ID_Pedido),
                  n_distinct(filtrado_ant()$ID_Pedido),
                  n_distinct(filtrado_aa()$ID_Pedido), "entero"))
  
  output$kpi_vpp <- renderText({
    df <- filtrado(); n <- n_distinct(df$ID_Pedido)
    fmt_dinero(if (n > 0) sum(df$Ventas, na.rm = TRUE) / n else 0)
  })
  output$kpi_vpp_sub <- renderUI({
    vpp <- function(df){ n <- n_distinct(df$ID_Pedido); if(n>0) sum(df$Ventas,na.rm=TRUE)/n else 0 }
    kpi_sub_doble(vpp(filtrado()), vpp(filtrado_ant()), vpp(filtrado_aa()))
  })
  
  # ===========================================================================
  # PESTAÑA YTD (Year-to-Date): acumulado ene..mes_sel vs mismo rango año ant.
  # ===========================================================================
  meses_es <- c("enero","febrero","marzo","abril","mayo","junio",
                "julio","agosto","septiembre","octubre","noviembre","diciembre")
  
  output$ytd_titulo <- renderText({
    m <- as.integer(input$f_mes); a <- as.integer(input$f_anio)
    sprintf("Acumulado de enero a %s: %d vs %d", meses_es[m], a, a - 1)
  })
  
  # Una sola línea de comparación YTD (solo contra año anterior)
  ytd_sub <- function(val_actual, val_prev, formato = "dinero") {
    fmt <- switch(formato, dinero = fmt_dinero, pct = fmt_pct, entero = fmt_entero, fmt_dinero)
    if (is.na(val_prev) || val_prev == 0) {
      return(HTML(sprintf('<div style="font-size:11px;color:%s;">Año ant.: s/d</div>', ECON$text_muted)))
    }
    pct   <- 100 * (val_actual - val_prev) / abs(val_prev)
    arrow <- if (pct >= 0) "▲" else "▼"
    color <- if (pct >= 0) ECON$blue else ECON$red
    HTML(sprintf(
      '<div style="font-size:11px;color:%s;margin-top:2px;">Año ant.: %s <span style="color:%s;font-weight:600;">%s %.1f%%</span></div>',
      ECON$text_muted, fmt(val_prev), color, arrow, abs(pct)
    ))
  }
  
  output$ytd_ingresos <- renderText(fmt_dinero(sum(ytd_actual()$Ventas, na.rm = TRUE)))
  output$ytd_ingresos_sub <- renderUI(
    ytd_sub(sum(ytd_actual()$Ventas, na.rm = TRUE), sum(ytd_prev()$Ventas, na.rm = TRUE)))
  
  output$ytd_beneficio <- renderText(fmt_dinero(sum(ytd_actual()$Beneficio, na.rm = TRUE)))
  output$ytd_beneficio_sub <- renderUI(
    ytd_sub(sum(ytd_actual()$Beneficio, na.rm = TRUE), sum(ytd_prev()$Beneficio, na.rm = TRUE)))
  
  output$ytd_margen <- renderText({
    df <- ytd_actual(); ing <- sum(df$Ventas, na.rm = TRUE)
    fmt_pct(if (ing > 0) 100 * sum(df$Beneficio, na.rm = TRUE) / ing else 0)
  })
  output$ytd_margen_sub <- renderUI({
    cm <- function(df){ ing <- sum(df$Ventas,na.rm=TRUE); if(ing>0) 100*sum(df$Beneficio,na.rm=TRUE)/ing else 0 }
    ytd_sub(cm(ytd_actual()), cm(ytd_prev()), "pct")
  })
  
  output$ytd_pedidos <- renderText(fmt_entero(n_distinct(ytd_actual()$ID_Pedido)))
  output$ytd_pedidos_sub <- renderUI(
    ytd_sub(n_distinct(ytd_actual()$ID_Pedido), n_distinct(ytd_prev()$ID_Pedido), "entero"))
  
  output$ytd_vpp <- renderText({
    df <- ytd_actual(); n <- n_distinct(df$ID_Pedido)
    fmt_dinero(if (n > 0) sum(df$Ventas, na.rm = TRUE) / n else 0)
  })
  output$ytd_vpp_sub <- renderUI({
    vpp <- function(df){ n <- n_distinct(df$ID_Pedido); if(n>0) sum(df$Ventas,na.rm=TRUE)/n else 0 }
    ytd_sub(vpp(ytd_actual()), vpp(ytd_prev()))
  })
  
  # Tendencia YTD: acumulado mes a mes, año actual vs año anterior
  output$ytd_tendencia <- renderEcharts4r({
    req(input$f_anio, input$f_mes, input$f_region, input$f_segmento, input$f_categoria)
    anio_sel <- as.integer(input$f_anio)
    mes_sel  <- as.integer(input$f_mes)
    
    base_dim <- function(anio) {
      superstore %>%
        filter(year(Fecha_Pedido) == anio, month(Fecha_Pedido) <= mes_sel,
               Region %in% input$f_region, Segmento %in% input$f_segmento,
               Categoria %in% input$f_categoria) %>%
        mutate(MesNum = month(Fecha_Pedido)) %>%
        group_by(MesNum) %>%
        summarise(Ingresos = sum(Ventas, na.rm = TRUE), .groups = "drop")
    }
    
    # Acumular mes a mes
    acumular <- function(anio) {
      df <- base_dim(anio)
      todos <- data.frame(MesNum = 1:mes_sel)
      df <- merge(todos, df, by = "MesNum", all.x = TRUE)
      df$Ingresos[is.na(df$Ingresos)] <- 0
      df <- df[order(df$MesNum), ]
      df$Acum <- cumsum(df$Ingresos)
      df
    }
    
    act <- acumular(anio_sel)
    prev <- acumular(anio_sel - 1)
    
    resumen <- data.frame(
      Mes = meses_es[1:mes_sel],
      Actual = act$Acum,
      Anterior = prev$Acum,
      stringsAsFactors = FALSE
    )
    # Mantener orden de meses
    resumen$Mes <- factor(resumen$Mes, levels = meses_es[1:mes_sel])
    
    resumen %>%
      e_charts(Mes) %>%
      e_line(Actual,   name = paste0("YTD ", anio_sel)) %>%
      e_line(Anterior, name = paste0("YTD ", anio_sel - 1)) %>%
      e_color(c("#E3120B", "#A8C8E8")) %>%
      e_tooltip(trigger = "axis") %>%
      e_legend(top = 0) %>%
      e_x_axis(axisLabel = list(rotate = 45)) %>%
      e_grid(left = "12%", right = "6%", bottom = "20%")
  })
  
  output$ytd_desc_subcat <- renderText({
    m <- as.integer(input$f_mes)
    paste0("Acumulado ene–", meses_es[m], " ", input$f_anio)
  })
  output$ytd_desc_segmento <- renderText({
    m <- as.integer(input$f_mes)
    paste0("Acumulado ene–", meses_es[m], " ", input$f_anio)
  })
  
  output$ytd_subcat <- renderEcharts4r({
    ytd_actual() %>%
      group_by(Subcategoria) %>%
      summarise(Ingresos = sum(Ventas, na.rm = TRUE), .groups = "drop") %>%
      arrange(desc(Ingresos)) %>% slice_head(n = 10) %>% arrange(Ingresos) %>%
      e_charts(Subcategoria) %>%
      e_bar(Ingresos, itemStyle = list(color = unname(ECON$red)),
            label = list(show = TRUE, position = "right",
                         formatter = htmlwidgets::JS(
                           "function(p){ var v = Array.isArray(p.value) ? (isNaN(p.value[0]) ? p.value[1] : p.value[0]) : p.value; return '$' + Math.round(v).toLocaleString('en-US'); }"),
                         fontSize = 11, color = "#121212")) %>%
      e_flip_coords() %>% e_legend(show = FALSE) %>%
      e_tooltip(trigger = "item") %>%
      e_grid(left = "22%", right = "14%")
  })
  
  output$ytd_segmento <- renderEcharts4r({
    ytd_actual() %>%
      group_by(Segmento) %>%
      summarise(Ingresos = sum(Ventas, na.rm = TRUE), .groups = "drop") %>%
      e_charts(Segmento) %>%
      e_pie(Ingresos, radius = c("45%", "70%"),
            label = list(show = TRUE, formatter = "{b}: {d}%", fontSize = 12)) %>%
      e_color(CHART_PALETTE) %>%
      e_tooltip(trigger = "item") %>%
      e_legend(bottom = 0)
  })
  
  # ---- GRAFICA DE TENDENCIA (version minima, robusta) ----
  output$graf_tendencia <- renderEcharts4r({
    req(input$f_anio, input$f_mes, input$f_region, input$f_segmento, input$f_categoria)
    
    anio_sel <- as.integer(input$f_anio)
    mes_sel  <- as.integer(input$f_mes)
    mes_final  <- ymd(paste(anio_sel, mes_sel, 1, sep = "-"))
    mes_inicio <- mes_final %m-% months(11)
    meses_clave <- format(seq(mes_inicio, mes_final, by = "month"), "%Y-%m")
    
    agg <- superstore %>%
      filter(Region %in% input$f_region, Segmento %in% input$f_segmento,
             Categoria %in% input$f_categoria, Clave %in% meses_clave) %>%
      group_by(Clave) %>%
      summarise(Ingresos = sum(Ventas, na.rm = TRUE),
                Beneficio = sum(Beneficio, na.rm = TRUE), .groups = "drop")
    
    resumen <- data.frame(Clave = meses_clave, stringsAsFactors = FALSE) %>%
      left_join(agg, by = "Clave")
    resumen$Ingresos[is.na(resumen$Ingresos)]   <- 0
    resumen$Beneficio[is.na(resumen$Beneficio)] <- 0
    
    resumen %>%
      e_charts(Clave) %>%
      e_line(Ingresos, name = "Ingresos") %>%
      e_line(Beneficio, name = "Beneficio") %>%
      e_color(c("#E3120B", "#006BA2")) %>%
      e_tooltip(trigger = "axis") %>%
      e_legend(top = 0) %>%
      e_x_axis(axisLabel = list(rotate = 45)) %>%
      e_grid(left = "12%", right = "6%", bottom = "20%")
  })
  
  output$desc_subcat <- renderText(paste0("Ingresos acumulados del año ", input$f_anio))
  output$desc_segmento <- renderText(paste0("Distribución de ingresos del año ", input$f_anio))
  
  output$graf_subcat <- renderEcharts4r({
    filtrado_anio() %>%
      group_by(Subcategoria) %>%
      summarise(Ingresos = sum(Ventas, na.rm = TRUE), .groups = "drop") %>%
      arrange(desc(Ingresos)) %>% slice_head(n = 10) %>% arrange(Ingresos) %>%
      e_charts(Subcategoria) %>%
      e_bar(Ingresos, itemStyle = list(color = unname(ECON$red)),
            label = list(show = TRUE, position = "right",
                         formatter = htmlwidgets::JS(
                           "function(p){ var v = Array.isArray(p.value) ? (isNaN(p.value[0]) ? p.value[1] : p.value[0]) : p.value; return '$' + Math.round(v).toLocaleString('en-US'); }"),
                         fontSize = 11, color = "#121212")) %>%
      e_flip_coords() %>% e_legend(show = FALSE) %>%
      e_tooltip(trigger = "item") %>%
      e_grid(left = "22%", right = "14%")
  })
  
  output$graf_segmento <- renderEcharts4r({
    filtrado_anio() %>%
      group_by(Segmento) %>%
      summarise(Ingresos = sum(Ventas, na.rm = TRUE), .groups = "drop") %>%
      e_charts(Segmento) %>%
      e_pie(Ingresos, radius = c("45%", "70%"),
            label = list(show = TRUE,
                         formatter = "{b}: {d}%",
                         fontSize = 12)) %>%
      e_color(CHART_PALETTE) %>%
      e_tooltip(trigger = "item") %>%
      e_legend(bottom = 0)
  })
  
  # ---- TREEMAP jerárquico Categoría → Subcategoría ----
  output$desc_treemap <- renderText(
    paste0("Tamaño proporcional a ingresos del año ", input$f_anio, " · clic en una categoría para acercar"))
  
  output$graf_treemap <- renderEcharts4r({
    req(input$f_region, input$f_segmento, input$f_categoria)
    
    df <- filtrado_anio() %>%
      group_by(Categoria, Subcategoria) %>%
      summarise(Ingresos = sum(Ventas, na.rm = TRUE), .groups = "drop") %>%
      filter(Ingresos > 0)
    
    # Guarda: si no hay datos tras filtrar, no intentar dibujar (evita render silencioso roto)
    if (nrow(df) == 0) return(NULL)
    
    cats   <- sort(unique(df$Categoria))
    paleta <- CHART_PALETTE
    
    # Tibble jerárquico: nivel 1 = categorías, columna children con sub-tibbles
    arbol <- tibble(
      name = cats,
      itemStyle = tibble(color = paleta[seq_along(cats)]),
      children = lapply(cats, function(ct) {
        hijos <- df %>% filter(Categoria == ct)
        tibble(name = hijos$Subcategoria, value = round(hijos$Ingresos))
      })
    )
    
    arbol %>%
      e_charts() %>%
      e_treemap(
        label = list(show = TRUE),
        upperLabel = list(show = TRUE, height = 24, color = "#fff", fontWeight = "bold"),
        levels = list(
          list(itemStyle = list(borderColor = "#fff", borderWidth = 3, gapWidth = 3)),
          list(colorSaturation = c(0.35, 0.7),
               itemStyle = list(borderColor = "#fff", borderWidth = 1, gapWidth = 1))
        )
      ) %>%
      e_tooltip(
        formatter = htmlwidgets::JS(
          "function(p){ return p.name + '<br/>$' + (p.value ? Math.round(p.value).toLocaleString('en-US') : ''); }")
      )
  })
  output$cli_titulo <- renderText({
    m <- as.integer(input$f_mes); a <- as.integer(input$f_anio)
    sprintf("Acumulado YTD de enero a %s: %d vs %d", meses_es[m], a, a - 1)
  })
  
  output$kpi_clientes <- renderText(fmt_entero(n_distinct(ytd_actual()$ID_Cliente)))
  output$kpi_clientes_sub <- renderUI(
    ytd_sub(n_distinct(ytd_actual()$ID_Cliente), n_distinct(ytd_prev()$ID_Cliente), "entero"))
  
  output$kpi_productos <- renderText(fmt_entero(n_distinct(ytd_actual()$Nombre_Producto)))
  output$kpi_productos_sub <- renderUI(
    ytd_sub(n_distinct(ytd_actual()$Nombre_Producto), n_distinct(ytd_prev()$Nombre_Producto), "entero"))
  
  output$kpi_ing_cliente <- renderText({
    df <- ytd_actual(); n <- n_distinct(df$ID_Cliente)
    fmt_dinero(if (n > 0) sum(df$Ventas, na.rm = TRUE) / n else 0)
  })
  output$kpi_ing_cliente_sub <- renderUI({
    ipc <- function(df){ n <- n_distinct(df$ID_Cliente); if(n>0) sum(df$Ventas,na.rm=TRUE)/n else 0 }
    ytd_sub(ipc(ytd_actual()), ipc(ytd_prev()))
  })
  
  output$kpi_ped_cliente <- renderText({
    df <- ytd_actual(); n <- n_distinct(df$ID_Cliente)
    round(if (n > 0) n_distinct(df$ID_Pedido) / n else 0, 1)
  })
  output$kpi_ped_cliente_sub <- renderUI({
    ppc <- function(df){ n <- n_distinct(df$ID_Cliente); if(n>0) n_distinct(df$ID_Pedido)/n else 0 }
    ytd_sub(ppc(ytd_actual()), ppc(ytd_prev()), "entero")
  })
  
  output$desc_tabla_cli <- renderText({
    m <- as.integer(input$f_mes)
    paste0("Acumulado ene–", meses_es[m], " ", input$f_anio)
  })
  output$desc_productos <- renderText({
    m <- as.integer(input$f_mes)
    paste0("Acumulado ene–", meses_es[m], " ", input$f_anio)
  })
  
  output$tabla_clientes <- renderReactable({
    tbl <- ytd_actual() %>%
      group_by(Nombre_Cliente, Segmento) %>%
      summarise(Pedidos = n_distinct(ID_Pedido), Ingresos = sum(Ventas, na.rm = TRUE),
                Beneficio = sum(Beneficio, na.rm = TRUE), .groups = "drop") %>%
      mutate(Margen = ifelse(Ingresos > 0, 100 * Beneficio / Ingresos, 0)) %>%
      arrange(desc(Ingresos)) %>% slice_head(n = 20)
    reactable(tbl, defaultPageSize = 10, highlight = TRUE, compact = TRUE,
              defaultSorted = list(Ingresos = "desc"),
              theme = reactableTheme(
                headerStyle = list(fontFamily = "Arial", fontSize = "12px", textTransform = "uppercase",
                                   letterSpacing = "0.5px", color = ECON$text_muted, borderBottom = paste0("2px solid ", ECON$red)),
                borderColor = ECON$border),
              columns = list(
                Nombre_Cliente = colDef(name = "Cliente", minWidth = 160),
                Segmento = colDef(minWidth = 100),
                Pedidos = colDef(align = "right", maxWidth = 90),
                Ingresos = colDef(align = "right", cell = function(v) fmt_dinero(v), style = list(fontWeight = 600)),
                Beneficio = colDef(align = "right", cell = function(v) fmt_dinero(v),
                                   style = function(v) list(color = if (v < 0) ECON$red else ECON$text)),
                Margen = colDef(name = "Margen %", align = "right", cell = function(v) fmt_pct(v),
                                style = function(v) list(color = if (v < 0) ECON$red else ECON$blue))
              ))
  })
  
  output$graf_productos <- renderEcharts4r({
    ytd_actual() %>%
      group_by(Nombre_Producto) %>%
      summarise(Ingresos = sum(Ventas, na.rm = TRUE), .groups = "drop") %>%
      arrange(desc(Ingresos)) %>% slice_head(n = 10) %>%
      mutate(Producto = ifelse(nchar(Nombre_Producto) > 38,
                               paste0(substr(Nombre_Producto, 1, 38), "…"), Nombre_Producto)) %>%
      arrange(Ingresos) %>%
      e_charts(Producto) %>%
      e_bar(Ingresos, itemStyle = list(color = unname(ECON$blue))) %>%
      e_flip_coords() %>% e_legend(show = FALSE) %>%
      e_tooltip(trigger = "item") %>%
      e_grid(left = "40%", right = "8%")
  })
  
  # ===========================================================================
  # PESTAÑA PRONÓSTICO (consume pronostico.rds precalculado)
  # ===========================================================================
  # Serie filtrada según los selectores de esta pestaña
  fc_serie <- reactive({
    req(PRONOSTICO, input$fc_seg, input$fc_reg)
    PRONOSTICO %>%
      filter(Segmento == input$fc_seg, Region == input$fc_reg) %>%
      arrange(ds)
  })
  
  output$fc_desc <- renderText({
    if (is.null(PRONOSTICO)) return("Falta pronostico.rds — córrelo con precalcular_pronostico.R")
    paste0(input$fc_seg, " · ", input$fc_reg, " — línea sólida: histórico, punteada: pronóstico")
  })
  
  output$fc_total <- renderText({
    if (is.null(PRONOSTICO)) return("s/d")
    df <- fc_serie() %>% filter(tipo == "Pronóstico")
    fmt_dinero(sum(df$valor, na.rm = TRUE))
  })
  
  output$graf_forecast <- renderEcharts4r({
    req(PRONOSTICO)
    df <- fc_serie() %>% mutate(Mes = format(ds, "%Y-%m"))
    
    # Separar histórico y pronóstico en columnas distintas para distinto estilo
    df2 <- df %>%
      mutate(
        Historico  = ifelse(tipo == "Histórico",  valor, NA_real_),
        Pronostico = ifelse(tipo == "Pronóstico", valor, NA_real_),
        Banda_inf  = ifelse(tipo == "Pronóstico", lower, NA_real_),
        Banda_rango = ifelse(tipo == "Pronóstico", upper - lower, NA_real_)
      )
    # Conectar la línea: el último punto histórico también arranca el pronóstico
    idx_ultimo_hist <- max(which(df2$tipo == "Histórico"))
    if (is.finite(idx_ultimo_hist)) df2$Pronostico[idx_ultimo_hist] <- df2$Historico[idx_ultimo_hist]
    
    df2 %>%
      e_charts(Mes) %>%
      # Banda de confianza: área apilada (inf transparente + grosor del intervalo)
      e_area(Banda_inf, name = "inf", stack = "banda",
             areaStyle = list(opacity = 0), lineStyle = list(opacity = 0),
             symbol = "none", legend = FALSE) %>%
      e_area(Banda_rango, name = "Intervalo 80%", stack = "banda",
             areaStyle = list(color = "#E3120B", opacity = 0.12),
             lineStyle = list(opacity = 0), symbol = "none") %>%
      e_line(Historico,  name = "Histórico", connectNulls = FALSE,
             lineStyle = list(width = 2), itemStyle = list(color = "#006BA2")) %>%
      e_line(Pronostico, name = "Pronóstico", connectNulls = FALSE,
             lineStyle = list(width = 2, type = "dashed"), itemStyle = list(color = "#E3120B")) %>%
      e_tooltip(trigger = "axis") %>%
      e_legend(top = 0) %>%
      e_x_axis(axisLabel = list(rotate = 45)) %>%
      e_grid(left = "12%", right = "6%", bottom = "20%")
  })
  
  output$tabla_forecast <- renderReactable({
    req(PRONOSTICO)
    tbl <- fc_serie() %>%
      filter(tipo == "Pronóstico") %>%
      transmute(
        Mes = format(ds, "%Y-%m"),
        Estimado = valor,
        Min = lower,
        Max = upper
      )
    reactable(tbl, compact = TRUE, highlight = TRUE, defaultPageSize = 6,
              theme = reactableTheme(
                headerStyle = list(fontFamily = "Arial", fontSize = "12px", textTransform = "uppercase",
                                   letterSpacing = "0.5px", color = ECON$text_muted, borderBottom = paste0("2px solid ", ECON$red)),
                borderColor = ECON$border),
              columns = list(
                Mes      = colDef(minWidth = 100),
                Estimado = colDef(align = "right", cell = function(v) fmt_dinero(v), style = list(fontWeight = 600)),
                Min      = colDef(name = "Límite inf.", align = "right", cell = function(v) fmt_dinero(v),
                                  style = list(color = ECON$text_muted)),
                Max      = colDef(name = "Límite sup.", align = "right", cell = function(v) fmt_dinero(v),
                                  style = list(color = ECON$text_muted))
              ))
  })
  
  # ===========================================================================
  # PESTAÑA OPERATIVO: ventas diarias + comparativo semanal (lun-dom)
  # ===========================================================================
  dias_es <- c("Lun","Mar","Mié","Jue","Vie","Sáb","Dom")
  
  # Rango de 12 semanas según fecha final
  op_rango <- reactive({
    req(input$op_fecha)
    fecha_fin <- as.Date(input$op_fecha)
    n         <- 12L
    dow       <- as.integer(format(fecha_fin, "%u"))   # 1=lunes .. 7=domingo
    lunes_fin <- fecha_fin - (dow - 1)
    lunes_ini <- lunes_fin - (7 * (n - 1))
    domingo_fin <- lunes_fin + 6
    list(ini = lunes_ini, dom = domingo_fin, lunes_fin = lunes_fin, n = n)
  })
  
  # Datos base del período, respetando filtros globales de dimensión
  op_datos <- reactive({
    req(input$f_region, input$f_segmento, input$f_categoria)
    r <- op_rango()
    superstore %>%
      filter(Fecha_Pedido >= r$ini, Fecha_Pedido <= r$dom,
             Region %in% input$f_region, Segmento %in% input$f_segmento,
             Categoria %in% input$f_categoria)
  })
  
  output$op_desc_diario <- renderText({
    r <- op_rango()
    paste0("Del ", format(r$ini, "%d/%m/%Y"), " al ", format(r$dom, "%d/%m/%Y"),
           " · días sin ventas se muestran en cero")
  })
  
  # Ventas de la semana actual (la que contiene la fecha final) y la anterior
  op_semana_kpi <- reactive({
    req(input$f_region, input$f_segmento, input$f_categoria)
    r <- op_rango()
    lunes_act <- r$lunes_fin
    lunes_ant <- r$lunes_fin - 7
    
    ventas_sem <- function(lunes) {
      domingo <- lunes + 6
      superstore %>%
        filter(Fecha_Pedido >= lunes, Fecha_Pedido <= domingo,
               Region %in% input$f_region, Segmento %in% input$f_segmento,
               Categoria %in% input$f_categoria) %>%
        summarise(v = sum(Ventas, na.rm = TRUE)) %>% pull(v)
    }
    list(actual = ventas_sem(lunes_act), anterior = ventas_sem(lunes_ant),
         lunes_act = lunes_act)
  })
  
  output$op_total <- renderText(fmt_dinero(op_semana_kpi()$actual))
  output$op_total_sub <- renderUI({
    k <- op_semana_kpi()
    domingo_act <- k$lunes_act + 6
    etiqueta_sem <- paste0(format(k$lunes_act, "%d/%m"), "–", format(domingo_act, "%d/%m"))
    if (is.na(k$anterior) || k$anterior == 0) {
      return(HTML(sprintf('<div style="font-size:11px;color:%s;">Semana %s · sin dato previo</div>',
                          ECON$text_muted, etiqueta_sem)))
    }
    pct   <- 100 * (k$actual - k$anterior) / abs(k$anterior)
    arrow <- if (pct >= 0) "▲" else "▼"
    color <- if (pct >= 0) ECON$blue else ECON$red
    HTML(sprintf(
      '<div style="font-size:11px;color:%s;">Semana %s</div><div style="font-size:11px;color:%s;margin-top:2px;">Sem. anterior: %s <span style="color:%s;font-weight:600;">%s %.1f%%</span></div>',
      ECON$text_muted, etiqueta_sem, ECON$text_muted, fmt_dinero(k$anterior), color, arrow, abs(pct)
    ))
  })
  
  # --- Gráfica de ventas diarias ---
  output$graf_diario <- renderEcharts4r({
    req(nrow(op_datos()) >= 0)
    r <- op_rango()
    dias_seq <- seq(r$ini, r$dom, by = "day")
    
    agg <- op_datos() %>%
      mutate(Dia = as.Date(Fecha_Pedido)) %>%
      group_by(Dia) %>%
      summarise(Ventas = sum(Ventas, na.rm = TRUE), .groups = "drop")
    
    serie <- data.frame(Dia = dias_seq) %>%
      left_join(agg, by = "Dia")
    serie$Ventas[is.na(serie$Ventas)] <- 0
    serie$Fecha <- format(serie$Dia, "%d/%m")
    
    serie %>%
      e_charts(Fecha) %>%
      e_line(Ventas, name = "Ventas diarias", showSymbol = FALSE,
             lineStyle = list(width = 2), itemStyle = list(color = unname(ECON$blue))) %>%
      e_tooltip(trigger = "axis") %>%
      e_legend(show = FALSE) %>%
      e_x_axis(axisLabel = list(rotate = 45, fontSize = 9)) %>%
      e_grid(left = "12%", right = "4%", bottom = "18%")
  })
  
  # --- Gráfica de barras: ingresos por semana ---
  output$graf_semanal <- renderEcharts4r({
    req(nrow(op_datos()) >= 0)
    r <- op_rango()
    
    # Lunes de cada transacción
    agg <- op_datos() %>%
      mutate(
        dow   = as.integer(format(Fecha_Pedido, "%u")),
        lunes = as.Date(Fecha_Pedido) - (dow - 1)
      ) %>%
      group_by(lunes) %>%
      summarise(Ingresos = sum(Ventas, na.rm = TRUE), .groups = "drop")
    
    # Grid completo de semanas (rellena con 0 las semanas sin ventas)
    lunes_seq <- seq(r$ini, r$lunes_fin, by = "week")
    semanal <- data.frame(lunes = lunes_seq) %>%
      left_join(agg, by = "lunes")
    semanal$Ingresos[is.na(semanal$Ingresos)] <- 0
    semanal <- semanal[order(semanal$lunes), ]
    
    # Etiqueta relativa: -(n-1) .. 0 (Actual)
    k <- nrow(semanal)
    rel <- seq(-(k - 1), 0)
    semanal$Etiqueta <- ifelse(rel == 0, "Actual", paste0("Sem ", rel))
    # Mantener orden cronológico en el eje
    semanal$Etiqueta <- factor(semanal$Etiqueta, levels = semanal$Etiqueta)
    
    semanal %>%
      e_charts(Etiqueta) %>%
      e_bar(Ingresos, name = "Ingresos semanales",
            itemStyle = list(color = unname(ECON$red)),
            label = list(show = TRUE, position = "top",
                         formatter = htmlwidgets::JS(
                           "function(p){ var v = Array.isArray(p.value) ? (isNaN(p.value[1]) ? p.value[0] : p.value[1]) : p.value; return '$' + Math.round(v).toLocaleString('en-US'); }"),
                         fontSize = 10, color = "#121212")) %>%
      e_tooltip(trigger = "axis") %>%
      e_legend(show = FALSE) %>%
      e_x_axis(axisLabel = list(rotate = 45)) %>%
      e_grid(left = "12%", right = "4%", bottom = "20%")
  })
}

shinyApp(ui, server)