# =============================================================================
# SUPERSTORE EXECUTIVE DASHBOARD
# Stack: shiny + bslib (Bootstrap 5, light) | echarts4r | reactable | dplyr + lubridate
# Estética: paleta editorial "The Economist"
# Archivo único: app.R
# =============================================================================

# ---- 0. Librerías ----------------------------------------------------------
library(shiny)
library(bslib)        # tema Bootstrap 5
library(echarts4r)    # TODOS los gráficos
library(reactable)    # tablas
library(dplyr)        # transformaciones
library(lubridate)    # manejo de fechas
library(readr)        # lectura rápida del CSV
library(scales)       # formateo de números/moneda
library(htmltools)    # helpers de HTML para reactable / KPIs

# =============================================================================
# 1. PALETA "THE ECONOMIST" ---------------------------------------------------
#    Centralizamos los colores para reutilizarlos en CSS y en los gráficos.
# =============================================================================
ECON <- list(
  bg          = "#F9F6F0",  # off-white cálido (fondo general)
  panel       = "#FFFFFF",  # fondo de tarjetas/paneles
  red         = "#E3120B",  # rojo The Economist (accent / primario)
  blue        = "#006BA2",  # azul acero (secundario)
  blue_light  = "#A8C8E8",  # azul claro
  amber       = "#F5A623",  # ámbar
  text        = "#121212",  # texto principal
  text_muted  = "#5A5A5A",  # texto secundario / labels
  border      = "#D9D9D9"   # líneas divisoras y bordes
)

# Secuencia de color para series de gráficos (orden solicitado)
CHART_PALETTE <- c(ECON$red, ECON$blue, ECON$blue_light, ECON$amber)

# =============================================================================
# 2. CARGA Y LIMPIEZA DE DATOS ------------------------------------------------
#    CSV separado por comas; fechas en formato m/d/yyyy.
#    Ajusta el nombre del archivo si lo renombras a "Sample_-_Superstore.csv".
# =============================================================================
DATA_FILE <- if (file.exists("Sample - Superstore.csv")) {
  "Sample - Superstore.csv"
} else {
  "Sample_-_Superstore.csv"
}

superstore <- read_csv(
  DATA_FILE,
  show_col_types = FALSE,
  locale = locale(encoding = "Latin1")   # robusto frente a caracteres no-UTF8
) %>%
  # Normalizamos las fechas (m/d/yyyy -> Date)
  mutate(
    `Order Date` = mdy(`Order Date`),
    `Ship Date`  = mdy(`Ship Date`),
    OrderMonth   = floor_date(`Order Date`, "month")
  ) %>%
  # Nos aseguramos de tipos numéricos correctos
  mutate(
    Sales    = as.numeric(Sales),
    Profit   = as.numeric(Profit),
    Quantity = as.numeric(Quantity),
    Discount = as.numeric(Discount)
  ) %>%
  filter(!is.na(`Order Date`))

# Rangos / niveles para poblar los filtros del sidebar
DATE_MIN     <- min(superstore$`Order Date`, na.rm = TRUE)
DATE_MAX     <- max(superstore$`Order Date`, na.rm = TRUE)
REGIONS      <- sort(unique(superstore$Region))
SEGMENTS     <- sort(unique(superstore$Segment))
CATEGORIES   <- sort(unique(superstore$Category))

# =============================================================================
# 3. HELPERS DE FORMATEO ------------------------------------------------------
# =============================================================================
fmt_money <- function(x) paste0("$", comma(round(x), accuracy = 1))
fmt_money_k <- function(x) {
  # Formato compacto para ejes ($1.2M / $345K)
  ifelse(abs(x) >= 1e6, paste0("$", round(x / 1e6, 1), "M"),
    ifelse(abs(x) >= 1e3, paste0("$", round(x / 1e3, 0), "K"),
      paste0("$", round(x))))
}
fmt_pct   <- function(x) paste0(round(x, 1), "%")
fmt_int   <- function(x) comma(round(x))

# =============================================================================
# 4. TEMA bslib (Bootstrap 5, claro) -----------------------------------------
# =============================================================================
econ_theme <- bs_theme(
  version       = 5,
  bg            = ECON$bg,
  fg            = ECON$text,
  primary       = ECON$red,
  secondary     = ECON$blue,
  base_font     = font_collection(font_google("Arial", local = FALSE), "Arial", "sans-serif"),
  heading_font  = font_collection("Georgia", "serif"),
  "border-color" = ECON$border
)

# =============================================================================
# 5. CSS PERSONALIZADO --------------------------------------------------------
#    Estilo editorial: limpio, alta densidad, sin sombras pesadas ni gradientes.
# =============================================================================
custom_css <- sprintf("
  body { background-color: %s; color: %s; }

  /* ---- Cabecera tipo masthead ---- */
  .app-header {
    background: %s;
    border-bottom: 3px solid %s;
    padding: 14px 24px 12px 24px;
    margin-bottom: 0;
  }
  .app-header .app-title {
    font-family: Georgia, serif;
    font-weight: 700;
    font-size: 26px;
    color: %s;
    margin: 0;
    letter-spacing: -0.3px;
  }
  .app-header .app-sub {
    font-family: Arial, sans-serif;
    font-size: 13px;
    color: %s;
    margin: 2px 0 0 0;
  }
  .app-header .masthead-tag {
    display: inline-block;
    background: %s;
    color: #fff;
    font-family: Arial, sans-serif;
    font-weight: 700;
    font-size: 11px;
    letter-spacing: 1px;
    text-transform: uppercase;
    padding: 3px 9px;
    margin-bottom: 6px;
  }

  /* ---- Tarjetas KPI: borde izquierdo rojo, sin sombra pesada ---- */
  .kpi-card {
    background: %s;
    border: 1px solid %s;
    border-left: 4px solid %s;
    padding: 14px 18px;
    height: 100%%;
  }
  .kpi-label {
    font-family: Arial, sans-serif;
    font-size: 12px;
    text-transform: uppercase;
    letter-spacing: 0.6px;
    color: %s;
    margin-bottom: 6px;
  }
  .kpi-value {
    font-family: Georgia, serif;
    font-size: 30px;
    font-weight: 700;
    color: %s;
    line-height: 1.05;
  }
  .kpi-sub {
    font-family: Arial, sans-serif;
    font-size: 12px;
    color: %s;
    margin-top: 4px;
  }

  /* ---- Paneles de gráficos ---- */
  .panel-card {
    background: %s;
    border: 1px solid %s;
    padding: 16px 18px 10px 18px;
    height: 100%%;
  }
  .panel-title {
    font-family: Georgia, serif;
    font-size: 16px;
    font-weight: 700;
    color: %s;
    margin: 0 0 2px 0;
  }
  .panel-desc {
    font-family: Arial, sans-serif;
    font-size: 12px;
    color: %s;
    margin: 0 0 12px 0;
    border-bottom: 1px solid %s;
    padding-bottom: 8px;
  }

  /* ---- Sidebar de filtros ---- */
  .filter-title {
    font-family: Georgia, serif;
    font-weight: 700;
    font-size: 15px;
    color: %s;
    border-bottom: 2px solid %s;
    padding-bottom: 6px;
    margin-bottom: 14px;
  }

  /* ---- Nav tabs estilo editorial ---- */
  .nav-tabs .nav-link {
    font-family: Arial, sans-serif;
    font-weight: 700;
    font-size: 13px;
    color: %s;
    border: none;
    border-bottom: 3px solid transparent;
    border-radius: 0;
  }
  .nav-tabs .nav-link.active {
    color: %s;
    background: transparent;
    border-bottom: 3px solid %s;
  }
  .nav-tabs { border-bottom: 1px solid %s; }

  /* Reactable: tipografía editorial */
  .ReactTable, .rt-table { font-family: Arial, sans-serif; font-size: 13px; }
",
  ECON$bg, ECON$text,
  ECON$panel, ECON$red, ECON$text, ECON$text_muted, ECON$red,           # header
  ECON$panel, ECON$border, ECON$red, ECON$text_muted, ECON$text, ECON$text_muted, # kpi
  ECON$panel, ECON$border, ECON$text, ECON$text_muted, ECON$border,     # panel-card
  ECON$text, ECON$red,                                                  # filter title
  ECON$text_muted, ECON$red, ECON$red, ECON$border                      # nav tabs
)

# =============================================================================
# 6. FUNCIONES DE UI REUTILIZABLES -------------------------------------------
# =============================================================================
# Tarjeta KPI
kpi_card <- function(label, value_output, sub_output = NULL) {
  div(class = "kpi-card",
    div(class = "kpi-label", label),
    div(class = "kpi-value", value_output),
    if (!is.null(sub_output)) div(class = "kpi-sub", sub_output)
  )
}

# Panel con título + descripción + gráfico
panel_card <- function(title, desc, ...) {
  div(class = "panel-card",
    div(class = "panel-title", title),
    div(class = "panel-desc", desc),
    ...
  )
}

# =============================================================================
# 7. UI -----------------------------------------------------------------------
# =============================================================================
ui <- page_fluid(
  theme = econ_theme,
  tags$head(tags$style(HTML(custom_css))),

  # ---- Masthead ----
  div(class = "app-header",
    span(class = "masthead-tag", "Superstore"),
    h1(class = "app-title", "Executive Sales Dashboard"),
    p(class = "app-sub", "Rendimiento comercial · ingresos, rentabilidad y clientes")
  ),

  # ---- Layout: sidebar de filtros + contenido ----
  layout_sidebar(
    sidebar = sidebar(
      width = 280,
      bg = ECON$panel,
      div(class = "filter-title", "Filtros globales"),

      # Filtro por rango de fechas (Order Date)
      dateRangeInput(
        "f_dates", "Rango de fechas (Order Date)",
        start = DATE_MIN, end = DATE_MAX,
        min = DATE_MIN, max = DATE_MAX,
        format = "M d, yyyy", separator = " – "
      ),

      # Multiselect: Region
      selectInput("f_region", "Region", choices = REGIONS,
                  selected = REGIONS, multiple = TRUE),

      # Multiselect: Segment
      selectInput("f_segment", "Segment", choices = SEGMENTS,
                  selected = SEGMENTS, multiple = TRUE),

      # Multiselect: Category
      selectInput("f_category", "Category", choices = CATEGORIES,
                  selected = CATEGORIES, multiple = TRUE),

      hr(style = sprintf("border-color:%s;", ECON$border)),
      actionButton("reset", "Restablecer filtros",
                   class = "btn btn-outline-secondary btn-sm w-100"),
      div(style = sprintf("font-size:11px;color:%s;margin-top:14px;", ECON$text_muted),
          textOutput("row_count"))
    ),

    # ---- Pestañas ----
    navset_tab(
      # =====================================================================
      # TAB 1 — EXECUTIVE OVERVIEW
      # =====================================================================
      nav_panel(
        "Executive Overview",
        div(style = "padding-top:16px;"),

        # KPI cards (5)
        layout_columns(
          col_widths = c(2, 2, 3, 2, 3),
          kpi_card("Total Revenue", textOutput("kpi_revenue", inline = TRUE)),
          kpi_card("Total Profit",  textOutput("kpi_profit", inline = TRUE)),
          kpi_card("Profit Margin", textOutput("kpi_margin", inline = TRUE),
                   "Profit / Revenue"),
          kpi_card("Total Orders",  textOutput("kpi_orders", inline = TRUE),
                   "Order IDs únicos"),
          kpi_card("Avg Order Value", textOutput("kpi_aov", inline = TRUE),
                   "Revenue / Order")
        ),

        div(style = "height:16px;"),

        # Línea: Revenue & Profit mensual
        layout_columns(
          col_widths = 12,
          panel_card("Revenue y Profit mensual",
                     "Evolución de ingresos y beneficio por mes",
                     echarts4rOutput("chart_trend", height = "320px"))
        ),

        div(style = "height:16px;"),

        # Barras horizontales Top 10 Sub-Cat + Donut por Segment
        layout_columns(
          col_widths = c(7, 5),
          panel_card("Top 10 Sub-Categories por Revenue",
                     "Ingresos acumulados por sub-categoría",
                     echarts4rOutput("chart_subcat", height = "360px")),
          panel_card("Revenue por Segment",
                     "Distribución de ingresos por segmento de cliente",
                     echarts4rOutput("chart_segment", height = "360px"))
        ),
        div(style = "height:24px;")
      ),

      # =====================================================================
      # TAB 2 — REGIONAL & CATEGORY PERFORMANCE
      # =====================================================================
      nav_panel(
        "Regional & Category",
        div(style = "padding-top:16px;"),

        layout_columns(
          col_widths = c(5, 7),
          panel_card("Profit por Region × Category",
                     "Mapa de calor de beneficio",
                     echarts4rOutput("chart_heatmap", height = "340px")),
          panel_card("Sales por Region y Category",
                     "Barras apiladas de ventas",
                     echarts4rOutput("chart_stacked", height = "340px"))
        ),

        div(style = "height:16px;"),

        layout_columns(
          col_widths = 12,
          panel_card("Discount vs Profit por orden",
                     "Dispersión coloreada por categoría — relación entre descuento y rentabilidad",
                     echarts4rOutput("chart_scatter", height = "380px"))
        ),
        div(style = "height:24px;")
      ),

      # =====================================================================
      # TAB 3 — CUSTOMER & PRODUCT INTELLIGENCE
      # =====================================================================
      nav_panel(
        "Customer & Product",
        div(style = "padding-top:16px;"),

        # KPI de clientes únicos
        layout_columns(
          col_widths = c(3, 3, 3, 3),
          kpi_card("Clientes únicos", textOutput("kpi_customers", inline = TRUE)),
          kpi_card("Revenue / Cliente", textOutput("kpi_rev_per_cust", inline = TRUE),
                   "Promedio"),
          kpi_card("Órdenes / Cliente", textOutput("kpi_ord_per_cust", inline = TRUE),
                   "Promedio"),
          kpi_card("Productos vendidos", textOutput("kpi_products", inline = TRUE),
                   "Productos únicos")
        ),

        div(style = "height:16px;"),

        layout_columns(
          col_widths = c(7, 5),
          panel_card("Top 20 clientes por Revenue",
                     "Ranking de clientes con mayor facturación",
                     reactableOutput("table_customers")),
          panel_card("Top 10 productos por Revenue",
                     "Productos con mayor facturación",
                     echarts4rOutput("chart_products", height = "460px"))
        ),
        div(style = "height:24px;")
      )
    )
  )
)

# =============================================================================
# 8. SERVER -------------------------------------------------------------------
# =============================================================================
server <- function(input, output, session) {

  # ---- 8.1 Dataset reactivo filtrado ----------------------------------------
  # Aplica los 4 filtros globales a TODAS las pestañas.
  filtered <- reactive({
    df <- superstore
    if (!is.null(input$f_dates)) {
      df <- df %>% filter(`Order Date` >= input$f_dates[1],
                          `Order Date` <= input$f_dates[2])
    }
    if (length(input$f_region) > 0)   df <- df %>% filter(Region   %in% input$f_region)
    if (length(input$f_segment) > 0)  df <- df %>% filter(Segment  %in% input$f_segment)
    if (length(input$f_category) > 0) df <- df %>% filter(Category %in% input$f_category)
    df
  })

  # Botón de reset: vuelve a los valores por defecto
  observeEvent(input$reset, {
    updateDateRangeInput(session, "f_dates", start = DATE_MIN, end = DATE_MAX)
    updateSelectInput(session, "f_region",   selected = REGIONS)
    updateSelectInput(session, "f_segment",  selected = SEGMENTS)
    updateSelectInput(session, "f_category", selected = CATEGORIES)
  })

  output$row_count <- renderText({
    paste0(fmt_int(nrow(filtered())), " filas seleccionadas")
  })

  # ===========================================================================
  # 8.2 TAB 1 — EXECUTIVE OVERVIEW
  # ===========================================================================

  # ---- KPIs ----
  output$kpi_revenue <- renderText(fmt_money(sum(filtered()$Sales, na.rm = TRUE)))
  output$kpi_profit  <- renderText(fmt_money(sum(filtered()$Profit, na.rm = TRUE)))
  output$kpi_margin  <- renderText({
    df <- filtered()
    rev <- sum(df$Sales, na.rm = TRUE)
    fmt_pct(if (rev > 0) 100 * sum(df$Profit, na.rm = TRUE) / rev else 0)
  })
  output$kpi_orders  <- renderText(fmt_int(n_distinct(filtered()$`Order ID`)))
  output$kpi_aov     <- renderText({
    df <- filtered()
    n  <- n_distinct(df$`Order ID`)
    fmt_money(if (n > 0) sum(df$Sales, na.rm = TRUE) / n else 0)
  })

  # ---- Línea: Revenue & Profit mensual ----
  output$chart_trend <- renderEcharts4r({
    df <- filtered() %>%
      group_by(OrderMonth) %>%
      summarise(Revenue = sum(Sales, na.rm = TRUE),
                Profit  = sum(Profit, na.rm = TRUE), .groups = "drop") %>%
      arrange(OrderMonth) %>%
      mutate(Month = format(OrderMonth, "%Y-%m"))

    df %>%
      e_charts(Month) %>%
      e_line(Revenue, smooth = FALSE, symbol = "circle", symbolSize = 5) %>%
      e_line(Profit,  smooth = FALSE, symbol = "circle", symbolSize = 5) %>%
      e_color(c(ECON$red, ECON$blue)) %>%
      e_tooltip(trigger = "axis",
                formatter = e_tooltip_pointer_formatter("currency", digits = 0)) %>%
      e_y_axis(formatter = e_axis_formatter("currency", digits = 0)) %>%
      e_x_axis(axisLabel = list(rotate = 45)) %>%
      e_legend(top = 0) %>%
      e_grid(left = "12%", right = "4%", bottom = "18%")
  })

  # ---- Barras horizontales: Top 10 Sub-Categories ----
  output$chart_subcat <- renderEcharts4r({
    filtered() %>%
      group_by(`Sub-Category`) %>%
      summarise(Revenue = sum(Sales, na.rm = TRUE), .groups = "drop") %>%
      arrange(desc(Revenue)) %>%
      slice_head(n = 10) %>%
      arrange(Revenue) %>%                 # ascendente para que el top quede arriba
      e_charts(`Sub-Category`) %>%
      e_bar(Revenue, itemStyle = list(color = ECON$red)) %>%
      e_flip_coords() %>%                  # barras horizontales
      e_legend(show = FALSE) %>%
      e_x_axis(formatter = e_axis_formatter("currency", digits = 0)) %>%
      e_tooltip(formatter = e_tooltip_item_formatter("currency", digits = 0)) %>%
      e_grid(left = "22%", right = "8%")
  })

  # ---- Donut: Revenue por Segment ----
  output$chart_segment <- renderEcharts4r({
    filtered() %>%
      group_by(Segment) %>%
      summarise(Revenue = sum(Sales, na.rm = TRUE), .groups = "drop") %>%
      e_charts(Segment) %>%
      e_pie(Revenue, radius = c("45%", "70%"),
            label = list(formatter = "{b}\n{d}%")) %>%
      e_color(CHART_PALETTE) %>%
      e_tooltip(formatter = e_tooltip_item_formatter("currency", digits = 0)) %>%
      e_legend(bottom = 0)
  })

  # ===========================================================================
  # 8.3 TAB 2 — REGIONAL & CATEGORY PERFORMANCE
  # ===========================================================================

  # ---- Heatmap: Profit por Region × Category ----
  output$chart_heatmap <- renderEcharts4r({
    hm <- filtered() %>%
      group_by(Region, Category) %>%
      summarise(Profit = sum(Profit, na.rm = TRUE), .groups = "drop")

    rng <- range(hm$Profit, na.rm = TRUE)
    hm %>%
      e_charts(Region) %>%
      e_heatmap(Category, Profit, label = list(show = TRUE,
                formatter = htmlwidgets::JS(
                  "function(p){ return '$' + Math.round(p.value[2]).toLocaleString(); }"))) %>%
      e_visual_map(Profit, min = rng[1], max = rng[2],
                   inRange = list(color = c(ECON$blue, ECON$blue_light, "#FFFFFF",
                                            "#F6B0AD", ECON$red)),
                   orient = "horizontal", left = "center", bottom = 0) %>%
      e_tooltip() %>%
      e_grid(top = "10%", bottom = "22%")
  })

  # ---- Barras apiladas: Sales por Region y Category ----
  output$chart_stacked <- renderEcharts4r({
    filtered() %>%
      group_by(Category, Region) %>%
      summarise(Sales = sum(Sales, na.rm = TRUE), .groups = "drop") %>%
      group_by(Category) %>%                 # una serie por categoría
      e_charts(Region) %>%
      e_bar(Sales, stack = "total") %>%
      e_color(CHART_PALETTE) %>%
      e_y_axis(formatter = e_axis_formatter("currency", digits = 0)) %>%
      e_tooltip(trigger = "axis") %>%
      e_legend(top = 0) %>%
      e_grid(left = "14%", right = "4%", top = "14%")
  })

  # ---- Scatter: Discount vs Profit por orden, color por Category ----
  output$chart_scatter <- renderEcharts4r({
    filtered() %>%
      group_by(Category) %>%                 # color por categoría
      e_charts(Discount) %>%
      e_scatter(Profit, symbolSize = 6) %>%
      e_color(CHART_PALETTE) %>%
      e_x_axis(name = "Discount", axisLabel = list(formatter = "{value}")) %>%
      e_y_axis(name = "Profit",
               formatter = e_axis_formatter("currency", digits = 0)) %>%
      e_tooltip() %>%
      e_legend(top = 0) %>%
      e_grid(left = "12%", right = "4%", top = "12%")
  })

  # ===========================================================================
  # 8.4 TAB 3 — CUSTOMER & PRODUCT INTELLIGENCE
  # ===========================================================================

  # ---- KPIs de clientes/productos ----
  output$kpi_customers <- renderText(fmt_int(n_distinct(filtered()$`Customer ID`)))
  output$kpi_products  <- renderText(fmt_int(n_distinct(filtered()$`Product Name`)))
  output$kpi_rev_per_cust <- renderText({
    df <- filtered(); n <- n_distinct(df$`Customer ID`)
    fmt_money(if (n > 0) sum(df$Sales, na.rm = TRUE) / n else 0)
  })
  output$kpi_ord_per_cust <- renderText({
    df <- filtered(); n <- n_distinct(df$`Customer ID`)
    round(if (n > 0) n_distinct(df$`Order ID`) / n else 0, 1)
  })

  # ---- Tabla: Top 20 clientes por Revenue ----
  output$table_customers <- renderReactable({
    tbl <- filtered() %>%
      group_by(`Customer Name`, Segment) %>%
      summarise(
        Orders  = n_distinct(`Order ID`),
        Revenue = sum(Sales, na.rm = TRUE),
        Profit  = sum(Profit, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      mutate(Margin = ifelse(Revenue > 0, 100 * Profit / Revenue, 0)) %>%
      arrange(desc(Revenue)) %>%
      slice_head(n = 20)

    reactable(
      tbl,
      defaultPageSize = 10,
      highlight = TRUE,
      compact = TRUE,
      borderless = FALSE,
      defaultSorted = list(Revenue = "desc"),
      theme = reactableTheme(
        headerStyle = list(fontFamily = "Arial", fontSize = "12px",
                           textTransform = "uppercase", letterSpacing = "0.5px",
                           color = ECON$text_muted, borderBottom = paste0("2px solid ", ECON$red)),
        borderColor = ECON$border
      ),
      columns = list(
        `Customer Name` = colDef(name = "Customer", minWidth = 160),
        Segment = colDef(minWidth = 100),
        Orders  = colDef(align = "right", maxWidth = 90),
        Revenue = colDef(align = "right",
                         cell = function(v) fmt_money(v),
                         style = list(fontWeight = 600)),
        Profit  = colDef(align = "right",
                         cell = function(v) fmt_money(v),
                         style = function(v) list(color = if (v < 0) ECON$red else ECON$text)),
        Margin  = colDef(name = "Margin %", align = "right",
                         cell = function(v) fmt_pct(v),
                         style = function(v) list(color = if (v < 0) ECON$red else ECON$blue))
      )
    )
  })

  # ---- Barras: Top 10 productos por Revenue ----
  output$chart_products <- renderEcharts4r({
    filtered() %>%
      group_by(`Product Name`) %>%
      summarise(Revenue = sum(Sales, na.rm = TRUE), .groups = "drop") %>%
      arrange(desc(Revenue)) %>%
      slice_head(n = 10) %>%
      # Truncamos nombres largos para el eje
      mutate(Producto = ifelse(nchar(`Product Name`) > 38,
                               paste0(substr(`Product Name`, 1, 38), "…"),
                               `Product Name`)) %>%
      arrange(Revenue) %>%
      e_charts(Producto) %>%
      e_bar(Revenue, itemStyle = list(color = ECON$blue)) %>%
      e_flip_coords() %>%
      e_legend(show = FALSE) %>%
      e_x_axis(formatter = e_axis_formatter("currency", digits = 0)) %>%
      e_tooltip(formatter = e_tooltip_item_formatter("currency", digits = 0)) %>%
      e_grid(left = "40%", right = "8%")
  })
}

# =============================================================================
# 9. LANZAR APP ---------------------------------------------------------------
# =============================================================================
shinyApp(ui, server)
