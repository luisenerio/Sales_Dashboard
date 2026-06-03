# =============================================================================
# MÓDULO DE PRONÓSTICO — Prophet por Segmento × Región
# Pronóstico mensual a 6 meses. Diseñado para integrarse al dashboard Shiny.
# =============================================================================
#
# DEPENDENCIAS:
#   install.packages(c("prophet", "dplyr", "lubridate", "tidyr"))
#   (prophet requiere Rtools en Windows o build-essential en Linux la 1a vez)
#
# USO BÁSICO:
#   source("forecast_module.R")
#   fc <- generar_pronostico(superstore, h = 6)   # superstore = tu data.frame ya cargado
#   # fc es un data.frame largo listo para graficar/filtrar en Shiny
#
# DECISIONES DE MODELADO (justificación):
#   - seasonality_mode = "additive": en estas series un pico histórico puntual
#     (ej. un pedido grande) con modo multiplicativo se amplifica a pronósticos
#     absurdos. El aditivo es más robusto a outliers.
#   - yearly_seasonality = TRUE; weekly/daily = FALSE: datos mensuales.
#   - Piso en 0: las ventas no pueden ser negativas; yhat y los límites se truncan.
#   - interval_width = 0.80: banda de confianza del 80% (estándar ejecutivo).
# =============================================================================

library(prophet)
library(dplyr)
library(lubridate)
library(tidyr)

# -----------------------------------------------------------------------------
# Entrena Prophet sobre UNA serie mensual y devuelve histórico + pronóstico.
#   serie_mensual: data.frame con columnas ds (Date, primer día de mes) y y (numeric)
#   h: horizonte en meses
# -----------------------------------------------------------------------------
.pronosticar_serie <- function(serie_mensual, h = 6) {
  # Si la serie es casi toda ceros, Prophet no aporta: devolver media simple
  meses_con_venta <- sum(serie_mensual$y > 0, na.rm = TRUE)

  if (meses_con_venta < 6) {
    # Fallback: media de los meses con venta, sin estacionalidad
    media <- mean(serie_mensual$y[serie_mensual$y > 0], na.rm = TRUE)
    if (is.nan(media)) media <- 0
    fechas_fut <- seq(max(serie_mensual$ds) %m+% months(1),
                      by = "month", length.out = h)
    return(data.frame(
      ds         = fechas_fut,
      yhat       = media,
      yhat_lower = media * 0.5,
      yhat_upper = media * 1.5,
      tipo       = "Pronóstico",
      modelo     = "media_simple"
    ))
  }

  # Modelo Prophet
  m <- prophet(
    yearly.seasonality  = TRUE,
    weekly.seasonality  = FALSE,
    daily.seasonality   = FALSE,
    seasonality.mode    = "additive",
    interval.width      = 0.80
  )
  m <- fit.prophet(m, serie_mensual)

  futuro    <- make_future_dataframe(m, periods = h, freq = "month")
  pronostico <- predict(m, futuro)

  # Quedarse solo con los h meses futuros
  pronostico <- pronostico %>%
    filter(ds > max(serie_mensual$ds)) %>%
    transmute(
      ds         = as.Date(ds),
      yhat       = pmax(0, yhat),          # piso en 0
      yhat_lower = pmax(0, yhat_lower),
      yhat_upper = pmax(0, yhat_upper),
      tipo       = "Pronóstico",
      modelo     = "prophet"
    )

  pronostico
}

# -----------------------------------------------------------------------------
# Genera el pronóstico para TODAS las combinaciones Segmento × Región.
#   datos: data.frame con columnas Fecha_Pedido (Date), Segmento, Region, Ventas
#   h: horizonte (default 6 meses)
#   incluir_historico: si TRUE, antepone la serie real (tipo = "Histórico")
#
# Devuelve data.frame largo con:
#   Segmento, Region, ds (mes), valor, lower, upper, tipo, modelo
# -----------------------------------------------------------------------------
generar_pronostico <- function(datos, h = 6, incluir_historico = TRUE) {

  # Rango mensual completo (para rellenar meses sin ventas con 0)
  rango_meses <- seq(
    floor_date(min(datos$Fecha_Pedido, na.rm = TRUE), "month"),
    floor_date(max(datos$Fecha_Pedido, na.rm = TRUE), "month"),
    by = "month"
  )

  combos <- datos %>%
    distinct(Segmento, Region) %>%
    arrange(Segmento, Region)

  resultados <- list()

  for (i in seq_len(nrow(combos))) {
    seg <- combos$Segmento[i]
    reg <- combos$Region[i]

    # Serie mensual de esta combinación, rellenando meses faltantes con 0
    serie <- datos %>%
      filter(Segmento == seg, Region == reg) %>%
      mutate(mes = floor_date(Fecha_Pedido, "month")) %>%
      group_by(mes) %>%
      summarise(y = sum(Ventas, na.rm = TRUE), .groups = "drop")

    serie_completa <- data.frame(ds = rango_meses) %>%
      left_join(serie, by = c("ds" = "mes")) %>%
      mutate(y = ifelse(is.na(y), 0, y))

    # Pronóstico
    fc <- .pronosticar_serie(serie_completa, h = h)
    fc$Segmento <- seg
    fc$Region   <- reg

    # Histórico (opcional)
    if (incluir_historico) {
      hist <- serie_completa %>%
        transmute(
          ds         = ds,
          yhat       = y,
          yhat_lower = NA_real_,
          yhat_upper = NA_real_,
          tipo       = "Histórico",
          modelo     = NA_character_,
          Segmento   = seg,
          Region     = reg
        )
      resultados[[i]] <- bind_rows(hist, fc)
    } else {
      resultados[[i]] <- fc
    }
  }

  salida <- bind_rows(resultados) %>%
    rename(valor = yhat, lower = yhat_lower, upper = yhat_upper) %>%
    select(Segmento, Region, ds, valor, lower, upper, tipo, modelo) %>%
    arrange(Segmento, Region, ds)

  salida
}

# =============================================================================
# EJEMPLO DE INTEGRACIÓN EN SHINY (pseudo-código para tu app.R)
# =============================================================================
#
# # 1) Al inicio del server, calcular una vez (cacheado):
# pronostico_data <- reactive({
#   generar_pronostico(superstore, h = 6, incluir_historico = TRUE)
# })
#
# # 2) Gráfica de una combinación seleccionada:
# output$graf_forecast <- renderEcharts4r({
#   df <- pronostico_data() %>%
#     filter(Segmento == input$f_seg_fc, Region == input$f_reg_fc)
#
#   df %>%
#     mutate(Mes = format(ds, "%Y-%m")) %>%
#     group_by(tipo) %>%
#     e_charts(Mes) %>%
#     e_line(valor) %>%
#     e_band(lower, upper) %>%        # banda de confianza (requiere echarts4r)
#     e_tooltip(trigger = "axis") %>%
#     e_legend(top = 0)
# })
#
# NOTA: generar_pronostico entrena 12 modelos; tarda unos segundos.
#       Conviene calcularlo 1 vez (fuera de reactives que se reejecuten seguido)
#       o guardarlo en un .rds precalculado:
#         saveRDS(generar_pronostico(superstore), "pronostico.rds")
#       y en la app:  pronostico_data <- readRDS("pronostico.rds")
# =============================================================================
