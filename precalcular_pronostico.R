# =============================================================================
# PRE-CÁLCULO DEL PRONÓSTICO  (correr UNA sola vez, o cuando cambien los datos)
# =============================================================================
# Genera "pronostico.rds" que la app carga al instante con readRDS().
# Así la app NO entrena los 12 modelos en cada arranque (que tarda segundos).
#
# Correr desde la consola de R, en la misma carpeta del proyecto:
#   source("precalcular_pronostico.R")
# =============================================================================

library(dplyr)
library(lubridate)
library(readr)
library(tidyr)

source("forecast_module.R")   # trae generar_pronostico()

# --- Cargar y limpiar datos (igual que en app.R) ---
DATA_FILE <- if (file.exists("Sample - Superstore.csv")) "Sample - Superstore.csv" else "Sample_-_Superstore.csv"

superstore <- read_csv(DATA_FILE, show_col_types = FALSE, locale = locale(encoding = "Latin1")) %>%
  rename(
    Fecha_Pedido = `Order Date`, Segmento = Segment, Region = Region,
    Ventas = Sales
  ) %>%
  mutate(Fecha_Pedido = mdy(Fecha_Pedido), Ventas = as.numeric(Ventas)) %>%
  filter(!is.na(Fecha_Pedido))

# --- Generar el pronóstico (entrena los 12 modelos) ---
cat("Entrenando 12 modelos Prophet (Segmento x Region)...\n")
pronostico <- generar_pronostico(superstore, h = 6, incluir_historico = TRUE)

# --- Guardar ---
saveRDS(pronostico, "pronostico.rds")
cat("Listo. Guardado en pronostico.rds (", nrow(pronostico), "filas )\n")
