# =============================================================================
# Pronóstico mensual del empleo formal privado en el Perú
# Comparación de ARIMA, ETS, Random Forest y XGBoost con validación en ventanas móviles
# 00_config.R: rutas, paquetes y parámetros comunes
# Autor: Dax Mancilla
# =============================================================================

suppressPackageStartupMessages({
  library(jsonlite)
  library(data.table)
  library(forecast)
  library(ranger)
  library(xgboost)
  library(ggplot2)
})

# Rutas ------------------------------------------------------------------------
# Los scripts se ejecutan desde la carpeta codigo/ del repositorio
if (!exists("ruta_base")) ruta_base <- normalizePath("..", winslash = "/")
ruta_orig    <- file.path(ruta_base, "datos_originales")
ruta_datos   <- file.path(ruta_base, "datos_procesados")
ruta_fig     <- file.path(ruta_base, "resultados", "figuras")
ruta_informe <- file.path(ruta_base, "informe")
ruta_tablas  <- file.path(ruta_informe, "tablas")
for (r in c(ruta_datos, ruta_fig, ruta_tablas)) dir.create(r, showWarnings = FALSE, recursive = TRUE)

# Núcleos para los cálculos en paralelo (un proceso por núcleo físico)
n_nucleos <- max(1, parallel::detectCores(logical = FALSE), na.rm = TRUE)

# Serie ------------------------------------------------------------------------
# BCRP, serie PN31881GM: puestos de trabajo en el sector formal privado (miles),
# elaborada con la Planilla Electrónica de SUNAT.
archivo_serie <- file.path(ruta_orig, "bcrp_PN31881GM.json")
# Copia descargada el 09/12/2026. Si falta, se descarga de la API del BCRP.
url_serie <- "https://estadisticas.bcrp.gob.pe/estadisticas/series/api/PN31881GM/json/2015-1/2026-9"

# Periodo de la pandemia que se trata como atípico (se interpola en cada origen)
covid_ini <- as.Date("2020-04-01")
covid_fin <- as.Date("2021-08-01")

# Esquema de evaluación --------------------------------------------------------
H <- 12                                                   # horizonte máximo (meses)
origenes_validacion <- seq(as.Date("2021-12-01"), as.Date("2023-11-01"), by = "month")  # ajuste de hiperparámetros
origenes_prueba     <- seq(as.Date("2023-12-01"), as.Date("2026-08-01"), by = "month")  # evaluación fuera de muestra
horizontes_tabla    <- c(1, 3, 6, 12)

modelos     <- c("snaive", "arima", "ets", "rf", "xgb", "comb")
modelos_comb <- c("arima", "ets", "rf", "xgb")
etiquetas <- c(snaive = "Ingenuo estacional", arima = "ARIMA", ets = "ETS",
               rf = "Random Forest", xgb = "XGBoost", comb = "Combinación")

# Gráficos ---------------------------------------------------------------------
color_1 <- "#1f4e79"; color_2 <- "#c55a11"; color_3 <- "#7f7f7f"
colores_modelos <- c("Ingenuo estacional" = "#7f7f7f", "ARIMA" = "#1f4e79", "ETS" = "#5b9bd5",
                     "Random Forest" = "#548235", "XGBoost" = "#c55a11", "Combinación" = "#7030a0")
tema <- theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold", size = 12), legend.position = "bottom",
        panel.grid.minor = element_blank())

meses_es <- c("Ene", "Feb", "Mar", "Abr", "May", "Jun", "Jul", "Ago", "Set", "Oct", "Nov", "Dic")
num_es <- function(x, d = 1) gsub(" ", "\\\\,", formatC(x, format = "f", digits = d, big.mark = " ", decimal.mark = ","))

set.seed(20261)
