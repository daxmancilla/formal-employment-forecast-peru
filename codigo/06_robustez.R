# =============================================================================
# 06_robustez.R: resume las pruebas de robustez
#   desde2018: ventana de estimación que empieza en enero de 2018
#   sin_correccion: modelos estimados con la serie original, sin interpolar la pandemia
# Los escenarios se estiman con 05_validacion_movil.R <escenario>.
# =============================================================================

source("00_config.R")

esc <- c(principal = "Especificación principal", desde2018 = "Estimación desde enero de 2018",
         sin_correccion = "Sin interpolar la pandemia")
rob <- rbindlist(lapply(names(esc), function(e) {
  r <- readRDS(file.path(ruta_datos, sprintf("res_validacion_%s.rds", e)))
  m <- r$metricas[h %in% horizontes_tabla, .(escenario = e, modelo, h = as.character(h), rmse)]
  p <- r$metricas_prom[, .(escenario = e, modelo, h = "prom", rmse)]
  rbind(m, p)
}))
saveRDS(rob, file.path(ruta_datos, "res_robustez.rds"))
print(dcast(rob, escenario + modelo ~ h, value.var = "rmse")[, lapply(.SD, function(x) if (is.numeric(x)) round(x, 1) else x)])
