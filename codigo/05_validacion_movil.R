# =============================================================================
# 05_validacion_movil.R: evaluación fuera de muestra con ventanas móviles (origen
# rodante y ventana de estimación creciente), enero de 2024 a setiembre de 2026
# =============================================================================

source("00_config.R")
source(file.path(ruta_base, "codigo", "03_funciones_modelos.R"))
serie <- readRDS(file.path(ruta_datos, "serie.rds"))
hp <- readRDS(file.path(ruta_datos, "hiperparametros.rds"))

# Argumentos opcionales para las pruebas de robustez:
#   escenario = "principal" | "desde2018" | "sin_correccion"
args <- commandArgs(trailingOnly = TRUE)
escenario <- if (length(args) > 0) args[1] else "principal"
desde    <- if (escenario == "desde2018") as.Date("2018-01-01") else min(serie$fecha)
corregir <- escenario != "sin_correccion"

cl <- parallel::makeCluster(n_nucleos)
parallel::clusterExport(cl, c("ruta_base", "serie", "hp", "desde", "corregir"))
invisible(parallel::clusterEvalQ(cl, {
  source(file.path(ruta_base, "codigo", "00_config.R"))
  source(file.path(ruta_base, "codigo", "03_funciones_modelos.R"))
}))
t0 <- Sys.time()
lista <- parallel::parLapply(cl, origenes_prueba, function(o)
  evaluar_origen(serie, o, hp$par_rf, hp$par_xgb, desde = desde, corregir = corregir))
parallel::stopCluster(cl)
print(Sys.time() - t0)

pron <- rbindlist(lapply(lista, `[[`, "pron"))
pron[, comb := (arima + ets + rf + xgb) / 4]
largo <- melt(pron, id.vars = c("origen", "h", "fecha"), measure.vars = modelos,
              variable.name = "modelo", value.name = "pron")
largo[, modelo := as.character(modelo)]
largo <- merge(largo, serie[, .(fecha, real = puestos)], by = "fecha")   # descarta objetivos posteriores al último dato

# Escala del MASE: error absoluto medio del ingenuo estacional dentro de la muestra
# de estimación del primer origen de prueba
y0 <- serie_origen(serie, min(origenes_prueba), desde, corregir)
escala_mase <- mean(abs(diff(as.numeric(y0), lag = 12)))

met <- metricas(largo, escala_mase)
met_prom <- met[, .(rmse = mean(rmse), mae = mean(mae), mape = mean(mape), mase = mean(mase)), by = modelo]

# Prueba de Diebold-Mariano frente a ARIMA y al ingenuo estacional (ver 03_funciones_modelos.R)
dm <- calcular_dm(largo)

# Cobertura de los intervalos de ARIMA y ETS ----------------------------------------------
intervalos <- rbindlist(lapply(lista, function(l) l$info$intervalos))
intervalos <- merge(intervalos, serie[, .(fecha, real = puestos)], by = "fecha")
cobertura <- intervalos[, .(cob80 = 100 * mean(real >= lo80 & real <= hi80),
                            cob95 = 100 * mean(real >= lo95 & real <= hi95), n = .N),
                        by = .(modelo, tramo = cut(h, c(0, 3, 6, 12), labels = c("1-3", "4-6", "7-12")))]

ordenes <- data.table(origen = origenes_prueba,
                      arima = sapply(lista, function(l) l$info$orden_arima),
                      ets   = sapply(lista, function(l) l$info$modelo_ets))

saveRDS(list(largo = largo, metricas = met, metricas_prom = met_prom, dm = dm, cobertura = cobertura,
             ordenes = ordenes, escala_mase = escala_mase),
        file.path(ruta_datos, sprintf("res_validacion_%s.rds", escenario)))

cat("\nEscenario:", escenario, "\n")
print(dcast(met[h %in% horizontes_tabla], modelo ~ h, value.var = "rmse")[, lapply(.SD, function(x) if (is.numeric(x)) round(x, 1) else x)])
print(dcast(met[h %in% horizontes_tabla], modelo ~ h, value.var = "mape")[, lapply(.SD, function(x) if (is.numeric(x)) round(x, 2) else x)])
print(met_prom[, lapply(.SD, function(x) if (is.numeric(x)) round(x, 2) else x)])
print(dm[, lapply(.SD, function(x) if (is.numeric(x)) round(x, 3) else x)])
print(cobertura)
print(ordenes[, .N, by = arima]); print(ordenes[, .N, by = ets])

# Figuras (solo escenario principal) ----------------------------------------------------
if (escenario == "principal") {
  met[, Modelo := factor(etiquetas[modelo], levels = etiquetas)]
  g4 <- ggplot(met, aes(h, rmse, colour = Modelo)) +
    geom_line(linewidth = 0.7) + geom_point(size = 1.5) +
    scale_colour_manual(values = colores_modelos, name = NULL) +
    scale_x_continuous(breaks = 1:12) +
    labs(title = "Raíz del error cuadrático medio por horizonte, enero 2024 - setiembre 2026",
         x = "Horizonte (meses)", y = "Miles de puestos") + tema
  ggsave(file.path(ruta_fig, "F4_error_por_horizonte.png"), g4, width = 8, height = 4.4, dpi = 300, bg = "white")

  sel <- largo[h %in% c(1, 12) & modelo != "snaive"]
  sel[, Modelo := factor(etiquetas[modelo], levels = etiquetas)]
  sel[, panel := factor(ifelse(h == 1, "Pronóstico a 1 mes", "Pronóstico a 12 meses"),
                        levels = c("Pronóstico a 1 mes", "Pronóstico a 12 meses"))]
  obs <- unique(sel[, .(fecha, real, panel)])
  g5 <- ggplot(sel, aes(fecha, pron, colour = Modelo)) +
    geom_line(data = obs, aes(fecha, real), inherit.aes = FALSE, colour = "black", linewidth = 1) +
    geom_line(linewidth = 0.55) +
    facet_wrap(~panel, ncol = 1, scales = "free_x") +
    scale_colour_manual(values = colores_modelos, name = NULL) +
    scale_y_continuous(labels = function(x) format(x, big.mark = " ")) +
    labs(title = "Valores observados (negro) y pronósticos fuera de muestra",
         x = NULL, y = "Miles de puestos") + tema
  ggsave(file.path(ruta_fig, "F5_pronosticos_vs_observado.png"), g5, width = 8, height = 6.4, dpi = 300, bg = "white")
}
