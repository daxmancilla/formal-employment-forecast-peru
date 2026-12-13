# =============================================================================
# 04_ajuste_hiperparametros.R: selección de hiperparámetros de Random Forest y XGBoost
# con ventanas móviles en 2022-2023 (antes del periodo de prueba)
# =============================================================================

source("00_config.R")
source(file.path(ruta_base, "codigo", "03_funciones_modelos.R"))
serie <- readRDS(file.path(ruta_datos, "serie.rds"))
fin_validacion <- as.Date("2023-12-01")

grid_rf  <- CJ(mtry = c(3, 5, 10, 15), min.node.size = c(2, 5))
grid_xgb <- CJ(max_depth = c(1, 2, 3, 5), eta = c(0.01, 0.03, 0.1), nrounds = c(75, 150, 400))

evaluar_grid <- function(origen) {
  y <- serie_origen(serie, origen)
  fechas <- seq(origen, by = "month", length.out = H + 1)[-1]
  res <- list()
  for (i in seq_len(nrow(grid_rf))) {
    p <- pronostico_ml(y, "rf", as.list(grid_rf[i]))
    res[[length(res) + 1]] <- data.table(metodo = "rf", config = i, origen = origen, h = 1:H, fecha = fechas, pron = p)
  }
  for (i in seq_len(nrow(grid_xgb))) {
    p <- pronostico_ml(y, "xgb", as.list(grid_xgb[i]))
    res[[length(res) + 1]] <- data.table(metodo = "xgb", config = i, origen = origen, h = 1:H, fecha = fechas, pron = p)
  }
  rbindlist(res)
}

cl <- parallel::makeCluster(n_nucleos)
parallel::clusterExport(cl, c("ruta_base", "serie", "grid_rf", "grid_xgb"))
invisible(parallel::clusterEvalQ(cl, {
  source(file.path(ruta_base, "codigo", "00_config.R"))
  source(file.path(ruta_base, "codigo", "03_funciones_modelos.R"))
}))
t0 <- Sys.time()
val <- rbindlist(parallel::parLapply(cl, origenes_validacion, evaluar_grid))
parallel::stopCluster(cl)
print(Sys.time() - t0)

val <- merge(val, serie[, .(fecha, real = puestos)], by = "fecha")
val <- val[fecha <= fin_validacion]
# Criterio: raíz del error cuadrático medio del logaritmo, promediada entre horizontes
res <- val[, .(rmse_log = sqrt(mean((log(real) - log(pron))^2))), by = .(metodo, config, h)][
  , .(rmse_log = mean(rmse_log)), by = .(metodo, config)]

res_rf  <- cbind(grid_rf,  res[metodo == "rf"][order(config), .(rmse_log)])
res_xgb <- cbind(grid_xgb, res[metodo == "xgb"][order(config), .(rmse_log)])
par_rf  <- as.list(res_rf[which.min(rmse_log), .(mtry, min.node.size)])
par_xgb <- as.list(res_xgb[which.min(rmse_log), .(max_depth, eta, nrounds)])

print(res_rf[order(rmse_log)]); print(res_xgb[order(rmse_log)])
cat("Elegidos: RF", unlist(par_rf), "| XGB", unlist(par_xgb), "\n")
saveRDS(list(par_rf = par_rf, par_xgb = par_xgb, res_rf = res_rf, res_xgb = res_xgb),
        file.path(ruta_datos, "hiperparametros.rds"))
