# =============================================================================
# 03_funciones_modelos.R: serie disponible en cada origen, variables de los modelos
# de aprendizaje automático y funciones de pronóstico
# =============================================================================

# Serie disponible en el origen ----------------------------------------------------
# Solo usa los datos hasta el mes de origen. Si corregir = TRUE, los meses de la
# pandemia se reemplazan por una interpolación estacional (STL sobre el logaritmo)
# estimada con esos mismos datos, de modo que ningún modelo usa información futura.
serie_origen <- function(serie, origen, desde = min(serie$fecha), corregir = TRUE) {
  s <- serie[fecha >= desde & fecha <= origen]
  y <- ts(s$puestos, start = c(year(s$fecha[1]), month(s$fecha[1])), frequency = 12)
  if (corregir && any(s$covid)) {
    y[s$covid] <- NA
    y <- na.interp(y, lambda = 0)
  }
  y
}

# Variables para Random Forest y XGBoost -----------------------------------------
# Estrategia directa: un modelo por horizonte h. El objetivo es el cambio logarítmico
# entre el origen t y el mes t + h, de modo que los árboles no tengan que extrapolar
# el nivel de la serie.
vars_ml <- c(sprintf("d%02d", 1:12), "var_anual", "analogo", "mes_obj")

construir_variables <- function(ly, mes, h) {
  n  <- length(ly)
  dl <- c(NA, diff(ly))
  t  <- 13:n
  X  <- sapply(1:12, function(k) dl[t - k + 1])          # d01 = cambio del último mes, ..., d12
  colnames(X) <- sprintf("d%02d", 1:12)
  d <- data.frame(X,
                  var_anual = ly[t] - ly[t - 12],          # variación interanual en el origen
                  analogo   = ly[t + h - 12] - ly[t - 12], # mismo tramo de meses un año antes
                  mes_obj   = (mes[t] - 1 + h) %% 12 + 1,  # mes calendario del objetivo
                  objetivo  = ifelse(t + h <= n, ly[pmin(t + h, n)] - ly[t], NA_real_))
  d
}

ajustar_ml <- function(X, yv, metodo, par, importancia = FALSE) {
  if (metodo == "rf") {
    ranger(x = X, y = yv, num.trees = 500, mtry = par$mtry, min.node.size = par$min.node.size,
           seed = 20261, num.threads = 1, importance = if (importancia) "permutation" else "none")
  } else {
    xgb.train(params = list(objective = "reg:squarederror", eta = par$eta, max_depth = par$max_depth,
                            subsample = 0.8, colsample_bytree = 0.8, min_child_weight = 1,
                            nthread = 1, seed = 20261),
              data = xgb.DMatrix(X, label = yv), nrounds = par$nrounds, verbose = 0)
  }
}

predecir_ml <- function(fit, Xn, metodo) {
  if (metodo == "rf") predict(fit, Xn)$predictions else predict(fit, xgb.DMatrix(Xn))
}

# Pronósticos de 1 a H meses con un método de aprendizaje automático
pronostico_ml <- function(y, metodo, par, horizonte = H, devolver_modelos = FALSE) {
  ly  <- log(as.numeric(y))
  mes <- as.numeric(cycle(y))
  out <- numeric(horizonte); fits <- list()
  for (h in seq_len(horizonte)) {
    d  <- construir_variables(ly, mes, h)
    en <- d[!is.na(d$objetivo), ]
    X  <- as.matrix(en[, vars_ml])
    Xn <- as.matrix(d[nrow(d), vars_ml, drop = FALSE])
    fit <- ajustar_ml(X, en$objetivo, metodo, par, importancia = devolver_modelos)
    out[h] <- exp(ly[length(ly)] + predecir_ml(fit, Xn, metodo))
    if (devolver_modelos) fits[[h]] <- fit
  }
  if (devolver_modelos) list(media = out, modelos = fits) else out
}

# Pronósticos de los modelos clásicos ----------------------------------------------
pronostico_clasicos <- function(y, horizonte = H, xreg = NULL, xreg_futuro = NULL) {
  fit_a <- auto.arima(y, lambda = 0, stepwise = FALSE, approximation = FALSE, xreg = xreg)
  fa <- forecast(fit_a, h = horizonte, level = c(80, 95), xreg = xreg_futuro)
  fit_e <- ets(y)
  fe <- forecast(fit_e, h = horizonte, level = c(80, 95))
  fs <- snaive(y, h = horizonte)
  medias <- data.table(h = seq_len(horizonte), snaive = as.numeric(fs$mean),
                       arima = as.numeric(fa$mean), ets = as.numeric(fe$mean))
  int <- rbind(
    data.table(h = seq_len(horizonte), modelo = "arima", lo80 = as.numeric(fa$lower[, 1]), hi80 = as.numeric(fa$upper[, 1]),
               lo95 = as.numeric(fa$lower[, 2]), hi95 = as.numeric(fa$upper[, 2])),
    data.table(h = seq_len(horizonte), modelo = "ets", lo80 = as.numeric(fe$lower[, 1]), hi80 = as.numeric(fe$upper[, 1]),
               lo95 = as.numeric(fe$lower[, 2]), hi95 = as.numeric(fe$upper[, 2])))
  o <- arimaorder(fit_a)
  orden <- sprintf("(%d,%d,%d)(%d,%d,%d)", o[1], o[2], o[3],
                   ifelse(is.na(o["P"]), 0, o["P"]), ifelse(is.na(o["D"]), 0, o["D"]), ifelse(is.na(o["Q"]), 0, o["Q"]))
  list(medias = medias, intervalos = int, orden_arima = orden, modelo_ets = fit_e$method)
}

# Evaluación en un origen ------------------------------------------------------------
evaluar_origen <- function(serie, origen, par_rf, par_xgb, desde = min(serie$fecha), corregir = TRUE,
                           clasicos = TRUE, ml = TRUE) {
  y <- serie_origen(serie, origen, desde, corregir)
  fechas <- seq(origen, by = "month", length.out = H + 1)[-1]
  res <- data.table(origen = origen, h = 1:H, fecha = fechas)
  info <- list()
  if (clasicos) {
    pc <- pronostico_clasicos(y)
    res <- cbind(res, pc$medias[, .(snaive, arima, ets)])
    info$intervalos <- cbind(origen = origen, fecha = rep(fechas, 2), pc$intervalos)
    info$orden_arima <- pc$orden_arima; info$modelo_ets <- pc$modelo_ets
  }
  if (ml) {
    res[, rf  := pronostico_ml(y, "rf",  par_rf)]
    res[, xgb := pronostico_ml(y, "xgb", par_xgb)]
  }
  list(pron = res, info = info)
}

# Prueba de Diebold-Mariano (versión modificada de Harvey, Leybourne y Newbold) ----------
# Varianza de largo plazo con ventana de Bartlett, que siempre es positiva.
calcular_dm <- function(largo, hs = horizontes_tabla) {
  rbindlist(lapply(hs, function(hh) {
    d <- dcast(largo[h == hh], origen + real ~ modelo, value.var = "pron")[order(origen)]
    rbindlist(lapply(setdiff(modelos, "arima"), function(m) {
      e_m <- d$real - d[[m]]; e_a <- d$real - d[["arima"]]; e_s <- d$real - d[["snaive"]]
      p_a <- dm.test(e_m, e_a, h = hh, power = 2, varestimator = "bartlett")$p.value
      p_s <- if (m == "snaive") NA_real_ else dm.test(e_m, e_s, h = hh, power = 2, varestimator = "bartlett")$p.value
      data.table(h = hh, modelo = m, p_vs_arima = p_a, p_vs_snaive = p_s,
                 ratio_rmse_arima = sqrt(mean(e_m^2)) / sqrt(mean(e_a^2)))
    }))
  }))
}

# Métricas -----------------------------------------------------------------------------
metricas <- function(d, escala_mase) {
  d[, .(rmse = sqrt(mean((real - pron)^2)), mae = mean(abs(real - pron)),
        mape = 100 * mean(abs(real - pron) / real), mase = mean(abs(real - pron)) / escala_mase,
        sesgo = mean(real - pron), n = .N), by = .(modelo, h)]
}
