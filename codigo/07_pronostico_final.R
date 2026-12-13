# =============================================================================
# 07_pronostico_final.R: pronóstico de octubre de 2026 a setiembre de 2027 con todos
# los datos disponibles, intervalos e importancia de las variables
# =============================================================================

source("00_config.R")
source(file.path(ruta_base, "codigo", "03_funciones_modelos.R"))
serie <- readRDS(file.path(ruta_datos, "serie.rds"))
hp  <- readRDS(file.path(ruta_datos, "hiperparametros.rds"))
val <- readRDS(file.path(ruta_datos, "res_validacion_principal.rds"))

origen <- max(serie$fecha)
y <- serie_origen(serie, origen)
fechas <- seq(origen, by = "month", length.out = H + 1)[-1]

pc <- pronostico_clasicos(y)
ml_rf  <- pronostico_ml(y, "rf",  hp$par_rf,  devolver_modelos = TRUE)
ml_xgb <- pronostico_ml(y, "xgb", hp$par_xgb, devolver_modelos = TRUE)

pf <- data.table(fecha = fechas, h = 1:H, pc$medias[, .(snaive, arima, ets)], rf = ml_rf$media, xgb = ml_xgb$media)
pf[, comb := (arima + ets + rf + xgb) / 4]

# Intervalo empírico al 80 % para la combinación: percentil 80 del error logarítmico
# absoluto fuera de muestra de la combinación, por horizonte. Es simétrico alrededor del
# pronóstico: no traslada al futuro el sesgo observado en el periodo de prueba.
err <- val$largo[modelo == "comb", .(q80 = quantile(abs(log(real / pron)), 0.80),
                                     sesgo = mean(log(real / pron)), n = .N), by = h]
pf <- merge(pf, err, by = "h")
pf[, `:=`(lo80 = comb * exp(-q80), hi80 = comb * exp(q80))]

# Variación interanual implícita
base_anual <- serie[, .(fecha = as.Date(sprintf("%d-%02d-01", year(fecha) + 1, month(fecha))), base = puestos)]
pf <- merge(pf, base_anual, by = "fecha", all.x = TRUE)
pf[, var_anual := 100 * (comb / base - 1)]
setorder(pf, fecha)

int <- cbind(fecha = rep(fechas, 2), pc$intervalos)

# Promedio anual 2026 con los meses pronosticados
p2026 <- mean(c(serie[year(fecha) == 2026, puestos], pf[year(fecha) == 2026, comb]))
p2025 <- serie[year(fecha) == 2025, mean(puestos)]
var_2026 <- 100 * (p2026 / p2025 - 1)

# Importancia de las variables (horizontes 1 y 12) ---------------------------------------
nombres_vars <- c(setNames(c("Cambio mensual en t", sprintf("Cambio mensual en t-%d", 1:11)), sprintf("d%02d", 1:12)),
                  var_anual = "Variación interanual en t", analogo = "Mismo tramo un año antes",
                  mes_obj = "Mes del objetivo")
imp <- rbindlist(lapply(c(1, 12), function(hh) {
  r <- ml_rf$modelos[[hh]]$variable.importance
  x <- xgb.importance(model = ml_xgb$modelos[[hh]])
  rbind(data.table(metodo = "Random Forest", h = hh, variable = names(r), valor = 100 * pmax(r, 0) / sum(pmax(r, 0))),
        data.table(metodo = "XGBoost", h = hh, variable = x$Feature, valor = 100 * x$Gain / sum(x$Gain)))
}))
# Para h = 1, el mismo tramo un año antes es igual al cambio mensual en t-11; para h = 12,
# es igual a la variación interanual en t. En esos casos se suma la importancia de ambas.
imp[h == 1 & variable == "d12", variable := "analogo"]
imp[h == 12 & variable == "var_anual", variable := "analogo"]
imp <- imp[, .(valor = sum(valor)), by = .(metodo, h, variable)]
imp[, nombre := nombres_vars[variable]]
imp[, panel := sprintf("%s, h = %d", metodo, h)]

saveRDS(list(pf = pf, intervalos = int, p2026 = p2026, p2025 = p2025, var_2026 = var_2026, imp = imp,
             orden_arima = pc$orden_arima, modelo_ets = pc$modelo_ets),
        file.path(ruta_datos, "pronostico_final.rds"))

print(pf[, .(fecha, arima = round(arima), ets = round(ets), rf = round(rf), xgb = round(xgb),
             comb = round(comb), lo80 = round(lo80), hi80 = round(hi80), var_anual = round(var_anual, 1))])
cat("ARIMA:", pc$orden_arima, "| ETS:", pc$modelo_ets, "\n")
cat("Promedio 2025:", round(p2025), "| 2026 (con pronóstico):", round(p2026), "| variación:", round(var_2026, 1), "%\n")
print(imp[order(panel, -valor)][, head(.SD, 5), by = panel][, .(panel, nombre, valor = round(valor, 1))])
print(err[, .(h, q80 = round(100 * q80, 2), sesgo = round(100 * sesgo, 2), n)])

# Figura 6: importancia de las variables --------------------------------------------------
orden_vars <- imp[, .(m = mean(valor)), by = nombre][order(m), nombre]
imp[, nombre := factor(nombre, levels = orden_vars)]
g6 <- ggplot(imp, aes(valor, nombre)) +
  geom_col(fill = color_1, width = 0.7) +
  facet_wrap(~panel, ncol = 2) +
  labs(title = "Importancia relativa de las variables (% del total)", x = "%", y = NULL) + tema +
  theme(axis.text.y = element_text(size = 8))
ggsave(file.path(ruta_fig, "F6_importancia_variables.png"), g6, width = 8, height = 6.2, dpi = 300, bg = "white")

# Figura 7: pronóstico ----------------------------------------------------------------------
hist <- serie[fecha >= as.Date("2023-01-01"), .(fecha, puestos)]
lineas <- melt(pf[, .(fecha, arima, ets, rf, xgb, comb)], id.vars = "fecha", variable.name = "modelo", value.name = "pron")
lineas[, Modelo := factor(etiquetas[as.character(modelo)], levels = etiquetas)]
puente <- rbindlist(lapply(unique(lineas$modelo), function(m)
  data.table(fecha = origen, modelo = m, pron = serie[fecha == origen, puestos], Modelo = factor(etiquetas[as.character(m)], levels = etiquetas))))
lineas <- rbind(puente, lineas)
g7 <- ggplot() +
  geom_ribbon(data = pf, aes(fecha, ymin = lo80, ymax = hi80), fill = "#7030a0", alpha = 0.15) +
  geom_line(data = hist, aes(fecha, puestos), colour = "black", linewidth = 0.8) +
  geom_line(data = lineas, aes(fecha, pron, colour = Modelo), linewidth = 0.6) +
  scale_colour_manual(values = colores_modelos, name = NULL) +
  scale_y_continuous(labels = function(x) format(x, big.mark = " ")) +
  scale_x_date(date_breaks = "6 months", date_labels = "%b %Y") +
  labs(title = "Pronóstico de los puestos formales privados, octubre 2026 - setiembre 2027",
       x = NULL, y = "Miles de puestos") + tema
ggsave(file.path(ruta_fig, "F7_pronostico.png"), g7, width = 8, height = 4.4, dpi = 300, bg = "white")
