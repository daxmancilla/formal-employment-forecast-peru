# =============================================================================
# 02_descriptivos.R: evolución, variación interanual y estacionalidad de la serie
# =============================================================================

source("00_config.R")
serie <- readRDS(file.path(ruta_datos, "serie.rds"))
serie[, `:=`(anio = year(fecha), mes = month(fecha))]
serie[, var_anual := 100 * (puestos / shift(puestos, 12) - 1)]

# Figura 1: nivel de la serie y serie corregida ------------------------------------
g1 <- ggplot(serie, aes(fecha)) +
  annotate("rect", xmin = covid_ini, xmax = covid_fin, ymin = -Inf, ymax = Inf, fill = "grey85", alpha = 0.6) +
  geom_line(aes(y = puestos, colour = "Serie original"), linewidth = 0.7) +
  geom_line(data = serie[fecha >= covid_ini - 31 & fecha <= covid_fin + 31],
            aes(y = puestos_corr, colour = "Serie con la pandemia interpolada"), linewidth = 0.7, linetype = "dashed") +
  scale_colour_manual(values = c("Serie original" = color_1, "Serie con la pandemia interpolada" = color_2), name = NULL) +
  scale_y_continuous(labels = function(x) format(x, big.mark = " ")) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  labs(title = "Puestos de trabajo formales en el sector privado, 2015-2026",
       x = NULL, y = "Miles de puestos") + tema
ggsave(file.path(ruta_fig, "F1_serie_puestos.png"), g1, width = 8, height = 4.2, dpi = 300, bg = "white")

# Figura 2: variación interanual ---------------------------------------------------
g2 <- ggplot(serie[!is.na(var_anual)], aes(fecha, var_anual)) +
  geom_hline(yintercept = 0, colour = "grey50") +
  geom_col(fill = color_1, width = 25) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  labs(title = "Variación interanual de los puestos formales privados (%)", x = NULL, y = "%") + tema
ggsave(file.path(ruta_fig, "F2_variacion_anual.png"), g2, width = 8, height = 3.8, dpi = 300, bg = "white")

# Figura 3: factores estacionales (STL sobre el logaritmo de la serie corregida) -----
y_corr <- ts(serie$puestos_corr, start = c(2015, 1), frequency = 12)
stl_fit <- stl(log(y_corr), s.window = "periodic", robust = TRUE)
estac <- data.table(mes = 1:12, factor = 100 * (exp(as.numeric(stl_fit$time.series[1:12, "seasonal"])) - 1))
estac[, mes_txt := factor(meses_es[mes], levels = meses_es)]
g3 <- ggplot(estac, aes(mes_txt, factor)) +
  geom_hline(yintercept = 0, colour = "grey50") +
  geom_col(fill = ifelse(estac$factor > 0, color_1, color_2), width = 0.7) +
  geom_text(aes(label = formatC(factor, format = "f", digits = 1, decimal.mark = ","),
                vjust = ifelse(factor > 0, -0.4, 1.3)), size = 3.2) +
  scale_y_continuous(expand = expansion(mult = 0.15)) +
  labs(title = "Factor estacional por mes (% respecto de la tendencia)", x = NULL, y = "%") + tema
ggsave(file.path(ruta_fig, "F3_estacionalidad.png"), g3, width = 7, height = 3.6, dpi = 300, bg = "white")

# Cuadro 1: promedios anuales ----------------------------------------------------------
ult <- max(serie$fecha); mes_ult <- month(ult)
anual <- serie[, .(promedio = mean(puestos), n = .N, dic = puestos[mes == 12][1]), by = anio]
anual[, var_prom := 100 * (promedio / shift(promedio) - 1)]
anual[, var_dic := 100 * (dic / shift(dic) - 1)]
# Año incompleto: variación del promedio enero-último mes frente al mismo periodo del año anterior
p_ult  <- serie[anio == year(ult) & mes <= mes_ult, mean(puestos)]
p_prev <- serie[anio == year(ult) - 1 & mes <= mes_ult, mean(puestos)]
anual[anio == year(ult), `:=`(promedio = p_ult, var_prom = 100 * (p_ult / p_prev - 1))]
saveRDS(list(anual = anual, estac = estac, mes_ult = mes_ult), file.path(ruta_datos, "descriptivos.rds"))

print(anual[, .(anio, promedio = round(promedio), var_prom = round(var_prom, 1), var_dic = round(var_dic, 1))])
print(estac[, .(mes_txt, factor = round(factor, 1))])
cat("Caída máxima interanual en la pandemia:", serie[covid == TRUE, round(min(var_anual), 1)], "% en",
    format(serie[covid == TRUE][which.min(var_anual), fecha]), "\n")
