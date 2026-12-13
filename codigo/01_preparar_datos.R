# =============================================================================
# 01_preparar_datos.R: lectura de la serie del BCRP y serie corregida por la pandemia
# =============================================================================

source("00_config.R")

if (!file.exists(archivo_serie)) download.file(url_serie, archivo_serie, mode = "wb")
j <- fromJSON(archivo_serie)
periodos <- j$periods$name                       # "Ene.2015", ...
valores  <- as.numeric(unlist(j$periods$values))

mes_txt <- substr(periodos, 1, 3)
anio    <- as.integer(substr(periodos, 5, 8))
mes     <- match(mes_txt, c("Ene", "Feb", "Mar", "Abr", "May", "Jun", "Jul", "Ago", "Sep", "Oct", "Nov", "Dic"))
stopifnot(!anyNA(mes), !anyNA(valores))

serie <- data.table(fecha = as.Date(sprintf("%d-%02d-01", anio, mes)), puestos = valores)
setorder(serie, fecha)
stopifnot(all(diff(serie$fecha) %in% 28:31))      # meses consecutivos, sin huecos
serie[, covid := fecha >= covid_ini & fecha <= covid_fin]

# Serie corregida con toda la información (solo para gráficos y descriptivos;
# en la evaluación la corrección se repite en cada origen con los datos disponibles)
y <- ts(serie$puestos, start = c(year(serie$fecha[1]), month(serie$fecha[1])), frequency = 12)
y_na <- y; y_na[serie$covid] <- NA
serie[, puestos_corr := as.numeric(na.interp(y_na, lambda = 0))]

saveRDS(serie, file.path(ruta_datos, "serie.rds"))
cat("Serie:", format(min(serie$fecha)), "a", format(max(serie$fecha)), "-", nrow(serie), "meses\n")
print(serie[covid == TRUE, .(fecha, puestos, puestos_corr = round(puestos_corr, 1))])
