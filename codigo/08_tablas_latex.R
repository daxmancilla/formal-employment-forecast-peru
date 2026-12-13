# =============================================================================
# 08_tablas_latex.R: cuadros y cifras del informe
# =============================================================================

source("00_config.R")
serie <- readRDS(file.path(ruta_datos, "serie.rds"))
desc  <- readRDS(file.path(ruta_datos, "descriptivos.rds"))
hp    <- readRDS(file.path(ruta_datos, "hiperparametros.rds"))
val   <- readRDS(file.path(ruta_datos, "res_validacion_principal.rds"))
rob   <- readRDS(file.path(ruta_datos, "res_robustez.rds"))
pfin  <- readRDS(file.path(ruta_datos, "pronostico_final.rds"))

esc_tex <- function(x) gsub("%", "\\\\%", x)
f  <- function(x, d = 1) ifelse(is.na(x), "--", gsub("^-", "$-$", num_es(x, d)))
escribir <- function(lineas, archivo) writeLines(lineas, file.path(ruta_tablas, archivo), useBytes = TRUE)
orden_mod <- c("snaive", "arima", "ets", "rf", "xgb", "comb")

# Cuadro 1: promedios anuales ---------------------------------------------------------
a <- desc$anual
l <- c("\\begin{tabular}{lrrr}", "\\toprule",
       "Año & Promedio (miles) & Var. del promedio (\\%) & Var. dic./dic. (\\%) \\\\", "\\midrule")
for (i in seq_len(nrow(a))) {
  et <- if (a$n[i] < 12) sprintf("%d (ene.-%s)", a$anio[i], tolower(meses_es[desc$mes_ult])) else as.character(a$anio[i])
  l <- c(l, sprintf("%s & %s & %s & %s \\\\", et, f(a$promedio[i], 0), f(a$var_prom[i]), f(a$var_dic[i])))
}
escribir(c(l, "\\bottomrule", "\\end{tabular}"), "cuadro1_anual.tex")

# Cuadro 3: errores fuera de muestra ----------------------------------------------------
m <- val$metricas; mp <- val$metricas_prom
panel_err <- function(var, titulo, d) {
  out <- sprintf("\\multicolumn{6}{l}{\\textit{%s}} \\\\", titulo)
  mejor <- sapply(c(horizontes_tabla, 0), function(hh) {
    v <- if (hh == 0) mp[[var]] else m[h == hh][[var]]
    mods <- if (hh == 0) mp$modelo else m[h == hh]$modelo
    mods[which.min(v)]
  })
  for (mo in orden_mod) {
    vals <- c(sapply(horizontes_tabla, function(hh) m[h == hh & modelo == mo][[var]]), mp[modelo == mo][[var]])
    txt <- f(vals, d)
    txt <- ifelse(mejor == mo, sprintf("\\textbf{%s}", txt), txt)
    out <- c(out, sprintf("\\quad %s & %s \\\\", etiquetas[mo], paste(txt, collapse = " & ")))
  }
  out
}
l <- c("\\begin{tabular}{lrrrrr}", "\\toprule",
       "Modelo & $h=1$ & $h=3$ & $h=6$ & $h=12$ & Promedio 1-12 \\\\", "\\midrule",
       panel_err("rmse", "A. Raíz del error cuadrático medio (miles de puestos)", 1), "\\addlinespace",
       panel_err("mape", "B. Error porcentual absoluto medio (\\%)", 2), "\\addlinespace",
       panel_err("mase", "C. Error absoluto medio escalado (MASE)", 2),
       "\\bottomrule", "\\end{tabular}")
escribir(l, "cuadro3_errores.tex")

# Cuadro 4: Diebold-Mariano frente a ARIMA ------------------------------------------------
dm <- val$dm
estrellas <- function(p) ifelse(is.na(p), "", ifelse(p < 0.01, "$^{***}$", ifelse(p < 0.05, "$^{**}$", ifelse(p < 0.1, "$^{*}$", ""))))
l <- c("\\begin{tabular}{lrrrr}", "\\toprule",
       "Modelo & $h=1$ & $h=3$ & $h=6$ & $h=12$ \\\\", "\\midrule")
for (mo in setdiff(orden_mod, "arima")) {
  cel <- sapply(horizontes_tabla, function(hh) {
    r <- dm[h == hh & modelo == mo]
    sprintf("%s%s (%s)", f(r$ratio_rmse_arima, 2), estrellas(r$p_vs_arima), f(r$p_vs_arima, 3))
  })
  l <- c(l, sprintf("%s & %s \\\\", etiquetas[mo], paste(cel, collapse = " & ")))
}
escribir(c(l, "\\bottomrule", "\\end{tabular}"), "cuadro4_dm.tex")

# Cuadro 5: robustez ----------------------------------------------------------------------
esc <- c(principal = "A. Especificación principal", desde2018 = "B. Estimación desde enero de 2018",
         sin_correccion = "C. Sin interpolar la pandemia")
l <- c("\\begin{tabular}{lrrrrr}", "\\toprule",
       "Modelo & $h=1$ & $h=3$ & $h=6$ & $h=12$ & Promedio 1-12 \\\\", "\\midrule")
for (e in names(esc)) {
  l <- c(l, sprintf("\\multicolumn{6}{l}{\\textit{%s}} \\\\", esc[e]))
  r <- rob[escenario == e]
  mejor <- sapply(c(as.character(horizontes_tabla), "prom"), function(hh) r[h == hh][which.min(rmse), modelo])
  for (mo in orden_mod) {
    vals <- sapply(c(as.character(horizontes_tabla), "prom"), function(hh) r[h == hh & modelo == mo, rmse])
    txt <- f(vals, 1); txt <- ifelse(mejor == mo, sprintf("\\textbf{%s}", txt), txt)
    l <- c(l, sprintf("\\quad %s & %s \\\\", etiquetas[mo], paste(txt, collapse = " & ")))
  }
  if (e != "sin_correccion") l <- c(l, "\\addlinespace")
}
escribir(c(l, "\\bottomrule", "\\end{tabular}"), "cuadro5_robustez.tex")

# Cuadro 6: pronóstico final -------------------------------------------------------------
pf <- pfin$pf
l <- c("\\begin{tabular}{lrrrrrcr}", "\\toprule",
       "Mes & ARIMA & ETS & RF & XGBoost & Combinación & Intervalo al 80\\% & Var. anual (\\%) \\\\", "\\midrule")
for (i in seq_len(nrow(pf))) {
  mes_txt <- sprintf("%s %d", meses_es[month(pf$fecha[i])], year(pf$fecha[i]))
  l <- c(l, sprintf("%s & %s & %s & %s & %s & %s & [%s; %s] & %s \\\\", mes_txt,
                    f(pf$arima[i], 0), f(pf$ets[i], 0), f(pf$rf[i], 0), f(pf$xgb[i], 0),
                    f(pf$comb[i], 0), f(pf$lo80[i], 0), f(pf$hi80[i], 0), f(pf$var_anual[i])))
}
escribir(c(l, "\\bottomrule", "\\end{tabular}"), "cuadro6_pronostico.tex")

# Anexo: hiperparámetros -------------------------------------------------------------------
rr <- hp$res_rf[order(rmse_log)]; rx <- hp$res_xgb[order(rmse_log)][1:10]
l <- c("\\begin{tabular}{lrrrr}", "\\toprule",
       "Configuración & & & & RECM del log. ($\\times 100$) \\\\", "\\midrule",
       "\\multicolumn{5}{l}{\\textit{A. Random Forest (500 árboles)}} \\\\",
       "\\quad & \\texttt{mtry} & \\texttt{min.node.size} & & \\\\")
for (i in seq_len(nrow(rr))) l <- c(l, sprintf("\\quad %s & %d & %d & & %s \\\\", ifelse(i == 1, "Elegida", ""),
                                               rr$mtry[i], rr$min.node.size[i], f(100 * rr$rmse_log[i], 3)))
l <- c(l, "\\addlinespace", "\\multicolumn{5}{l}{\\textit{B. XGBoost (10 mejores de 36 configuraciones)}} \\\\",
       "\\quad & \\texttt{max\\_depth} & \\texttt{eta} & \\texttt{nrounds} & \\\\")
for (i in seq_len(nrow(rx))) l <- c(l, sprintf("\\quad %s & %d & %s & %d & %s \\\\", ifelse(i == 1, "Elegida", ""),
                                               rx$max_depth[i], f(rx$eta[i], 2), rx$nrounds[i], f(100 * rx$rmse_log[i], 3)))
escribir(c(l, "\\bottomrule", "\\end{tabular}"), "cuadro_anexo_hiper.tex")

# Anexo: cobertura de los intervalos ------------------------------------------------------
cb <- val$cobertura
l <- c("\\begin{tabular}{llrrr}", "\\toprule",
       "Modelo & Horizonte & Cobertura 80\\% & Cobertura 95\\% & Pronósticos \\\\", "\\midrule")
for (mo in c("arima", "ets")) for (tr in c("1-3", "4-6", "7-12")) {
  r <- cb[modelo == mo & tramo == tr]
  l <- c(l, sprintf("%s & %s meses & %s & %s & %d \\\\", ifelse(tr == "1-3", etiquetas[mo], ""), tr, f(r$cob80), f(r$cob95), r$n))
}
escribir(c(l, "\\bottomrule", "\\end{tabular}"), "cuadro_anexo_cobertura.tex")

# Cifras para el texto ---------------------------------------------------------------------
ult <- max(serie$fecha)
s <- copy(serie)[, var_anual := 100 * (puestos / shift(puestos, 12) - 1)]
mp <- val$metricas_prom; m <- val$metricas
ord_prom <- mp[order(rmse)]
cifras <- c(
  sprintf("\\newcommand{\\nMeses}{%d}", nrow(serie)),
  sprintf("\\newcommand{\\ultMes}{%s de %d}", c("enero","febrero","marzo","abril","mayo","junio","julio","agosto","setiembre","octubre","noviembre","diciembre")[month(ult)], year(ult)),
  sprintf("\\newcommand{\\ultValor}{%s}", f(s[fecha == ult, puestos], 0)),
  sprintf("\\newcommand{\\ultVar}{%s}", f(s[fecha == ult, var_anual])),
  sprintf("\\newcommand{\\caidaCovid}{%s}", f(abs(s[covid == TRUE, min(var_anual)]))),
  sprintf("\\newcommand{\\promDosMilQuince}{%s}", f(desc$anual[anio == 2015, promedio], 0)),
  sprintf("\\newcommand{\\promDosMilVeinticinco}{%s}", f(desc$anual[anio == 2025, promedio], 0)),
  sprintf("\\newcommand{\\varDosMilVeinticinco}{%s}", f(desc$anual[anio == 2025, var_prom])),
  sprintf("\\newcommand{\\varDosMilVeintitres}{%s}", f(desc$anual[anio == 2023, var_prom])),
  sprintf("\\newcommand{\\varDosMilVeinticuatro}{%s}", f(desc$anual[anio == 2024, var_prom])),
  sprintf("\\newcommand{\\estMarzo}{%s}", f(desc$estac[mes == 3, factor])),
  sprintf("\\newcommand{\\estFebrero}{%s}", f(abs(desc$estac[mes == 2, factor]))),
  sprintf("\\newcommand{\\estJunio}{%s}", f(abs(desc$estac[mes == 6, factor]))),
  sprintf("\\newcommand{\\nOrigenes}{%d}", length(origenes_prueba)),
  sprintf("\\newcommand{\\escalaMase}{%s}", f(val$escala_mase)),
  sprintf("\\newcommand{\\rfMtry}{%d}", as.integer(hp$par_rf$mtry)),
  sprintf("\\newcommand{\\rfNodo}{%d}", as.integer(hp$par_rf$min.node.size)),
  sprintf("\\newcommand{\\xgbProf}{%d}", as.integer(hp$par_xgb$max_depth)),
  sprintf("\\newcommand{\\xgbEta}{%s}", f(hp$par_xgb$eta, 2)),
  sprintf("\\newcommand{\\xgbRondas}{%d}", as.integer(hp$par_xgb$nrounds)),
  sprintf("\\newcommand{\\pronDic}{%s}", f(pfin$pf[month(fecha) == 12, comb], 0)),
  sprintf("\\newcommand{\\pronDicVar}{%s}", f(pfin$pf[month(fecha) == 12, var_anual])),
  sprintf("\\newcommand{\\pronSet}{%s}", f(pfin$pf[h == 12, comb], 0)),
  sprintf("\\newcommand{\\pronSetVar}{%s}", f(pfin$pf[h == 12, var_anual])),
  sprintf("\\newcommand{\\pronSetLo}{%s}", f(pfin$pf[h == 12, lo80], 0)),
  sprintf("\\newcommand{\\pronSetHi}{%s}", f(pfin$pf[h == 12, hi80], 0)),
  sprintf("\\newcommand{\\promDosMilVeintiseis}{%s}", f(pfin$p2026, 0)),
  sprintf("\\newcommand{\\varDosMilVeintiseis}{%s}", f(pfin$var_2026)),
  sprintf("\\newcommand{\\sesgoPct}{%s}", f(val$largo[modelo == "comb", 100 * mean((real - pron) / real)])),
  sprintf("\\newcommand{\\sesgoDoceArima}{%s}", f(m[h == 12 & modelo == "arima", sesgo], 0)),
  sprintf("\\newcommand{\\sesgoDoceComb}{%s}", f(m[h == 12 & modelo == "comb", sesgo], 0)),
  sprintf("\\newcommand{\\sesgoUnoComb}{%s}", f(m[h == 1 & modelo == "comb", sesgo], 0)),
  sprintf("\\newcommand{\\difRfArima}{%s}", f(100 * (mp[modelo == "rf", rmse] / mp[modelo == "arima", rmse] - 1), 0)),
  sprintf("\\newcommand{\\difXgbArima}{%s}", f(100 * (mp[modelo == "xgb", rmse] / mp[modelo == "arima", rmse] - 1), 0)),
  sprintf("\\newcommand{\\pronSetLoVar}{%s}", f(100 * (pfin$pf[h == 12, lo80] / pfin$pf[h == 12, base] - 1))),
  sprintf("\\newcommand{\\pronSetHiVar}{%s}", f(100 * (pfin$pf[h == 12, hi80] / pfin$pf[h == 12, base] - 1))),
  sprintf("\\newcommand{\\ordenArima}{%s}", pfin$orden_arima),
  sprintf("\\newcommand{\\modeloEts}{%s}", pfin$modelo_ets)
)
for (mo in orden_mod) {
  nm <- c(snaive = "Snaive", arima = "Arima", ets = "Ets", rf = "Rf", xgb = "Xgb", comb = "Comb")[mo]
  cifras <- c(cifras,
    sprintf("\\newcommand{\\rmseUno%s}{%s}", nm, f(m[h == 1 & modelo == mo, rmse])),
    sprintf("\\newcommand{\\rmseDoce%s}{%s}", nm, f(m[h == 12 & modelo == mo, rmse])),
    sprintf("\\newcommand{\\rmseProm%s}{%s}", nm, f(mp[modelo == mo, rmse])),
    sprintf("\\newcommand{\\mapeUno%s}{%s}", nm, f(m[h == 1 & modelo == mo, mape], 2)),
    sprintf("\\newcommand{\\mapeDoce%s}{%s}", nm, f(m[h == 12 & modelo == mo, mape], 2)),
    sprintf("\\newcommand{\\mapeProm%s}{%s}", nm, f(mp[modelo == mo, mape], 2)))
}
escribir(cifras, "cifras.tex")
cat("Tablas y cifras exportadas a", ruta_tablas, "\n")
