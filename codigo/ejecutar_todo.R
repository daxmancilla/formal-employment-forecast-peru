# =============================================================================
# ejecutar_todo.R: ejecuta el análisis completo en orden
# Uso, desde la carpeta codigo/:  Rscript ejecutar_todo.R
# Tarda alrededor de una hora con 4 núcleos (la mayor parte en 04 y 05).
# =============================================================================

rscript <- file.path(R.home("bin"), "Rscript")
pasos <- list(
  "01_preparar_datos.R",
  "02_descriptivos.R",
  "04_ajuste_hiperparametros.R",
  c("05_validacion_movil.R", "principal"),
  c("05_validacion_movil.R", "desde2018"),
  c("05_validacion_movil.R", "sin_correccion"),
  "06_robustez.R",
  "07_pronostico_final.R",
  "08_tablas_latex.R"
)
for (p in pasos) {
  message("== ", paste(p, collapse = " "))
  if (system2(rscript, p) != 0) stop("Error en ", paste(p, collapse = " "))
}
