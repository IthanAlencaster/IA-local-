# =============================================================
# probar_ajuste_casos.R — ajuste probado para P3 (abstención indebida), NO adoptado.
# Agrega a INSTRUCCIONES una regla para aplicar la norma del pasaje a casos concretos
# o hipotéticos. Resultado: P3 sigue absteniéndose y P2 pasa de correcta a abstención
# (correctas 3/5 vs 4/5 de resultados_FINAL.csv); N1-N3 sin cambio. Salida: resultados_v6_casos.csv
# =============================================================
suppressMessages({source("asistente.R"); source("calificar.R")})
REGLA_CASOS <- paste(
  "If the question describes a concrete or hypothetical case (for example a specific person, vehicle, amount or situation),",
  "find the rule in the passages that applies to that case and use it to answer, explaining which rule applies and citing it;",
  "do not reply that there is no information when a passage contains the applicable rule.")
INSTRUCCIONES <- paste(INSTRUCCIONES, REGLA_CASOS)
col <- cargar_coleccion(mostrar = FALSE)
evaluar(col, "preguntas.csv", "resultados_v6_casos.csv")
calificar("resultados_v6_casos.csv", corpus_df = col$fragmentos, reglas = REGLAS_CDMX)
r <- read_csv("resultados_v6_casos.csv", show_col_types = FALSE)
for (i in seq_len(nrow(r))) cat(sprintf("\n%s | sim=%.3f filtro=%s evid=%s citas=%s | auto: %s %s\n   %s\n", r$id[i], r$mejor_similitud[i],
  r$filtrado_por_umbral[i], r$evidencia_recuperada[i], r$citas[i], r$correcta_y_respaldada[i], r$diagnostico[i], gsub("\n", " ", r$respuesta_real[i])))
f <- read_csv("resultados_FINAL.csv", show_col_types = FALSE)
cnt <- function(x) { p <- x[!is.na(x$ids_esperados), ]; n <- x[is.na(x$ids_esperados), ]
  sprintf("evidencia %d/5 | correctas %d/5 | abstenciones %d/3", sum(p$evidencia_recuperada), sum(p$correcta_y_respaldada), sum(n$abstuvo)) }
cat("\nFINAL (v5 CDMX):", cnt(f), "\nv6 casos:       ", cnt(r), "\n")
cat("Pasajes recuperados iguales:", identical(f$ids_recuperados, r$ids_recuperados), "\n")
