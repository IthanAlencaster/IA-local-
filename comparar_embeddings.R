# =============================================================
# comparar_embeddings.R — nomic-embed-text vs bge-m3 sobre los 3 documentos (en español)
# Mide SOLO la recuperación (no llama al modelo de chat):
#   - en qué lugar del ranking queda el primer fragmento correcto
#   - cuántas veces está entre los K = 4 primeros
#   - en P4, si el fragmento del semestre correcto (V2) queda por encima del de V1
#   - separación entre preguntas con y sin respuesta (mejor similitud)
# Preguntas: las 5 con respuesta de preguntas.csv y las 5 de práctica con respuesta;
# las sin respuesta de ambos archivos para la separación.
# =============================================================
suppressMessages(source("asistente.R"))

frags_con <- function(fr, patron) fr$id[grepl(patron, fr$texto, perl = TRUE)]
preg <- read_csv("preguntas.csv", show_col_types = FALSE)
prac <- read_csv("preguntas_practica.csv", show_col_types = FALSE)

filas <- list(); detalle <- list()
for (modelo in c("nomic-embed-text", "bge-m3")) {
  col <- cargar_coleccion(modelo = modelo, mostrar = FALSE)
  fr <- col$fragmentos
  casos <- bind_rows(
    tibble(id = preg$id, conjunto = "evaluación", pregunta = preg$pregunta, esperados = strsplit(coalesce(preg$ids_esperados, ""), ";")),
    tibble(id = prac$id, conjunto = "práctica", pregunta = prac$pregunta,
           esperados = lapply(prac$frase_en_texto, function(f) if (is.na(f)) character(0) else frags_con(fr, f))))
  for (i in seq_len(nrow(casos))) {
    r <- buscar(col, casos$pregunta[i], k = nrow(fr))
    esp <- casos$esperados[[i]]; esp <- esp[nzchar(esp)]
    detalle[[length(detalle) + 1]] <- tibble(
      modelo = modelo, conjunto = casos$conjunto[i], id = casos$id[i], con_respuesta = length(esp) > 0,
      rango = if (length(esp)) min(match(esp, r$id)) else NA_integer_,
      top1 = r$id[1], mejor_similitud = round(r$similitud[1], 4),
      rango_tabla_V1 = if (casos$id[i] == "P4") min(match(c("V1-p011-b"), r$id)) else NA_integer_)
  }
}
detalle <- bind_rows(detalle)
write_csv(detalle, "comparacion_embeddings_detalle.csv")

resumen <- detalle |> group_by(modelo) |> summarise(
  en_top4_de_10 = sum(rango[con_respuesta] <= K),
  rango_medio = round(mean(rango[con_respuesta]), 1),
  rangos_P1_P5 = paste(rango[conjunto == "evaluación" & con_respuesta], collapse = ", "),
  rangos_A1_A5 = paste(rango[conjunto == "práctica" & con_respuesta], collapse = ", "),
  P4_V2_antes_que_V1 = rango[id == "P4"] < rango_tabla_V1[id == "P4"],
  sim_min_con = round(min(mejor_similitud[con_respuesta]), 3),
  sim_max_sin = round(max(mejor_similitud[!con_respuesta]), 3),
  separacion = round(min(mejor_similitud[con_respuesta]) - max(mejor_similitud[!con_respuesta]), 3))
write_csv(resumen, "comparacion_embeddings.csv")
print(as.data.frame(resumen))
cat("\nDetalle por pregunta:\n")
print(as.data.frame(detalle |> select(modelo, id, rango, top1, mejor_similitud) |>
                      tidyr::pivot_wider(names_from = modelo, values_from = c(rango, top1, mejor_similitud))))
