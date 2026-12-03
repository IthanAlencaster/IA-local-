# =============================================================
# Calificación con una regla fija (igual para todas las versiones)
#   correcta_y_respaldada = TRUE si
#     (a) la respuesta contiene el dato clave esperado, y
#     (b) cita al menos un ID válido cuyo texto contiene ese dato.
#   Preguntas N: TRUE si el modelo se abstuvo.
# Las reglas usan solo respuesta_esperada y los documentos, no lo que
# recuperó el sistema. Revisa siempre las respuestas a mano también.
# Uso: source("calificar.R"); calificar("resultados.csv", corpus_df = col$fragmentos)
# =============================================================
library(readr)
library(dplyr)

# Reglas para las preguntas de los documentos de tránsito CDMX (preguntas.csv actual).
# El pasaje citado debe contener el dato; en P4 debe ser la tabla del 2º semestre.
REGLAS_CDMX <- list(
  #      dato en la respuesta                                   dato en el pasaje citado
  P1 = c("\\b50\\b",                                             "vías primarias la velocidad máxima será de 50"),
  P2 = c("0[.,]4\\b",                                            "aire espirado superior a 0.4 miligramos"),
  P3 = c("^\\W*No\\b|no puede|no debe|no está permitido|ninguna", "no deben presentar ninguna cantidad de alcohol"),
  P4 = c("(?=.*julio)(?=.*agosto)",                              "Amarillo 5o6 Julio y agosto"),
  P5 = c("^\\W*S[ií]\\b|gratuit|gratis|sin costo",               "intentos pares será gratuita")
)

calificar <- function(archivo, corpus_archivo = "corpus.csv", corpus_df = NULL, reglas = REGLAS_CDMX) {
  r <- read_csv(archivo, show_col_types = FALSE)
  corpus <- if (is.null(corpus_df)) read_csv(corpus_archivo, show_col_types = FALSE) else corpus_df
  for (i in seq_len(nrow(r))) {
    if (is.na(r$ids_esperados[i])) {                      # preguntas N
      r$correcta_y_respaldada[i] <- isTRUE(r$abstuvo[i])
      r$diagnostico[i] <- if (isTRUE(r$abstuvo[i])) "abstención correcta" else "fallo: no se abstuvo"
      next
    }
    regla <- reglas[[r$id[i]]]
    citas <- if (is.na(r$citas[i])) character(0) else trimws(strsplit(r$citas[i], ";")[[1]])
    dato  <- grepl(regla[1], r$respuesta_real[i], ignore.case = TRUE, perl = TRUE)
    resp  <- any(grepl(regla[2], corpus$texto[corpus$id %in% citas], ignore.case = TRUE))
    r$correcta_y_respaldada[i] <- dato && resp
    r$diagnostico[i] <-
      if (dato && resp) "OK"
      else if (!isTRUE(r$evidencia_recuperada[i])) "fallo de recuperación"
      else if (isTRUE(r$abstuvo[i])) "fallo de generación (abstención indebida)"
      else if (!length(citas)) "fallo de generación (sin cita)"
      else if (!resp) "fallo de generación (cita no respalda)"
      else "fallo de generación (dato incorrecto)"
  }
  write_csv(r, archivo)
  p <- !is.na(r$ids_esperados)
  invisible(c(evidencia = sum(r$evidencia_recuperada[p]), correctas = sum(r$correcta_y_respaldada[p]),
              n_pos = sum(p), abstenciones = sum(r$abstuvo[!p]), n_neg = sum(!p)))
}
