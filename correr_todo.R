# =============================================================
# correr_todo.R — reproduce el asistente de tránsito CDMX de principio a fin
# Uso (desde la carpeta del proyecto):   Rscript correr_todo.R
# Qué hace:
#   1. Revisa paquetes de R, Ollama, modelos y los 3 PDFs
#   2. Borra la caché de embeddings de los 3 PDFs y la recalcula (extracción,
#      limpieza, fragmentos y embeddings desde cero)
#   3. Compara los fragmentos con corpus_cdmx.csv (o lo crea si no existe)
#   4. Recalcula el umbral con las preguntas de práctica y lo compara con UMBRAL
#   5. Corre evaluar() -> resultados_reproduccion.csv (calificación automática)
#   6. Repite la prueba controlada con P1 y la compara con controlada_P1_*.txt
#   7. Compara contra resultados_FINAL.csv (que tiene la revisión manual)
#   8. Guarda el entorno en entorno.txt
# No sobrescribe resultados_FINAL.csv ni controlada_P1_*.txt.
# =============================================================

paso <- function(...) cat("\n==========", ..., "==========\n")
ok <- c()

# ---------- 1. Requisitos ----------
paso("1. Requisitos")
pkgs <- c("httr2", "jsonlite", "readr", "dplyr", "digest", "pdftools", "tidyr")
falta <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(falta)) stop("Faltan paquetes de R. Instálalos con:\n  install.packages(c(",
                        paste0('"', falta, '"', collapse = ", "), "))")
suppressMessages(source("asistente.R"))
suppressMessages(source("calificar.R"))
version_ollama <- tryCatch(request(paste0(OLLAMA, "/api/version")) |> req_perform() |> resp_body_json(),
  error = function(e) stop("Ollama no responde en ", OLLAMA, ". Abre la app de Ollama y vuelve a intentar."))
modelos <- request(paste0(OLLAMA, "/api/tags")) |> req_perform() |> resp_body_json()
nombres <- vapply(modelos$models, `[[`, "", "name")
necesarios <- c(paste0(MODELO_EMB, ":latest"), MODELO_CHAT)
if (!all(necesarios %in% nombres)) stop("Faltan modelos. En la terminal:\n  ollama pull ",
                                        paste(sub(":latest", "", setdiff(necesarios, nombres)), collapse = "\n  ollama pull "))
if (!all(file.exists(COLECCION$ruta))) stop("Faltan PDFs en documentos/: ",
                                            paste(COLECCION$ruta[!file.exists(COLECCION$ruta)], collapse = ", "))
cat("Paquetes, Ollama", version_ollama$version, ", modelos y los 3 PDFs: OK\n")

# ---------- 2. Caché y embeddings desde cero ----------
paso("2. Extracción, fragmentos y embeddings desde cero")
huellas <- vapply(COLECCION$ruta, function(r) digest(file = r, algo = "md5"), "")
viejos <- list.files(CACHE_DIR, pattern = paste0("^(", paste(huellas, collapse = "|"), ")_"), full.names = TRUE)
if (length(viejos)) { file.remove(viejos); cat("Borré", length(viejos), "archivos de caché\n") }
col <- cargar_coleccion()
cat("Configuración: embeddings =", MODELO_EMB, "| chat =", MODELO_CHAT, "| K =", K, "| umbral =", UMBRAL,
    "| opciones =", paste(names(OPCIONES), OPCIONES, sep = "=", collapse = ", "), "\n")

# ---------- 3. Fragmentos ----------
paso("3. Fragmentos vs corpus_cdmx.csv")
fr <- col$fragmentos |> select(id, documento, seccion, pag_ini, pag_fin, con_tabla, fuente, texto)
if (file.exists("corpus_cdmx.csv")) {
  ant <- read_csv("corpus_cdmx.csv", show_col_types = FALSE)
  ok["fragmentos"] <- identical(ant$id, fr$id) && identical(ant$texto, fr$texto) && identical(ant$fuente, fr$fuente)
  cat("Fragmentos idénticos a corpus_cdmx.csv:", ok["fragmentos"], "(", nrow(fr), "fragmentos )\n")
} else { write_csv(fr, "corpus_cdmx.csv"); cat("Creé corpus_cdmx.csv con", nrow(fr), "fragmentos\n") }

# ---------- 4. Umbral ----------
paso("4. Calibración del umbral (preguntas de práctica)")
salida_cal <- capture.output(source("calibrar_umbral.R", local = new.env()))
umbral_rep <- as.numeric(sub(".*UMBRAL ELEGIDO = ([0-9.]+).*", "\\1", grep("UMBRAL ELEGIDO", salida_cal, value = TRUE)))
ok["umbral"] <- isTRUE(all.equal(umbral_rep, UMBRAL))
cat("Umbral recalculado:", umbral_rep, "| configurado en asistente.R:", UMBRAL, "| igual:", ok["umbral"], "\n")

# ---------- 5. Evaluación ----------
paso("5. Evaluación (8 preguntas)")
evaluar(col, "preguntas.csv", "resultados_reproduccion.csv")
calificar("resultados_reproduccion.csv", corpus_df = col$fragmentos, reglas = REGLAS_CDMX)
b <- read_csv("resultados_reproduccion.csv", show_col_types = FALSE)
p <- b[!is.na(b$ids_esperados), ]; n <- b[is.na(b$ids_esperados), ]
cat(sprintf("Calificación automática: evidencia %d/%d | correctas y respaldadas %d/%d | abstenciones %d/%d\n",
            sum(p$evidencia_recuperada), nrow(p), sum(p$correcta_y_respaldada), nrow(p), sum(n$abstuvo), nrow(n)))
cat("(La calificación automática no sustituye la revisión manual: ver resultados_FINAL.csv)\n")

# ---------- 6. Prueba controlada ----------
paso("6. Prueba controlada con P1")
p1 <- read_csv("preguntas.csv", show_col_types = FALSE)$pregunta[1]
x <- prueba_controlada(col, p1, c("RT-p021-a"), "controlada_P1_reproduccion")
for (v in c("CON", "SIN")) {
  a1 <- paste0("controlada_P1_", v, "_evidencia.txt"); a2 <- paste0("controlada_P1_reproduccion_", v, "_evidencia.txt")
  if (file.exists(a1)) { ok[paste0("controlada_", v)] <- identical(readLines(a1), readLines(a2))
                         cat(v, "evidencia idéntica a", a1, ":", ok[paste0("controlada_", v)], "\n") }
}

# ---------- 7. Comparación con los resultados finales ----------
paso("7. Comparación con resultados_FINAL.csv")
if (file.exists("resultados_FINAL.csv")) {
  a <- read_csv("resultados_FINAL.csv", show_col_types = FALSE)
  cols <- c("id", "ids_recuperados", "mejor_similitud", "filtrado_por_umbral", "respuesta_real", "citas", "abstuvo")
  iguales <- mapply(function(x, y) identical(as.character(x), as.character(y)), a[cols], b[cols])
  print(iguales); ok["resultados"] <- all(iguales)
}
cat("\nResumen de verificaciones:\n"); print(ok)
if (length(ok) && all(ok)) cat("REPRODUCCIÓN EXACTA: mismos fragmentos, umbral, pasajes, respuestas y citas.\n") else
  cat("Hay diferencias: revisa las verificaciones marcadas FALSE.\n")

# ---------- 8. Entorno ----------
paso("8. Entorno -> entorno.txt")
ollama_bin <- Sys.which("ollama")
lista <- if (nzchar(ollama_bin)) system2(ollama_bin, "list", stdout = TRUE) else nombres
detalle <- vapply(modelos$models, function(m) sprintf("%s  digest=%s  tamaño=%.2f GB", m$name, m$digest, m$size / 1e9), "")
writeLines(c(
  paste("Fecha:", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")),
  paste("Sistema:", Sys.info()[["sysname"]], Sys.info()[["release"]], Sys.info()[["machine"]]),
  "", paste("Ollama versión:", version_ollama$version), "", "ollama list:", lista,
  "", "Digests completos de los modelos:", detalle,
  "", "Documentos:", sprintf("  %s  %s  md5=%s", COLECCION$prefijo, COLECCION$ruta, huellas),
  "", "Configuración del asistente:",
  paste0("  MODELO_CHAT = ", MODELO_CHAT), paste0("  MODELO_EMB  = ", MODELO_EMB),
  paste0("  K = ", K), paste0("  UMBRAL = ", UMBRAL), paste0("  TAM = ", TAM, ", TRASLAPE = ", TRASLAPE),
  paste0("  OPCIONES = ", paste(names(OPCIONES), OPCIONES, sep = "=", collapse = ", ")),
  paste0("  Fragmentos = ", nrow(fr), " (", paste(table(sub("-.*", "", fr$id)), names(table(sub("-.*", "", fr$id))), collapse = ", "), ")"),
  "", "sessionInfo():", capture.output(sessionInfo())
), "entorno.txt")
cat("Listo. Revisa entorno.txt\n")
