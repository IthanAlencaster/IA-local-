# =============================================================
# asistente.R — Asistente RAG sobre los documentos de tránsito de la CDMX
#   RT = Reglamento de Tránsito de la CDMX (última reforma 10/10/2025)
#   V1 = Programa de Verificación Vehicular Obligatoria, 1er semestre 2026
#   V2 = Programa de Verificación Vehicular Obligatoria, 2º semestre 2026
# Responde cualquier pregunta citando los fragmentos que usa; si el dato no
# está, responde con la frase SIN_INFO.
#
# Uso:
#   source("asistente.R")
#   col <- cargar_coleccion()                 # los 3 PDFs de documentos/
#   responder(col, "¿Cuál es la velocidad máxima en vías primarias?")
#   ver_fragmento(col, "RT-p021-a")
#   preguntar_en_vivo(col)                    # chat en la consola
# =============================================================

library(httr2)
library(jsonlite)
library(readr)
library(dplyr)
library(digest)

# ---------- Configuración ----------
OLLAMA      <- "http://localhost:11434"
MODELO_EMB  <- "bge-m3"        # elegido con comparar_embeddings.R (vs nomic-embed-text)
MODELO_CHAT <- "llama3.2:3b"
K           <- 4               # fragmentos que se mandan al modelo
OPCIONES    <- list(temperature = 0, seed = 42, num_ctx = 8192)
TAM         <- 250             # palabras por fragmento (200-300; más si contiene una tabla completa)
TRASLAPE    <- 50              # palabras que comparten dos fragmentos seguidos
UMBRAL      <- 0.45            # similitud mínima del mejor fragmento (calibrar_umbral.R, bge-m3)
SIN_INFO    <- "No cuento con la información necesaria en los documentos para responder; necesito información adicional."
CACHE_DIR   <- "cache"
VERSION_EXTRACCION <- "x3"     # súbela si cambia cómo se extrae o limpia el texto (invalida la caché)

COLECCION <- tibble::tribble(
  ~ruta,                                            ~prefijo, ~nombre,
  "documentos/RGTO_TRANSITO_CDMX_10_10_2025.pdf",   "RT",     "Reglamento de Tránsito de la Ciudad de México (última reforma 10/10/2025)",
  "documentos/gocdmx-26-01-02-dgca.pdf",            "V1",     "Programa de Verificación Vehicular Obligatoria CDMX, 1er semestre 2026",
  "documentos/GOCDMX_26-07-01_DGCA.pdf",            "V2",     "Programa de Verificación Vehicular Obligatoria CDMX, 2º semestre 2026"
)

# Reglas en inglés (idioma neutro para el modelo); el idioma de la respuesta lo fija orden_idioma().
INSTRUCCIONES <- paste(
  "You answer questions using ONLY the passages provided. They come from one or more documents.",
  "Each passage starts with its ID in square brackets, for example [RT-p021-a], followed by its source in parentheses:",
  "document name, article or section, and page.",
  "Some documents are very similar (for example, the same program for different semesters):",
  "check that the passage belongs to the document, year or period the question asks about.",
  "After each claim, cite the ID of the passage that supports it, copied exactly and in square brackets.",
  "Cite ONLY with those IDs. Never cite articles, tables or page numbers on their own.",
  "Every answer must include at least one citation with a passage ID.",
  "Do not use outside knowledge and do not make up facts.",
  "Always answer in the same language as the question.",
  paste0("If the passages do not contain the information needed to answer, reply exactly: '", SIN_INFO, "' (no citation)."),
  "Be brief."
)

# ---------- 1. Embeddings ----------
prefijo_modelo <- function(modelo, tipo) {       # nomic-embed-text necesita prefijos; bge-m3 no
  if (!grepl("nomic", modelo)) return("")
  if (tipo == "doc") "search_document: " else "search_query: "
}

embed_textos <- function(textos, modelo = MODELO_EMB, lote = 32) {
  grupos <- split(textos, ceiling(seq_along(textos) / lote))
  partes <- lapply(grupos, function(g) {
    resp <- request(paste0(OLLAMA, "/api/embed")) |>
      req_body_json(list(model = modelo, input = as.list(g))) |>
      req_retry(max_tries = 3, backoff = \(i) 5,
                is_transient = \(r) resp_status(r) %in% c(400, 429, 500, 503)) |>
      req_perform() |>
      resp_body_json()
    do.call(rbind, lapply(resp$embeddings, unlist))
  })
  do.call(rbind, partes)
}

normalizar <- function(M) M / sqrt(rowSums(M^2))

# ---------- 2. Texto por página (con detección de dos columnas) ----------
reordenar_columnas <- function(d, ancho) {
  if (is.null(d) || nrow(d) < 80) return(NULL)
  centro <- ancho / 2
  cruzan <- mean(d$x < centro - 5 & d$x + d$width > centro + 5)
  izq <- mean(d$x + d$width <= centro + 5)
  if (cruzan > 0.02 || izq < 0.25 || izq > 0.75) return(NULL)
  d$col <- ifelse(d$x + d$width / 2 < centro, 1, 2)
  d$fila <- round(d$y / 3)
  huecos <- sapply(split(d, d$fila), function(f) {
    a <- f[f$col == 1, ]; b <- f[f$col == 2, ]
    if (!nrow(a) || !nrow(b)) return(NA)
    min(b$x) - max(a$x + a$width)
  })
  huecos <- huecos[!is.na(huecos)]
  if (length(huecos) < 10 || median(huecos) < 12) return(NULL)
  d <- d[order(d$col, d$fila, d$x), ]
  lineas <- tapply(d$text, paste(d$col, sprintf("%06d", d$fila)), paste, collapse = " ")
  paste(lineas[order(names(lineas))], collapse = "\n")
}

paginas_crudas <- function(ruta) {
  ext <- tolower(tools::file_ext(ruta))
  if (ext == "pdf") {
    txt <- suppressMessages(pdftools::pdf_text(ruta))
    datos <- tryCatch(suppressMessages(pdftools::pdf_data(ruta)), error = function(e) NULL)
    anchos <- tryCatch(suppressMessages(pdftools::pdf_pagesize(ruta))$width, error = function(e) NULL)
    if (!is.null(datos) && !is.null(anchos)) for (i in seq_along(txt)) {
      r <- reordenar_columnas(datos[[i]], anchos[i]); if (!is.null(r)) txt[i] <- r
    }
    list(txt = txt, tipo = "p.")
  } else if (ext %in% c("txt", "md")) {
    crudo <- paste(readLines(ruta, encoding = "UTF-8", warn = FALSE), collapse = "\n")
    if (grepl("\f", crudo)) return(list(txt = strsplit(crudo, "\f")[[1]], tipo = "p."))
    l <- strsplit(crudo, "\n")[[1]]                        # sin páginas: bloques de ~400 palabras
    pal <- cumsum(lengths(strsplit(trimws(l), "\\s+")))
    list(txt = unname(tapply(l, ceiling(pmax(pal, 1) / 400), paste, collapse = "\n")), tipo = "bloque")
  } else stop("Formato no soportado: .", ext, " (usa PDF o .txt)")
}

# ---------- 3. Limpieza de ruido ----------
# Número de página impreso: pie con solo un número (Reglamento) o encabezado con el número
# al inicio o al final separado por varios espacios (Gaceta Oficial). Si no hay, el del PDF.
numero_impreso <- function(lineas, i) {
  nb <- lineas[nzchar(trimws(lineas))]
  if (!length(nb)) return(list(n = i, quitar = character(0)))
  ult <- trimws(nb[length(nb)]); pri <- nb[1]
  if (grepl("^[0-9]{1,4}$", ult) && as.integer(ult) < 1500) return(list(n = as.integer(ult), quitar = nb[length(nb)]))
  m <- regmatches(pri, regexec("^\\s*([0-9]{1,4})\\s{2,}\\S", pri))[[1]]
  if (length(m) && as.integer(m[2]) < 1500) return(list(n = as.integer(m[2]), quitar = pri))
  m <- regmatches(pri, regexec("\\S\\s{2,}([0-9]{1,4})\\s*$", pri))[[1]]
  if (length(m) && as.integer(m[2]) < 1500) return(list(n = as.integer(m[2]), quitar = pri))
  list(n = i, quitar = character(0))
}

ES_NOTA_REFORMA <- paste0("^\\s*(Reforma|Adici[oó]n|Adicionad[oa]s?|Derogaci[oó]n|Derogad[oa]s?|Fe de erratas|",
                          "Modificaci[oó]n|P[aá]rrafo|Fracci[oó]n|Inciso|Art[ií]culo)\\b.{0,120}",
                          "publicad[oa]s?\\s+en\\s+la\\s+(GOCDMX|GODF|G\\.?O\\.?|Gaceta)")
norm_linea <- function(x) tolower(gsub("\\s+", " ", trimws(gsub("[0-9°]", "", x))))

lineas_limpias <- function(ruta) {
  cr <- paginas_crudas(ruta)
  pags <- lapply(seq_along(cr$txt), function(i) strsplit(cr$txt[i], "\n")[[1]])
  # Contraportada de la Gaceta (directorio y precios de inserciones): no es parte del documento
  contra <- vapply(pags, function(l) any(grepl("^\\s*DIRECTORIO\\s*$", l)) && any(grepl("^\\s*INSERCIONES\\s*$", l)), TRUE)
  # Encabezados repetidos: líneas (sin dígitos) que aparecen al inicio/fin de >= 30% de las páginas
  bordes <- unlist(lapply(pags, function(l) { nb <- l[nzchar(trimws(l))]; unique(norm_linea(c(head(nb, 3), tail(nb, 3)))) }))
  frec <- table(bordes)
  repetidas <- if (length(pags) >= 5) names(frec)[frec >= 0.3 * length(pags) & nchar(names(frec)) > 3] else character(0)

  filas <- list()
  for (i in seq_along(pags)) {
    if (contra[i]) next
    l <- pags[[i]]
    np <- numero_impreso(l, i)
    l <- l[!l %in% np$quitar]
    l <- l[!norm_linea(l) %in% repetidas]
    # Bloque de notas al pie: desde la primera línea "número" seguida de una nota de reforma
    nb <- which(nzchar(trimws(l)))
    for (k in seq_along(nb)) {
      j <- nb[k]
      if (grepl("^\\s*[0-9]{1,4}\\s*$", l[j]) && k < length(nb) && grepl(ES_NOTA_REFORMA, l[nb[k + 1]], perl = TRUE)) {
        l <- l[seq_len(j - 1)]; break
      }
    }
    l <- l[!grepl(ES_NOTA_REFORMA, l, perl = TRUE)]          # notas sueltas que quedaran
    l <- l[!grepl("^\\s*[0-9]{1,4}\\s*$", l)]                # números sueltos
    l <- gsub("­", "", l)
    # Llamadas de nota pegadas al texto: "vehicular. 66", "vigente.316", "reglamento.2"
    l <- gsub("([[:alpha:])])([.;:,])\\s?[0-9]{1,3}(?=\\s|$)", "\\1\\2", l, perl = TRUE)
    if (!length(l)) next
    filas[[length(filas) + 1]] <- tibble(pag_pdf = i, pag = np$n, linea = l)
  }
  out <- bind_rows(filas)
  attr(out, "tipo") <- cr$tipo
  out
}

# ---------- 4. Estructura: artículo / fracción / numeral, y tablas ----------
RX_ART  <- "^\\s*Art[ií]culo\\s+([0-9]+[°o]?(?:\\s*(?:Bis|Ter|Qu[aá]ter))?)\\s*\\.?\\s*-"
RX_FRAC <- "^\\s*([IVXL]{1,6})\\.\\s"
RX_NUM  <- "^\\s*([0-9]{1,2}(?:\\.[0-9]{1,2})+)\\.?\\s"
RX_NUM1 <- "^\\s*([0-9]{1,2})\\.\\s+[A-ZÁÉÍÓÚÑ]{4}"
RX_TABLA <- "^\\s*Tabla\\s+[0-9]+"

etiquetar <- function(L) {
  art <- NA; frac <- NA; num <- NA; transit <- FALSE
  etiqueta <- character(nrow(L)); tabla <- integer(nrow(L)); t_act <- 0L; n_tab <- 0L
  for (i in seq_len(nrow(L))) {
    x <- L$linea[i]
    es_marca <- FALSE
    if (grepl("^\\s*TRANSITORIOS?\\s*$", x)) { transit <- TRUE; art <- NA; frac <- NA; num <- NA; es_marca <- TRUE }
    if (grepl(RX_ART, x, perl = TRUE)) { art <- sub(RX_ART, "\\1", regmatches(x, regexpr(RX_ART, x, perl = TRUE)), perl = TRUE)
                                         art <- trimws(art); frac <- NA; es_marca <- TRUE }
    else if (!is.na(art) && grepl(RX_FRAC, x)) { frac <- sub(RX_FRAC, "\\1", regmatches(x, regexpr(RX_FRAC, x)))
                                                 frac <- sub("\\.\\s*$", "", trimws(frac)); es_marca <- TRUE }
    if (grepl(RX_NUM, x, perl = TRUE)) { num <- sub(RX_NUM, "\\1", regmatches(x, regexpr(RX_NUM, x, perl = TRUE)), perl = TRUE)
                                         num <- trimws(sub("\\.$", "", num)); es_marca <- TRUE }
    else if (grepl(RX_NUM1, x)) { num <- trimws(sub("^\\s*([0-9]{1,2}).*", "\\1", x)); es_marca <- TRUE }
    # Tablas: desde "Tabla N" hasta la siguiente marca estructural (o la siguiente tabla)
    if (grepl(RX_TABLA, x)) { n_tab <- n_tab + 1L; t_act <- n_tab }
    else if (es_marca) t_act <- 0L
    tabla[i] <- t_act
    etiqueta[i] <- if (transit && is.na(art) && is.na(num)) "Transitorios" else
      if (!is.na(art)) paste0("Art. ", art, if (!is.na(frac)) paste0(", fr. ", frac) else "") else
      if (!is.na(num)) paste0("numeral ", num) else "inicio del documento"
  }
  L$etiqueta <- etiqueta; L$tabla <- tabla
  L
}

# ---------- 5. Fragmentos de 200-300 palabras con traslape (sin partir tablas) ----------
sufijo <- function(n) ifelse(n <= 26, letters[pmin(n, 26)],
                             paste0(letters[pmax((n - 1) %/% 26, 1)], letters[(n - 1) %% 26 + 1]))

fragmentar <- function(L, nombre, prefijo_id = NULL, tam = TAM, traslape = TRASLAPE) {
  # Une palabras cortadas al final de línea ("ve-" + "hículo")
  x <- L$linea
  for (i in seq_len(length(x) - 1)) if (grepl("[[:alpha:]]-\\s*$", x[i]) && grepl("^\\s*[[:lower:]]", x[i + 1])) {
    w2 <- strsplit(trimws(x[i + 1]), "\\s+")[[1]]
    x[i] <- paste0(sub("-\\s*$", "", x[i]), w2[1]); x[i + 1] <- paste(w2[-1], collapse = " ")
  }
  w <- strsplit(trimws(x), "\\s+"); w <- lapply(w, function(v) v[nzchar(v)])
  n <- lengths(w)
  pal <- unlist(w); pag <- rep(L$pag, n); eti <- rep(L$etiqueta, n); tab <- rep(L$tabla, n)
  N <- length(pal); paso <- tam - traslape
  ini <- seq(1, max(1, N - traslape), by = paso); fin <- pmin(ini + tam - 1, N)
  if (length(ini) > 1 && (N - ini[length(ini)] + 1) < 100 + traslape) {
    ini <- head(ini, -1); fin <- head(fin, -1); fin[length(fin)] <- N
  }
  # Tablas completas: si un corte cae dentro de una tabla, el fragmento se extiende para incluirla
  for (t in setdiff(unique(tab), 0L)) {
    rango <- range(which(tab == t))
    for (j in seq_along(ini)) {
      if (fin[j] >= rango[1] && fin[j] < rango[2] && ini[j] <= rango[2]) fin[j] <- rango[2]
      if (ini[j] > rango[1] && ini[j] <= rango[2]) ini[j] <- rango[1]
    }
  }
  par <- unique(data.frame(ini = ini, fin = fin)); ini <- par$ini; fin <- par$fin
  tipo <- attr(L, "tipo") %||% "p."
  frag <- tibble(pag_ini = pag[ini], pag_fin = pag[fin],
                 eti_ini = eti[ini], eti_fin = eti[fin],
                 con_tabla = mapply(function(a, b) any(tab[a:b] > 0), ini, fin),
                 texto = mapply(function(a, b) paste(pal[a:b], collapse = " "), ini, fin))
  pre <- if (is.null(prefijo_id)) "" else paste0(prefijo_id, "-")
  frag |>
    group_by(pag_ini) |> mutate(n = row_number()) |> ungroup() |>
    mutate(id = sprintf("%s%s%03d-%s", pre, ifelse(tipo == "p.", "p", "b"), pag_ini, sufijo(n)),
           documento = nombre,
           seccion = ifelse(eti_ini == eti_fin, eti_ini, paste(eti_ini, "a", eti_fin)),
           fuente = sprintf("%s, %s, %s %s", nombre, seccion, tipo,
                            ifelse(pag_ini == pag_fin, pag_ini, paste0(pag_ini, "-", pag_fin)))) |>
    select(id, documento, seccion, pag_ini, pag_fin, con_tabla, fuente, texto)
}

# ---------- 6. Cargar documentos (con caché de embeddings) ----------
# El nombre del documento se antepone al texto ANTES de calcular el embedding, para que dos
# documentos casi idénticos (1er y 2º semestre) queden distinguibles en la búsqueda.
cargar_documento <- function(ruta, nombre = basename(ruta), prefijo_id = NULL, modelo = MODELO_EMB,
                             tam = TAM, traslape = TRASLAPE, mostrar = TRUE) {
  dir.create(CACHE_DIR, showWarnings = FALSE)
  huella <- digest(file = ruta, algo = "md5")
  config <- substr(digest(paste(nombre, prefijo_id %||% "", sep = "|"), algo = "md5"), 1, 8)
  cache <- file.path(CACHE_DIR, sprintf("%s_%s_%d_%d_%s_%s.rds", huella, gsub("[^A-Za-z0-9.-]", "_", modelo),
                                        tam, traslape, VERSION_EXTRACCION, config))
  if (file.exists(cache)) {
    doc <- readRDS(cache)
    if (mostrar) cat("Desde caché:", nombre, "|", nrow(doc$fragmentos), "fragmentos\n")
    return(doc)
  }
  L <- lineas_limpias(ruta)
  if (!nrow(L)) stop("No se pudo extraer texto de ", nombre, " (¿es un PDF escaneado?)")
  frag <- fragmentar(etiquetar(L), nombre, prefijo_id, tam, traslape)
  if (mostrar) cat("Calculando embeddings de", nrow(frag), "fragmentos de", nombre, "con", modelo, "...\n")
  E <- embed_textos(paste0(prefijo_modelo(modelo, "doc"), "[", nombre, "] ", frag$texto), modelo)
  doc <- list(nombre = nombre, modelo = modelo, fragmentos = frag, E_norm = normalizar(E))
  saveRDS(doc, cache)
  if (mostrar) cat("Listo:", nombre, "|", nrow(frag), "fragmentos\n")
  doc
}

cargar_coleccion <- function(coleccion = COLECCION, modelo = MODELO_EMB, mostrar = TRUE) {
  docs <- lapply(seq_len(nrow(coleccion)), function(i)
    cargar_documento(coleccion$ruta[i], coleccion$nombre[i], coleccion$prefijo[i], modelo, mostrar = mostrar))
  col <- list(nombre = paste(nrow(coleccion), "documentos"), modelo = modelo,
              fragmentos = bind_rows(lapply(docs, `[[`, "fragmentos")),
              E_norm = do.call(rbind, lapply(docs, `[[`, "E_norm")))
  stopifnot(!anyDuplicated(col$fragmentos$id))
  col
}

# ---------- 7. Búsqueda ----------
buscar <- function(doc, pregunta, k = K, excluir = character(0)) {
  q <- normalizar(embed_textos(paste0(prefijo_modelo(doc$modelo, "query"), pregunta), doc$modelo))
  sim <- as.vector(doc$E_norm %*% t(q))
  fr <- doc$fragmentos; fr$similitud <- sim
  fr <- fr[!fr$id %in% excluir, ]
  head(fr[order(-fr$similitud), ], k)
}

# ---------- 8. Respuesta ----------
es_sin_info <- function(txt) grepl("no cuento con (la|esa) informaci", tolower(txt))

idioma_pregunta <- function(txt) {
  w <- tolower(strsplit(gsub("[^[:alpha:]áéíóúñü ]", " ", txt), "\\s+")[[1]])
  es <- c("el","la","los","las","de","del","que","qué","en","por","para","con","un","una","es","se","cuál",
          "cuánto","cuántos","cómo","dónde","quién","su","sus","al","lo","según","y","o")
  en <- c("the","of","what","which","how","why","who","where","is","are","does","do","did","to","in",
          "for","with","a","an","and","or","on","by","his","her","their","can","was","were")
  if (sum(w %in% es) + 3 * grepl("[¿¡ñáéíóú]", txt) >= sum(w %in% en)) "español" else "inglés"
}
orden_idioma <- function(pregunta) {
  if (idioma_pregunta(pregunta) == "inglés")
    paste0("Answer in English, citing the passage IDs. If the passages do not contain the information needed, ",
           "reply exactly: '", SIN_INFO, "'")
  else paste0("Responde en español, citando los IDs de los pasajes. Si los pasajes no contienen la información ",
              "necesaria, responde exactamente: '", SIN_INFO, "'")
}

responder <- function(doc, pregunta, k = K, umbral = UMBRAL, excluir = character(0), mostrar = TRUE) {
  pasajes <- buscar(doc, pregunta, k, excluir)
  mejor <- if (nrow(pasajes)) max(pasajes$similitud) else 0
  contexto <- paste0("[", pasajes$id, "] (", pasajes$fuente, ")\n", pasajes$texto, collapse = "\n\n")
  if (!is.na(umbral) && mejor < umbral) {
    respuesta <- SIN_INFO; filtrado <- TRUE           # nada se parece lo suficiente: no se llama al modelo
  } else {
    filtrado <- FALSE
    resp <- request(paste0(OLLAMA, "/api/chat")) |>
      req_body_json(list(model = MODELO_CHAT, stream = FALSE, options = OPCIONES, messages = list(
        list(role = "system", content = INSTRUCCIONES),
        list(role = "user", content = paste0("PASAJES:\n", contexto, "\n\nPREGUNTA: ", pregunta, "\n\n",
                                             orden_idioma(pregunta)))))) |>
      req_perform() |> resp_body_json()
    respuesta <- trimws(resp$message$content)
  }
  citas <- gsub("\\[|\\]", "", unique(regmatches(respuesta, gregexpr("\\[([^]]+)\\]", respuesta))[[1]]))
  citas <- citas[citas %in% pasajes$id]
  if (mostrar) {
    cat("\n==============================\nPREGUNTA:", pregunta, "\n")
    cat("\n--- Fragmentos recuperados (mejor similitud:", round(mejor, 3), "| umbral:", umbral, ") ---\n")
    print(as.data.frame(pasajes |> mutate(similitud = round(similitud, 3)) |> select(id, seccion, similitud)))
    if (filtrado) cat("\n(El mejor fragmento no supera el umbral: no se llamó al modelo)\n")
    cat("\n--- Respuesta ---\n", respuesta, "\n")
    cat("\n--- IDs citados ---\n", paste(citas, collapse = ", "), "\n")
  }
  list(pregunta = pregunta, pasajes = pasajes, contexto = contexto, respuesta = respuesta, citas = citas,
       mejor_similitud = mejor, filtrado_por_umbral = filtrado, sin_info = es_sin_info(respuesta))
}

ver_fragmento <- function(doc, id_buscado) {
  p <- doc$fragmentos |> filter(id == id_buscado)
  cat("[", p$id, "]", p$fuente, "\n\n", p$texto, "\n")
}

# Chat en la consola de R: escribe preguntas; línea vacía para salir.
preguntar_en_vivo <- function(doc) {
  cat("Escribe tu pregunta (Enter vacío para salir).\n")
  repeat {
    q <- readline("Pregunta: ")
    if (!nzchar(trimws(q))) break
    r <- responder(doc, q, mostrar = FALSE)
    cat("\n", r$respuesta, "\n")
    if (length(r$citas)) cat("Fuentes:\n", paste0("  [", r$citas, "] ", r$pasajes$fuente[match(r$citas, r$pasajes$id)], "\n"), "\n")
  }
}

# ---------- 9. Prueba controlada: misma pregunta con y sin los fragmentos que tienen el dato ----------
prueba_controlada <- function(doc, pregunta, ids_con_el_dato, nombre = "controlada") {
  guardar <- function(r, archivo, titulo) {
    writeLines(c(titulo, "", paste("PREGUNTA:", r$pregunta), "",
                 sprintf("MEJOR SIMILITUD: %.3f (umbral %.2f)%s", r$mejor_similitud, UMBRAL,
                         if (r$filtrado_por_umbral) " -> no se llamó al modelo" else ""), "",
                 "CONTEXTO ENVIADO:", r$contexto, "", "RESPUESTA:", r$respuesta, "",
                 paste("CITAS:", paste(r$citas, collapse = ", "))), archivo)
  }
  con <- responder(doc, pregunta)
  sin <- responder(doc, pregunta, excluir = ids_con_el_dato)
  guardar(con, paste0(nombre, "_CON_evidencia.txt"), "VERSIÓN CON EVIDENCIA (corrida normal)")
  guardar(sin, paste0(nombre, "_SIN_evidencia.txt"),
          paste("VERSIÓN SIN EVIDENCIA (excluidos:", paste(ids_con_el_dato, collapse = ", "), ")"))
  cat("\nGuardadas:", paste0(nombre, "_CON_evidencia.txt"), "y", paste0(nombre, "_SIN_evidencia.txt"), "\n")
  invisible(list(con = con, sin = sin))
}

# ---------- 10. Evaluación ----------
evaluar <- function(doc, archivo = "preguntas.csv", salida = "resultados_evaluacion.csv",
                    umbral = UMBRAL, excluir = character(0), mostrar = FALSE) {
  preg <- read_csv(archivo, show_col_types = FALSE)
  res <- bind_rows(lapply(seq_len(nrow(preg)), function(i) {
    r <- responder(doc, preg$pregunta[i], umbral = umbral, excluir = excluir, mostrar = mostrar)
    esperados <- if (is.na(preg$ids_esperados[i])) character(0) else trimws(strsplit(preg$ids_esperados[i], ";")[[1]])
    tibble(id = preg$id[i], tipo = preg$tipo[i], pregunta = preg$pregunta[i],
           respuesta_esperada = preg$respuesta_esperada[i], ids_esperados = preg$ids_esperados[i],
           ids_recuperados = paste(r$pasajes$id, collapse = "; "), mejor_similitud = round(r$mejor_similitud, 4),
           evidencia_recuperada = if (length(esperados)) any(esperados %in% r$pasajes$id) else NA,
           filtrado_por_umbral = r$filtrado_por_umbral, respuesta_real = r$respuesta,
           citas = paste(r$citas, collapse = "; "), abstuvo = r$sin_info,
           correcta_y_respaldada = NA, diagnostico = "")
  }))
  write_csv(res, salida)
  invisible(res)
}
