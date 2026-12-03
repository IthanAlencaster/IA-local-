# =============================================================
# app.R — Chat en vivo con el asistente de tránsito CDMX
# Al abrirse carga los 3 documentos (Reglamento de Tránsito y Programas de
# Verificación 1er y 2º semestre 2026). Se escribe una pregunta y se ve la
# respuesta, las citas y los fragmentos usados con su similitud.
# Opcional: subir otro PDF/.txt para preguntar sobre ese documento.
# Uso: en RStudio, abre este archivo y presiona "Run App" (con Ollama abierto),
#      o en R:  shiny::runApp()
# =============================================================
library(shiny)
source("asistente.R")
options(shiny.maxRequestSize = 100 * 1024^2)

ui <- fluidPage(
  tags$head(tags$style(HTML("
    .burbuja-p { background:#e8f0fe; padding:8px 12px; border-radius:8px; margin:6px 0; }
    .burbuja-r { background:#f5f5f5; padding:8px 12px; border-radius:8px; margin:6px 0 14px 0; }
    .fuente { font-size:0.85em; color:#555; }"))),
  titlePanel("Asistente de tránsito y verificación vehicular CDMX"),
  sidebarLayout(
    sidebarPanel(width = 4,
      radioButtons("corpus", "Documentos", c("Los 3 documentos de la CDMX" = "cdmx", "Subir otro documento" = "otro")),
      conditionalPanel("input.corpus == 'otro'",
                       fileInput("archivo", NULL, accept = c(".pdf", ".txt"))),
      uiOutput("estado_doc"),
      tags$hr(),
      textAreaInput("pregunta", "Pregunta", rows = 3,
                    placeholder = "Ej.: ¿Cuál es la velocidad máxima en vías primarias?"),
      actionButton("preguntar", "Preguntar", class = "btn-primary"),
      actionButton("limpiar", "Borrar conversación"),
      tags$hr(),
      tags$small(sprintf("Embeddings: %s · Chat: %s · K = %d · Umbral = %.2f", MODELO_EMB, MODELO_CHAT, K, UMBRAL))
    ),
    mainPanel(width = 8,
      h4("Conversación"),
      uiOutput("historial"),
      h4("Fragmentos usados en la última respuesta"),
      tableOutput("pasajes"),
      uiOutput("textos")
    )
  )
)

server <- function(input, output, session) {
  col_cdmx <- local({
    id <- showNotification("Cargando los 3 documentos...", duration = NULL)
    on.exit(removeNotification(id))
    cargar_coleccion(mostrar = FALSE)
  })
  subido <- reactiveVal(NULL)
  historial <- reactiveVal(list())
  ultimo <- reactiveVal(NULL)

  observeEvent(input$archivo, {
    id <- showNotification("Procesando el documento...", duration = NULL); on.exit(removeNotification(id))
    d <- tryCatch(cargar_documento(input$archivo$datapath, nombre = input$archivo$name, mostrar = FALSE),
                  error = function(e) { showNotification(conditionMessage(e), type = "error"); NULL })
    subido(d)
  })
  doc_actual <- reactive(if (input$corpus == "cdmx") col_cdmx else subido())

  output$estado_doc <- renderUI({
    d <- doc_actual()
    if (is.null(d)) return(tags$p(tags$em("Sube un documento.")))
    docs <- if (!is.null(d$fragmentos$documento)) unique(d$fragmentos$documento) else d$nombre
    tags$div(tags$small(sprintf("%d fragmentos de:", nrow(d$fragmentos))), tags$ul(lapply(docs, tags$li)))
  })

  observeEvent(input$limpiar, { historial(list()); ultimo(NULL) })

  observeEvent(input$preguntar, {
    req(doc_actual())
    q <- trimws(input$pregunta)
    if (!nzchar(q)) { showNotification("Escribe una pregunta.", type = "warning"); return() }
    id <- showNotification("Buscando y respondiendo...", duration = NULL); on.exit(removeNotification(id))
    r <- tryCatch(responder(doc_actual(), q, mostrar = FALSE),
                  error = function(e) { showNotification(conditionMessage(e), type = "error"); NULL })
    req(r)
    ultimo(r); historial(c(historial(), list(r)))
    updateTextAreaInput(session, "pregunta", value = "")
  })

  output$historial <- renderUI({
    h <- historial()
    if (!length(h)) return(tags$p(tags$em("Todavía no hay preguntas.")))
    tagList(lapply(rev(h), function(r) {
      fuentes <- if (length(r$citas)) tags$div(class = "fuente", "Fuentes:",
        tags$ul(lapply(r$citas, function(ci) tags$li(tags$b(ci), " — ", r$pasajes$fuente[r$pasajes$id == ci])))) else NULL
      nota <- if (r$filtrado_por_umbral) tags$div(class = "fuente", sprintf(
        "El fragmento más parecido tiene similitud %.3f (< umbral %.2f): no se consultó al modelo.", r$mejor_similitud, UMBRAL))
      tagList(tags$div(class = "burbuja-p", tags$b("Pregunta: "), r$pregunta),
              tags$div(class = "burbuja-r", r$respuesta, fuentes, nota))
    }))
  })

  output$pasajes <- renderTable({
    r <- ultimo(); req(r)
    data.frame(ID = r$pasajes$id, Fuente = r$pasajes$fuente, Similitud = sprintf("%.3f", r$pasajes$similitud),
               Citado = ifelse(r$pasajes$id %in% r$citas, "sí", ""))
  })

  output$textos <- renderUI({
    r <- ultimo(); req(r)
    lapply(seq_len(nrow(r$pasajes)), function(i)
      tags$details(tags$summary(sprintf("Ver texto de %s", r$pasajes$id[i])),
                   tags$p(style = "white-space:pre-wrap;", r$pasajes$texto[i])))
  })
}

shinyApp(ui, server)
