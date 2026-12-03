# =============================================================
# calibrar_umbral.R — umbral de similitud con las 10 preguntas de PRÁCTICA
# (preguntas_practica.csv: 5 con respuesta y 5 sin respuesta), que son
# distintas de las de evaluación (preguntas.csv).
#
# Qué puede hacer el umbral: separar preguntas de OTRO tema (similitud ~0.33)
# de las que sí tienen respuesta (>= ~0.58). Las preguntas sin respuesta del
# MISMO tema se parecen tanto como las que sí la tienen; esas las filtra el
# modelo, que se abstiene.
#
# Regla: umbral = punto medio entre
#   - la similitud MÁS ALTA de las preguntas de práctica de otro tema, y
#   - la similitud MÁS BAJA de las preguntas de práctica con respuesta,
# redondeado hacia abajo a 2 decimales.
# Por qué no "la más baja con respuesta menos un margen pequeño": la misma
# pregunta, redactada de otra forma, cambia su similitud hasta ~0.12; un
# umbral pegado a 5 ejemplos bloquea preguntas válidas redactadas distinto.
# =============================================================
suppressMessages(source("asistente.R"))

col <- cargar_coleccion(mostrar = FALSE)
prac <- read_csv("preguntas_practica.csv", show_col_types = FALSE)
prac$mejor_similitud <- sapply(prac$pregunta, function(q) buscar(col, q, k = 1)$similitud)

con  <- prac$mejor_similitud[prac$grupo == "con_respuesta"]
otro <- prac$mejor_similitud[prac$grupo == "sin_respuesta_otro_tema"]
umbral <- floor(((max(otro) + min(con)) / 2) * 100) / 100
prac$pasa_umbral <- prac$mejor_similitud >= umbral
write_csv(prac, "calibracion_umbral.csv")

cat("Modelo de embeddings:", MODELO_EMB, "\n\n")
print(as.data.frame(prac[order(-prac$mejor_similitud), c("id", "grupo", "mejor_similitud", "pasa_umbral")]))
cat("\nUmbral | con respuesta que pasan (de 5) | sin respuesta bloqueadas: mismo tema (de 3), otro tema (de 2)\n")
for (t in sort(unique(c(seq(0.35, 0.60, by = 0.05), umbral)))) {
  cat(sprintf("%.2f%s |  %d  |  %d , %d\n", t, ifelse(t == umbral, "*", " "), sum(con >= t),
              sum(prac$mejor_similitud[prac$grupo == "sin_respuesta_mismo_tema"] < t), sum(otro < t)))
}
cat(sprintf("\nUMBRAL ELEGIDO = %.2f  (punto medio entre otro tema máx. %.3f y con respuesta mín. %.3f)\n",
            umbral, max(otro), min(con)))
