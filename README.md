# Asistente RAG local: tránsito y verificación vehicular CDMX

Proyecto final de Herramientas Computacionales. Es un asistente que responde **cualquier pregunta** sobre tres documentos oficiales de la Ciudad de México. Si el dato está en los documentos, responde y cita el fragmento. Si no está, responde exactamente:

> No cuento con la información necesaria en los documentos para responder; necesito información adicional.

Todo corre localmente con Ollama, en R.

| Prefijo | Documento | Archivo |
|---|---|---|
| `RT` | Reglamento de Tránsito de la Ciudad de México (última reforma 10/10/2025) | `documentos/RGTO_TRANSITO_CDMX_10_10_2025.pdf` |
| `V1` | Programa de Verificación Vehicular Obligatoria, 1er semestre 2026 (GOCDMX 02/01/2026) | `documentos/gocdmx-26-01-02-dgca.pdf` |
| `V2` | Programa de Verificación Vehicular Obligatoria, 2º semestre 2026 (GOCDMX 01/07/2026) | `documentos/GOCDMX_26-07-01_DGCA.pdf` |

## Cómo funciona (`asistente.R`)

1. **Extracción y limpieza:** se lee el texto de cada página. Se quitan los encabezados repetidos de la Gaceta (líneas que aparecen en el 30% o más de las páginas), las notas al pie del tipo "Reforma publicada en la GOCDMX…", las llamadas de nota pegadas al texto ("vigente.316"), los números sueltos y la contraportada de la Gaceta (directorio y precios de inserciones).
2. **Estructura:** cada línea se etiqueta con su artículo y fracción (Reglamento) o su numeral (Programas).
3. **Fragmentos:** de 200 a 300 palabras con 50 de traslape. Si un corte cae dentro de una tabla, el fragmento se extiende para incluirla completa (así la Tabla 1, el calendario de verificación, nunca queda partida).
4. **IDs y fuente:** el ID lleva el prefijo del documento y la página impresa donde empieza el fragmento, por ejemplo `RT-p021-a` o `V2-p018-c`. La columna `fuente` dice documento, artículo o numeral, y página.
5. **Embeddings:** antes de calcular el embedding se antepone el nombre del documento ("[Programa de Verificación Vehicular Obligatoria CDMX, 2º semestre 2026] …"), porque los dos programas son casi idénticos y la búsqueda debe distinguir el semestre.
6. **Búsqueda:** similitud coseno con `bge-m3`; se toman los K = 4 fragmentos más parecidos.
7. **Umbral:** si el fragmento más parecido tiene similitud menor que 0.45, se responde la frase de "sin información" **sin llamar al modelo**.
8. **Generación:** `llama3.2:3b` responde solo con esos fragmentos, en el idioma de la pregunta, y cita sus IDs.

## Requisitos (versiones usadas)

Las versiones exactas y los digests de los modelos están en `entorno.txt`.

| Componente | Versión |
|---|---|
| macOS | Tahoe 26.6.2 (Apple M1, 8 GB de RAM) |
| R | 4.6.1 |
| Paquetes de R | httr2, jsonlite, readr, dplyr, digest, pdftools, tidyr, shiny |
| Ollama | 0.40.17 |
| Modelo de chat | `llama3.2:3b`, ID `a80c4f17acd5` |
| Modelo de embeddings | `bge-m3`, ID `790764642607` |

```bash
ollama pull llama3.2:3b
```

```bash
ollama pull bge-m3
```

```r
install.packages(c("httr2", "jsonlite", "readr", "dplyr", "digest", "pdftools", "tidyr", "shiny"))
```

## Cómo usarlo

**Reproducir todo** (con Ollama abierto, desde esta carpeta):

```bash
Rscript correr_todo.R
```

Borra la caché de los 3 PDFs y recalcula todo: extracción, fragmentos, embeddings, umbral, evaluación y prueba controlada. Después compara contra los archivos guardados y escribe `entorno.txt`. No sobrescribe `resultados_FINAL.csv` ni `controlada_P1_*.txt`. Tarda unos 3 minutos.

**Preguntar en vivo:**
- App: abre `app.R` en RStudio y presiona **Run App**. Tiene chat con historial, citas y los fragmentos usados con su similitud, y permite subir otro documento.
- Consola de R:

```r
source("asistente.R")
col <- cargar_coleccion()
responder(col, "¿Cuál es la velocidad máxima en vías primarias?")
preguntar_en_vivo(col)          # chat en la consola; Enter vacío para salir
ver_fragmento(col, "RT-p021-a")
```

## Decisiones y cómo se tomaron

**Modelo de embeddings** (`comparar_embeddings.R`). Se compararon nomic-embed-text y bge-m3 en 10 preguntas con respuesta (5 de evaluación y 5 de práctica), midiendo en qué lugar del ranking queda el fragmento correcto:

| Modelo | Fragmento correcto entre los 4 primeros | Lugar promedio |
|---|---|---|
| nomic-embed-text | 4 de 10 | 45 |
| **bge-m3** | **10 de 10** | **1.8** |

**Umbral de similitud** (`calibrar_umbral.R`). Se calibró con 10 preguntas de práctica (`preguntas_practica.csv`: 5 con respuesta y 5 sin respuesta), distintas de las de evaluación. Las preguntas de **otro tema** tienen similitud de alrededor de 0.33, y las que sí tienen respuesta, de 0.58 o más. Las preguntas sin respuesta **del mismo tema** se mezclan con las que sí la tienen (hasta 0.64), así que esas las filtra el modelo, no el umbral.

- **Regla:** el umbral es el punto medio entre la pregunta de otro tema más parecida (0.338) y la pregunta con respuesta menos parecida (0.577), es decir **0.45**.
- **Por qué no algo más alto:** un primer intento de 0.54 ("la más baja con respuesta menos 0.03") bloqueó una pregunta válida redactada de otra forma. Reformular la misma pregunta cambia la similitud hasta 0.12.

**IDs esperados:** se definieron buscando en el texto la frase de cada respuesta (según `ubicacion_documento`), nunca según lo que recupera el sistema. En P5 son válidos los dos semestres, porque la pregunta no dice cuál y el numeral 7.2 es igual en ambos.

## Resultados (`resultados_FINAL.csv`, revisados a mano)

| | Resultado |
|---|---|
| Evidencia recuperada | 5 de 5 |
| Correctas y respaldadas | 4 de 5 (P1, P2, P4, P5) |
| Abstenciones correctas | 3 de 3 (N1, N2, N3) |

- **P3 falla por generación:** el Art. 50 (RT-p085-a) quedó en 1er lugar, pero el modelo no aplicó la regla de "ninguna cantidad de alcohol" al caso de 0.3 mg/l y se abstuvo.
- **Ajuste probado para P3, no adoptado** (`probar_ajuste_casos.R` → `resultados_v6_casos.csv`): se agregó a las instrucciones "si la pregunta plantea un caso concreto o hipotético, aplica la regla del pasaje". P3 siguió absteniéndose y P2 pasó de correcta a abstención (correctas 3/5 contra 4/5). N1-N3 no cambiaron. Los fragmentos recuperados fueron idénticos, así que la diferencia viene solo de la instrucción.
- **P4 distingue el semestre:** responde julio y agosto citando la tabla del 2º semestre (V2-p018-c), no la del 1º (enero y febrero).

**Prueba controlada con P1** (`controlada_P1_*.txt`). Un solo fragmento dice que en vías primarias el máximo es 50 km/h: RT-p021-a. Lo verifiqué buscando "primari…" junto a "50" o "cincuenta" en todo el corpus.

| | Respuesta |
|---|---|
| CON evidencia | "…50 kilómetros por hora. [RT-p021-a] (Art. 9, fr. II)" |
| SIN evidencia (sin RT-p021-a) | "No cuento con la información necesaria…", aunque recibió el Art. 9 con los otros límites |

## Limitaciones

- **Páginas sin texto:** 33 páginas del Reglamento (entre las pp. 123 y 181) son imágenes del catálogo de señales de tránsito, sin texto extraíble. Sin OCR, ese contenido no se puede consultar.
- **Modelo de 3B:** a veces se abstiene teniendo la evidencia (P3).
- **Umbral:** con solo 10 preguntas de práctica es una estimación gruesa; depende del modelo de embeddings (vale solo para bge-m3).

## Archivos

| Archivo | Contenido |
|---|---|
| `asistente.R` | Extracción, limpieza, fragmentos, búsqueda, respuesta, `evaluar()`, `prueba_controlada()`, `preguntar_en_vivo()` |
| `app.R` | App Shiny con chat en vivo |
| `correr_todo.R` | Reproduce todo y verifica que salga igual |
| `comparar_embeddings.R`, `calibrar_umbral.R` | Elección del modelo de embeddings y del umbral |
| `calificar.R` | Regla de calificación (`REGLAS_CDMX`) |
| `preguntas.csv` | 8 preguntas de evaluación con `ids_esperados` |
| `preguntas_practica.csv` | 10 preguntas de práctica para calibrar |
| `resultados_FINAL.csv` | Resultados con revisión manual (`revision_manual`) |
| `corpus_cdmx.csv` | Los 488 fragmentos (id, documento, sección, páginas, fuente, texto) |
| `controlada_P1_*.txt` | Prueba controlada |
| `entorno.txt` | Versión de Ollama, `ollama list`, digests, md5 de los PDFs, `sessionInfo()` |
