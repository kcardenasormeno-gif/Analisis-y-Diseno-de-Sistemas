# FASE 4: ESTRUCTURAS DE DATOS Y MODELOS MATEMATICOS
# Proyecto: Sistema de Control Academico - Quinto A, B y C
# NOTA METODOLOGICA: registros sinteticos de practica.
# El sistema sigue en ANALISIS Y DISENO; no esta implementado.
# ============================================================

# Se mantuvo la semilla general utilizada en la actividad.
set.seed(2026)

# Esta fase utiliza los CSV creados por el script del apartado 3.
carpeta <- "salidas_clase6"
archivo_poblacion <- file.path(carpeta, "poblacion_105_simulada.csv")

# Se verifico que exista la base de datos de la fase anterior.
if (!file.exists(archivo_poblacion)) {
  stop("Primero ejecute 01_Muestreo_Encuestas_Plots.R para crear la base de datos de práctica.")
}

# Se recuperaron los 105 estudiantes ficticios.
poblacion <- read.csv(archivo_poblacion, stringsAsFactors = FALSE)
stopifnot(nrow(poblacion) == 105L)
stopifnot(all(c("ID", "Seccion", "Media_E1", "Media_E2",
                "Media_E3", "Alerta_General") %in% names(poblacion)))
stopifnot(all(as.integer(table(poblacion$Seccion)[c("A", "B", "C")]) == 35L))

# ------------------------------------------------------------
# 1. LISTA: FICHA ACADEMICA DE UN ESTUDIANTE FICTICIO
# ------------------------------------------------------------
# Se representaron datos heterogeneos mediante una lista de R.
ficha <- list(
  Codigo = poblacion$ID[1],
  Seccion = poblacion$Seccion[1],
  Evaluaciones_medias = as.numeric(unlist(poblacion[1,
    c("Media_E1", "Media_E2", "Media_E3")], use.names = FALSE)),
  Situacion = poblacion$Alerta_General[1]
)
names(ficha$Evaluaciones_medias) <- c("E1", "E2", "E3")

# ------------------------------------------------------------
# 2. PILA: HISTORIAL DEMOSTRATIVO DE ACCIONES (LIFO)
# ------------------------------------------------------------
# La ultima accion agregada es la primera que se recupera.
# No se modifican las notas originales.
apilar <- function(pila, accion) {
  c(pila, list(accion))
}
desapilar <- function(pila) {
  if (length(pila) == 0L) return(list(pila = pila, accion = NULL))
  ultimo <- pila[[length(pila)]]
  restante <- pila[-length(pila)]
  list(pila = restante, accion = ultimo)
}
pila <- list()
pila <- apilar(pila, "Se consulto un registro academico ficticio")
pila <- apilar(pila, "Se marco un resultado para revision docente")
ultima_accion <- desapilar(pila)
pila <- ultima_accion$pila

# ------------------------------------------------------------
# 3. COLA: ALERTAS PENDIENTES DE REVISION (FIFO)
# ------------------------------------------------------------
# El primer codigo ingresado se atiende primero en el ejemplo.
# Es una cola ilustrativa: NO se asignan intervenciones automaticamente.
cola <- sort(poblacion$ID[poblacion$Alerta_General == "Revisar"])
alertas_en_cola <- length(cola)
proxima_revision <- if (length(cola) > 0L) cola[1] else NA_character_
cola_restante <- if (length(cola) > 0L) cola[-1] else cola

# ------------------------------------------------------------
# 4. ARBOL: ORGANIZACION JERARQUICA DE LA POBLACION
# ------------------------------------------------------------
# Institucion -> quinto grado -> seccion -> estudiantes.
arbol <- list(
  Institucion = "I.E. Gabino Chacaltana Hernandez",
  Quinto = list(
    A = poblacion$ID[poblacion$Seccion == "A"],
    B = poblacion$ID[poblacion$Seccion == "B"],
    C = poblacion$ID[poblacion$Seccion == "C"]
  )
)
stopifnot(length(arbol$Quinto$A) == 35L,
          length(arbol$Quinto$B) == 35L,
          length(arbol$Quinto$C) == 35L)

# ------------------------------------------------------------
# 5. GRAFO: FLUJO PROPUESTO DE INFORMACION
# ------------------------------------------------------------
# Los nodos representan componentes y las aristas, relaciones.
# El grafo describe un DISENO, no un sistema ya implementado.
nodos <- c(
  "Docentes",
  "Registro de evaluaciones",
  "Analisis del rendimiento",
  "Alertas de seguimiento",
  "Intervencion pedagogica"
)
aristas <- data.frame(
  Origen = nodos[1:4],
  Destino = nodos[2:5],
  stringsAsFactors = FALSE
)
write.csv(aristas, file.path(carpeta, "apartado6_relaciones_grafo.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

# ============================================================
# GRAFICOS DEL APARTADO 6 - DIRECTAMENTE EN Plots (SIN PNG)
# ============================================================
colores_nodos <- c("#2364A0", "#168C84", "#E18B35", "#7652B9", "#347A57")

# GRÁFICO 1. Flujo de información (GRAFO CON 5 NODOS Y 4 ARISTAS).
par(mar = c(2.7, 1.4, 5.4, 1.4), las = 1)
plot(NA, xlim = c(0, 1), ylim = c(0, 1),
     xlab = "", ylab = "", axes = FALSE, bty = "n",
     main = "Gráfico de flujo de información académica",
     cex.main = 1.05)
x <- seq(0.104, 0.896, length.out = 5)
etiquetas <- c("Docentes", "Registro de\nevaluaciones",
               "Análisis del\nrendimiento", "Alertas de\nseguimiento",
               "Intervención\ndocente")
# Primero se dibujan flechas, después los cuadros para que no se superpongan.
for (i in 1:4) {
  arrows(x[i] + 0.082, 0.55, x[i + 1] - 0.083, 0.55,
         length = 0.11, lwd = 2.2, col = "#8A99A9")
}
for (i in seq_along(x)) {
  rect(x[i] - 0.079, 0.40, x[i] + 0.079, 0.70,
       col = colores_nodos[i], border = colores_nodos[i], lwd = 1.4)
  text(x[i], 0.55, etiquetas[i], cex = 0.78,
       col = "white", font = 2)
}
mtext("Modelo propuesto: la intervención requiere decisión pedagógica del docente",
      side = 1, line = 0.2, cex = 0.78, col = "#667085")

# GRÁFICO 2. Árbol jerárquico: institución > grado > tres secciones > estudiantes.
stopifnot(sum(lengths(arbol$Quinto)) == 105L)
par(mar = c(2.7, 1.4, 5.1, 1.4), las = 1)
plot(NA, xlim = c(0, 12), ylim = c(0, 10),
     xlab = "", ylab = "", axes = FALSE, bty = "n",
     main = "Gráfico de árbol jerárquico del quinto grado",
     cex.main = 1.05)

# Conexiones entre niveles, dibujadas antes de los nodos.
segments(6, 8.60, 6, 7.73, col = "#91A3B5", lwd = 2.2)
segments(6, 6.83, 6, 6.25, col = "#91A3B5", lwd = 2.2)
segments(2, 6.25, 10, 6.25, col = "#91A3B5", lwd = 2.2)
xs <- c(2, 6, 10)
for (xi in xs) {
  segments(xi, 6.25, xi, 5.68, col = "#91A3B5", lwd = 2.2)
  segments(xi, 4.92, xi, 3.55, col = "#91A3B5", lwd = 2.2)
}

nodo <- function(x, y, ancho, alto, etiqueta, fondo, tinta = "white", tamano = 0.92) {
  rect(x - ancho / 2, y - alto / 2, x + ancho / 2, y + alto / 2,
       col = fondo, border = NA)
  text(x, y, etiqueta, col = tinta, cex = tamano, font = 2)
}

nodo(6, 9.0, 5.8, 0.78,
     "I.E. Gabino Chacaltana Hernández", "#173F68", tamano = 1.0)
nodo(6, 7.28, 4.75, 0.89,
     "Quinto grado de secundaria", "#2364A0", tamano = 1.0)

colores_sec <- c("#2364A0", "#168C84", "#E18B35")
colores_claros <- c("#D4E5F5", "#CEEDE8", "#F9E5CE")
for (i in seq_along(xs)) {
  s <- c("A", "B", "C")[i]
  ids <- arbol$Quinto[[s]]
  nodo(xs[i], 5.3, 2.80, 0.76,
       paste("Sección", s), colores_sec[i], tamano = 1.02)
  etiqueta <- paste0(length(ids), " estudiantes\n",
                     paste(head(ids, 3), collapse = ", "),
                     "\n... y ", length(ids) - 3L, " más")
  nodo(xs[i], 2.65, 3.1, 1.55, etiqueta,
       colores_claros[i], tinta = "#243B53", tamano = 0.85)
}
mtext("Distribución jerárquica de los 105 registros de quinto A, B y C",
      side = 1, line = 0.2, cex = 0.78, col = "#667085")

# ------------------------------------------------------------
# RESUMEN Y EVIDENCIAS DE LA FASE 4
# ------------------------------------------------------------
# Se guardo una ficha de ejemplo y el resumen de cola por separado.
ficha_tabla <- data.frame(
  ID = ficha$Codigo,
  Seccion = ficha$Seccion,
  Media_E1 = unname(ficha$Evaluaciones_medias["E1"]),
  Media_E2 = unname(ficha$Evaluaciones_medias["E2"]),
  Media_E3 = unname(ficha$Evaluaciones_medias["E3"]),
  Estado = ficha$Situacion,
  row.names = NULL
)
write.csv(ficha_tabla, file.path(carpeta, "apartado6_ficha_lista.csv"),
          row.names = FALSE)

resumen <- c(
  "FASE 4: ESTRUCTURAS DE DATOS",
  paste("Lista: ficha de ejemplo", ficha$Codigo, "de la seccion", ficha$Seccion),
  paste("Pila: ultima accion recuperada:", ultima_accion$accion),
  paste("Cola: alertas que cumplen el criterio de revisión:", alertas_en_cola),
  paste("Cola: primera revision de ejemplo:", proxima_revision),
  paste("Cola: registros restantes:", length(cola_restante)),
  paste("Arbol jerarquico: secciones", paste(names(arbol$Quinto), collapse = ", "), "(105 estudiantes)"),
  paste("Grafo: nodos", length(nodos), "y relaciones", nrow(aristas)),
  "Origen: registros sintéticos de práctica, no datos de la institución."
)
writeLines(resumen, con = file.path(carpeta, "apartado6_resumen.txt"), useBytes = TRUE)
cat(paste(resumen, collapse = "\n"), "\n")
cat("Datos CSV y resumen guardados en:", normalizePath(carpeta), "\n")
cat("Gráficos en Plots (use Previous/Next):\n")
cat("1. Gráfico de flujo de información académica\n")
cat("2. Gráfico de árbol jerárquico del quinto grado\n")
cat("El ultimo grafico es el arbol; use la flecha anterior de Plots para ver el grafo.\n")


