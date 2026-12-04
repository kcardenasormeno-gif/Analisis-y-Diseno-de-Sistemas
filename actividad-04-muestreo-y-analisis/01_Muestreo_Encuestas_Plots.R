# FASE 1: MUESTREO Y RECOLECCIÓN DE DATOS
# Proyecto: Sistema de Control Académico - Quinto A, B y C
# Población de trabajo: 105 registros (35 por sección)
# NOTA METODOLÓGICA: los registros y las respuestas fueron generados
# artificialmente para practicar el método. No provienen de la I.E.
# El sistema está en diseño; las alertas son criterios de prueba.
# ============================================================

# Se fijó una semilla para hacer reproducible la simulación.
set.seed(2026)

# Se creó una carpeta de salida solo para los datos y las tablas.
carpeta <- "salidas_clase6"
dir.create(carpeta, showWarnings = FALSE, recursive = TRUE)

# Se generaron identificadores ficticios para 105 estudiantes.
secciones <- c("A", "B", "C")
N_por_seccion <- 35L
N <- length(secciones) * N_por_seccion
poblacion <- data.frame(
  ID = sprintf("E%03d", seq_len(N)),
  Grado = rep("Quinto", N),
  Seccion = rep(secciones, each = N_por_seccion),
  stringsAsFactors = FALSE
)

# Se calculó el tamaño de muestra para una proporción poblacional.
# Se asumió un 99% de confianza, 5% de error y p=q=0.5.
Z <- qnorm(0.995)  # Cuantil normal bilateral del 99%: 2.575829
p <- 0.5
q <- 1 - p
e <- 0.05
n_teorico <- (N * Z^2 * p * q) /
  ((N - 1) * e^2 + Z^2 * p * q)
n <- ceiling(n_teorico)

# Se distribuyó la muestra proporcionalmente entre las 3 secciones.
# Cada cuota exacta es 91*(35/105)=30.3333; se ajustó a 31,30,30.
cuota_base <- floor(n * N_por_seccion / N)
n_por_seccion <- setNames(rep(as.integer(cuota_base), 3), secciones)
restantes <- n - sum(n_por_seccion)
if (restantes > 0L) {
  n_por_seccion[seq_len(restantes)] <-
    n_por_seccion[seq_len(restantes)] + 1L
}

# Se seleccionaron estudiantes aleatoriamente dentro de cada sección.
indices <- unlist(lapply(secciones, function(seccion) {
  disponibles <- which(poblacion$Seccion == seccion)
  sample(disponibles, size = n_por_seccion[[seccion]], replace = FALSE)
}), use.names = FALSE)
muestra <- poblacion[sort(indices), , drop = FALSE]
row.names(muestra) <- NULL

# Se generaron cinco competencias ficticias (C01 a C05).
# Se representaron TRES momentos de evaluación durante el bimestre.
# Los puntajes de 0 a 20 son indicadores auxiliares SIMULADOS para
# practicar estadísticas; NO sustituyen los niveles oficiales AD/A/B/C.
competencias <- paste0("C0", 1:5)
detalle <- expand.grid(
  ID = poblacion$ID,
  Competencia = competencias,
  stringsAsFactors = FALSE
)
detalle <- detalle[
  order(match(detalle$ID, poblacion$ID), detalle$Competencia),
  , drop = FALSE
]
row.names(detalle) <- NULL
detalle$Seccion <- poblacion$Seccion[
  match(detalle$ID, poblacion$ID)
]

# Se simularon evoluciones de rendimiento: descenso, estabilidad y mejora.
N_detalle <- nrow(detalle)
patron <- sample(
  c("Descenso", "Estable", "Mejora"),
  size = N_detalle,
  replace = TRUE,
  prob = c(0.30, 0.45, 0.25)
)
recortar <- function(x) round(pmin(20, pmax(0, x)), 1)
detalle$Evaluacion_1 <- recortar(rnorm(N_detalle, mean = 13, sd = 2.8))
variacion_2 <- rnorm(
  N_detalle,
  mean = ifelse(patron == "Descenso", -1.6,
                ifelse(patron == "Mejora", 1.2, 0)),
  sd = 0.7
)
variacion_3 <- rnorm(
  N_detalle,
  mean = ifelse(patron == "Descenso", -1.6,
                ifelse(patron == "Mejora", 1.2, 0)),
  sd = 0.7
)
detalle$Evaluacion_2 <- recortar(detalle$Evaluacion_1 + variacion_2)
detalle$Evaluacion_3 <- recortar(detalle$Evaluacion_2 + variacion_3)
detalle$Cambio_E3_E1 <- round(
  detalle$Evaluacion_3 - detalle$Evaluacion_1, 1
)

# Se aplicó SOLO un criterio DEMOSTRATIVO de alerta por competencia.
# Alerta: descenso de al menos 3 puntos entre E1 y E3,
#         y además E3 menor que E2.
# Los criterios definitivos deben validarse con los docentes.
detalle$Alerta_Demostrativa <- ifelse(
  detalle$Cambio_E3_E1 <= -3 &
    detalle$Evaluacion_3 < detalle$Evaluacion_2,
  "Revisar", "Sin alerta"
)

# Se calculó un resumen de evolución por estudiante.
por_id <- function(x) as.numeric(tapply(x, detalle$ID, mean)[poblacion$ID])
poblacion$Media_E1 <- round(por_id(detalle$Evaluacion_1), 2)
poblacion$Media_E2 <- round(por_id(detalle$Evaluacion_2), 2)
poblacion$Media_E3 <- round(por_id(detalle$Evaluacion_3), 2)
poblacion$Cambio_Medio <- round(
  poblacion$Media_E3 - poblacion$Media_E1, 2
)
conteo_alertas <- tapply(
  detalle$Alerta_Demostrativa == "Revisar", detalle$ID, sum
)
poblacion$Competencias_Alerta <- as.integer(conteo_alertas[poblacion$ID])
poblacion$Alerta_General <- ifelse(
  poblacion$Competencias_Alerta >= 1,
  "Revisar", "Sin alerta"
)

# Se preparó la ENCUESTA ESTUDIANTIL de cinco ítems de dificultades.
# Las respuestas son ficticias: NO se aplicó una encuesta real.
# P1: Dificultad para conocer el rendimiento antes de finalizar bimestre.
# P2: Dificultad para identificar competencias a mejorar.
# P3: Dificultad para consultar oportunamente las calificaciones.
# P4: Dificultad para notar mejoras o disminuciones durante bimestre.
# P5: Dificultad para identificar asignaturas que requieren atención.
# Escala: 1=Totalmente en desacuerdo ... 5=Totalmente de acuerdo.
factor_comun <- rnorm(nrow(muestra), mean = 0, sd = 0.85)
items <- replicate(5, {
  valor <- 3.1 + factor_comun +
    rnorm(nrow(muestra), mean = 0, sd = 0.65)
  as.integer(pmin(5, pmax(1, round(valor))))
})
colnames(items) <- paste0("P", 1:5)
encuesta <- data.frame(
  ID = muestra$ID,
  Seccion = muestra$Seccion,
  items,
  check.names = FALSE,
  stringsAsFactors = FALSE
)

# Se documentaron los enunciados de estudiantes y docentes.
# El instrumento docente se diseñó, pero NO se inventó un tamaño
# de muestra de docentes, pues ese dato no fue proporcionado.
cuestionario_estudiantes <- data.frame(
  Item = paste0("P", 1:5),
  Enunciado = c(
    "Me resulta difícil conocer mi rendimiento antes de finalizar el bimestre.",
    "Tengo dificultades para identificar competencias en las que necesito mejorar.",
    "Me resulta complicado consultar oportunamente mis calificaciones.",
    "Tengo dificultades para reconocer si mi rendimiento mejora o disminuye durante el bimestre.",
    "Me resulta difícil identificar las asignaturas que requieren más atención antes de recibir la boleta."
  ),
  stringsAsFactors = FALSE
)
cuestionario_docentes <- data.frame(
  Item = paste0("D", 1:5),
  Enunciado = c(
    "Me resulta difícil identificar oportunamente estudiantes cuyo rendimiento disminuye.",
    "Tengo dificultades para organizar y consultar los registros de evaluaciones.",
    "Me resulta complicado analizar la evolución del rendimiento por competencias.",
    "Tengo dificultades para dar seguimiento continuo a las evaluaciones durante el bimestre.",
    "Me resulta difícil obtener reportes consolidados para decidir apoyos pedagógicos."
  ),
  stringsAsFactors = FALSE
)

# Se elaboraron cuadros de muestra y alertas simuladas por sección.
resumen_muestreo <- data.frame(
  Seccion = secciones,
  Poblacion = rep(35L, 3),
  Muestra = as.integer(n_por_seccion),
  stringsAsFactors = FALSE
)
resumen_alertas <- data.frame(
  Seccion = secciones,
  Estudiantes = rep(35L, 3),
  Estudiantes_para_revision = as.integer(sapply(secciones, function(s) {
    sum(poblacion$Alerta_General[poblacion$Seccion == s] == "Revisar")
  })),
  stringsAsFactors = FALSE
)

# Se verificaron las cantidades, la aleatoriedad sin reemplazo y los límites.
stopifnot(nrow(poblacion) == 105L)
stopifnot(nrow(detalle) == 105L * 5L)
stopifnot(nrow(muestra) == 91L)
stopifnot(nrow(encuesta) == 91L)
stopifnot(all(as.integer(table(poblacion$Seccion)[secciones]) == 35L))
stopifnot(!anyDuplicated(muestra$ID))
stopifnot(all(items >= 1 & items <= 5))
stopifnot(all(as.matrix(detalle[, c("Evaluacion_1", "Evaluacion_2", "Evaluacion_3")]) >= 0))
stopifnot(all(as.matrix(detalle[, c("Evaluacion_1", "Evaluacion_2", "Evaluacion_3")]) <= 20))

# Se guardaron los archivos CSV utilizados como evidencias.
write.csv(poblacion, file.path(carpeta, "poblacion_105_simulada.csv"), row.names = FALSE)
write.csv(detalle, file.path(carpeta, "evaluaciones_525_registros_simulados.csv"), row.names = FALSE)
write.csv(muestra, file.path(carpeta, "muestra_91_estudiantes.csv"), row.names = FALSE)
write.csv(encuesta, file.path(carpeta, "encuesta_91_estudiantes_simulada.csv"), row.names = FALSE)
write.csv(cuestionario_estudiantes, file.path(carpeta, "items_encuesta_estudiantes.csv"), row.names = FALSE)
write.csv(cuestionario_docentes, file.path(carpeta, "items_encuesta_docentes.csv"), row.names = FALSE)
write.csv(resumen_muestreo, file.path(carpeta, "tabla_muestreo_estratificado.csv"), row.names = FALSE)
write.csv(resumen_alertas, file.path(carpeta, "tabla_alertas_demostrativas.csv"), row.names = FALSE)

# ============================================================
# GRAFICOS DE LA FASE 1 - DIRECTAMENTE EN RSTUDIO (Plots)
# Paleta constante: Quinto A = azul, B = verde, C = naranja.
# ============================================================
colores_seccion <- c(A = "#2364A0", B = "#168C84", C = "#E18B35")

# GRÁFICO 1. Evolución del rendimiento en las tres evaluaciones.
medias_por_seccion <- sapply(secciones, function(s) {
  indices_s <- poblacion$Seccion == s
  c(mean(poblacion$Media_E1[indices_s]),
    mean(poblacion$Media_E2[indices_s]),
    mean(poblacion$Media_E3[indices_s]))
})
par(mar = c(4.5, 5.2, 4.8, 1.5), las = 1,
    col.axis = "#344054", col.lab = "#243B53")
matplot(1:3, medias_por_seccion, type = "b", pch = 19,
        lty = 1, lwd = 2.5, cex = 1.25,
        col = unname(colores_seccion),
        ylim = range(medias_por_seccion) + c(-0.7, 0.7),
        xlab = "Momento de evaluación del bimestre",
        ylab = "Indicador académico promedio (0-20)",
        main = "Gráfico de evolución del rendimiento por sección",
        xaxt = "n", cex.main = 1.05)
axis(1, at = 1:3, labels = c("E1", "E2", "E3"), col.axis = "#344054")
legend("topright", legend = paste("Quinto", secciones),
       col = unname(colores_seccion), pch = 19, lwd = 2.5,
       lty = 1, bty = "n", cex = 0.86)
mtext("Comparación de tres momentos de evaluación", side = 3,
      line = 0.5, cex = 0.8, col = "#667085")

# GRÁFICO 2. Cantidad de estudiantes que requieren revisión, según el criterio de diseño.
par(mar = c(4.7, 5.1, 4.8, 1.5), las = 1,
    col.axis = "#344054", col.lab = "#243B53")
conteos <- resumen_alertas$Estudiantes_para_revision
barras <- barplot(conteos, names.arg = paste("Quinto", secciones),
                  col = unname(colores_seccion), border = NA,
                  ylim = c(0, max(conteos) * 1.28 + 1),
                  ylab = "Número de estudiantes",
                  main = "Gráfico de alertas de seguimiento por sección",
                  cex.main = 1.05)
text(barras, conteos + 1.2,
     labels = paste0(conteos, " / 35"),
     cex = 0.95, font = 2, col = "#243B53")
mtext("Alertas según el criterio demostrativo de diseño", side = 3,
      line = 0.5, cex = 0.8, col = "#667085")

# Se imprimieron resultados básicos de la Fase 1.
cat("===== FASE 1: MUESTREO Y RECOLECCIÓN =====\n")
cat("Registros de estudiantes:", N, "\n")
cat("Nivel de confianza: 99% (Z =", round(Z, 6), ")\n")
cat("Tamaño teórico de muestra:", round(n_teorico, 4), "\n")
cat("Muestra estratificada:", n, "estudiantes\n")
print(resumen_muestreo)
cat("\nResultados del criterio de alerta para el diseño:\n")
print(resumen_alertas)
cat("\nDatos y tablas CSV guardados en:", normalizePath(carpeta), "\n")
cat("Gráficos en Plots: evolución del rendimiento; alertas de seguimiento.\n")
cat("Origen: base sintética de práctica; no son mediciones de la institución.\n")


