# FASE 2: VARIABILIDAD Y FIABILIDAD
# I.E. Gabino Chacaltana Hernández — Quinto A, B y C
# Requiere ejecutar PRIMERO: 01_Muestreo_Encuestas_Plots.R
# NOTA METODOLÓGICA: análisis de registros sintéticos de práctica,
# sin calificaciones ni encuestas recopiladas en la institución.
# ================================================================

# Se definió la carpeta que contiene los datos de la Fase 1.
carpeta <- "salidas_clase6"

# Se enumeraron los archivos necesarios para continuar el análisis.
archivos <- c(
  "poblacion_105_simulada.csv",
  "evaluaciones_525_registros_simulados.csv",
  "encuesta_91_estudiantes_simulada.csv"
)

# Se comprobó que la primera fase se hubiera ejecutado.
if (!all(file.exists(file.path(carpeta, archivos)))) {
  stop("Primero ejecute 01_Muestreo_Encuestas_Plots.R en la misma carpeta de trabajo.")
}

# Se importaron los datos académicos y las respuestas ficticias.
poblacion <- read.csv(file.path(carpeta, archivos[1]), stringsAsFactors = FALSE)
detalle <- read.csv(file.path(carpeta, archivos[2]), stringsAsFactors = FALSE)
encuesta <- read.csv(file.path(carpeta, archivos[3]), stringsAsFactors = FALSE)

# Se comprobó la estructura básica de la simulación.
stopifnot(nrow(poblacion) == 105L)
stopifnot(nrow(detalle) == 525L)
stopifnot(nrow(encuesta) == 91L)
stopifnot(all(c("ID", "Seccion", "Media_E1", "Media_E2", "Media_E3",
                "Alerta_General") %in% names(poblacion)))
stopifnot(all(paste0("P", 1:5) %in% names(encuesta)))

# Se preparó una función de estadísticos descriptivos para un grupo.
descriptivos <- function(x) {
  x <- as.numeric(x)
  x <- x[is.finite(x)]
  if (length(x) < 2L) stop("Se requieren al menos dos valores por grupo.")
  media <- mean(x)
  desviacion <- sd(x)
  c(
    n = length(x),
    Minimo = min(x),
    Maximo = max(x),
    Rango = max(x) - min(x),
    Media = media,
    Varianza = var(x),
    Desviacion_estandar = desviacion,
    CV_porcentaje = if (abs(media) > .Machine$double.eps)
      100 * desviacion / abs(media) else NA_real_
  )
}

# Se obtuvieron medidas de variabilidad del indicador simulado
# al tercer momento de evaluación, por cada sección.
secciones <- c("A", "B", "C")
resumen_e3 <- do.call(rbind, lapply(secciones, function(s) {
  estad <- descriptivos(poblacion$Media_E3[poblacion$Seccion == s])
  data.frame(Seccion = s, as.list(estad), row.names = NULL)
}))

# Se obtuvieron medidas de variabilidad en los cambios entre E1 y E3.
# Los cambios pueden ser negativos; en esta variable NO se usa CV.
resumen_cambios <- do.call(rbind, lapply(secciones, function(s) {
  cambio <- poblacion$Media_E3[poblacion$Seccion == s] -
    poblacion$Media_E1[poblacion$Seccion == s]
  data.frame(
    Seccion = s,
    Estudiantes = length(cambio),
    Cambio_medio_E3_menos_E1 = mean(cambio),
    Desviacion_cambio = sd(cambio),
    Con_descenso = sum(cambio < 0),
    Con_criterio_de_alerta = sum(
      poblacion$Alerta_General[poblacion$Seccion == s] == "Revisar"
    ),
    Porcentaje_alerta = 100 * mean(
      poblacion$Alerta_General[poblacion$Seccion == s] == "Revisar"
    )
  )
}))

# Se obtuvieron medidas generales para los 105 estudiantes simulados.
resumen_global <- data.frame(
  Variable = c("Media_E1", "Media_E2", "Media_E3"),
  Media = c(mean(poblacion$Media_E1), mean(poblacion$Media_E2),
            mean(poblacion$Media_E3)),
  Desviacion_estandar = c(sd(poblacion$Media_E1),
                          sd(poblacion$Media_E2),
                          sd(poblacion$Media_E3))
)

# Se seleccionaron los cinco ítems Likert para evaluar consistencia interna.
items <- as.matrix(encuesta[, paste0("P", 1:5)])
storage.mode(items) <- "numeric"
stopifnot(all(!is.na(items)), all(items >= 1), all(items <= 5))

# Se calculó el alfa de Cronbach clásico con la fórmula:
# alpha = k/(k-1) * [1 - suma(varianzas de ítems) / varianza(total)].
# La fiabilidad corresponde SOLO al cuestionario ESTUDIANTIL simulado.
k <- ncol(items)
varianzas_items <- apply(items, 2, var)
puntaje_total <- rowSums(items)
varianza_total <- var(puntaje_total)
if (varianza_total <= 0) stop("No puede calcularse alfa: varianza total igual a 0.")
alfa_cronbach <- (k / (k - 1)) *
  (1 - sum(varianzas_items) / varianza_total)

# Se preparó el resumen estadístico de las cinco preguntas.
resumen_items <- data.frame(
  Item = paste0("P", 1:5),
  Media_Likert = colMeans(items),
  Desviacion_estandar = apply(items, 2, sd),
  Varianza = varianzas_items
)

# Se guardaron los resultados para insertarlos posteriormente en el informe.
write.csv(resumen_e3,
          file.path(carpeta, "fase2_variabilidad_por_seccion.csv"),
          row.names = FALSE)
write.csv(resumen_cambios,
          file.path(carpeta, "fase2_cambios_y_alertas.csv"),
          row.names = FALSE)
write.csv(resumen_global,
          file.path(carpeta, "fase2_evolucion_global.csv"),
          row.names = FALSE)
write.csv(resumen_items,
          file.path(carpeta, "fase2_estadisticas_items_likert.csv"),
          row.names = FALSE)
write.csv(data.frame(
  Muestra = nrow(encuesta),
  Numero_items = k,
  Alfa_Cronbach = alfa_cronbach,
  Origen = "Respuestas simuladas, no encuestas reales"
), file.path(carpeta, "fase2_alfa_cronbach.csv"),
row.names = FALSE)

# ============================================================
# GRAFICOS DEL APARTADO 4 - SE MUESTRAN EN Plots (SIN PNG)
# ============================================================
colores_seccion <- c(A = "#2364A0", B = "#168C84", C = "#E18B35")
colores_claros <- c(A = "#D4E5F5", B = "#CEEDE8", C = "#F9E5CE")

# GRÁFICO 1. Diagrama de cajas de la evaluación 3.
par(mar = c(4.8, 5.4, 5, 1.6), las = 1,
    col.axis = "#344054", col.lab = "#243B53")
boxplot(Media_E3 ~ factor(Seccion, levels = secciones), data = poblacion,
        names = paste("Quinto", secciones),
        col = unname(colores_claros), border = unname(colores_seccion),
        medcol = "#243B53", medlwd = 2,
        outpch = 19, outcex = 0.8,
        xlab = "Sección", ylab = "Indicador académico medio en E3 (0-20)",
        main = "Gráfico de cajas y bigotes del rendimiento por sección",
        cex.main = 1.03)
medias_e3 <- sapply(secciones, function(s) {
  mean(poblacion$Media_E3[poblacion$Seccion == s])
})
points(seq_along(secciones), medias_e3, pch = 18,
       cex = 1.55, col = unname(colores_seccion))
legend("topright", "Rombo: media", pch = 18,
       col = "#2364A0", bty = "n", cex = 0.8)
mtext("Distribución de las 35 observaciones por sección", side = 3,
      line = 0.6, cex = 0.78, col = "#667085")

# GRÁFICO 2. Coeficiente de variación por sección (CV).
par(mar = c(4.8, 5.1, 5, 1.6), las = 1,
    col.axis = "#344054", col.lab = "#243B53")
cv <- resumen_e3$CV_porcentaje
b <- barplot(cv, names.arg = paste("Quinto", resumen_e3$Seccion),
             col = unname(colores_seccion), border = NA,
             ylim = c(0, max(cv) * 1.30),
             ylab = "Coeficiente de variación (%)",
             main = "Gráfico de coeficiente de variación por sección",
             cex.main = 1.03)
text(b, cv + max(cv) * 0.055,
     labels = paste0(formatC(cv, format = "f", digits = 2), "%"),
     cex = 1.0, font = 2, col = "#243B53")
mtext("Comparación de la dispersión relativa en E3", side = 3,
      line = 0.6, cex = 0.78, col = "#667085")

# GRÁFICO 3. Puntuaciones medias de los cinco ítems de la encuesta.
par(mar = c(4.8, 5.1, 5, 1.6), las = 1,
    col.axis = "#344054", col.lab = "#243B53")
colores_items <- c("#2364A0", "#347FAD", "#168C84", "#65A779", "#E18B35")
promedios_likert <- resumen_items$Media_Likert
b2 <- barplot(promedios_likert, names.arg = resumen_items$Item,
              col = colores_items, border = NA, ylim = c(0, 5.35),
              xlab = "Ítems P1 a P5", ylab = "Media de respuesta (1-5)",
              main = "Gráfico de respuestas del cuestionario estudiantil",
              cex.main = 1.03)
abline(h = 3, lty = 2, lwd = 1, col = "#A0A8B5")
text(b2, promedios_likert + 0.19,
     labels = formatC(promedios_likert, format = "f", digits = 2),
     cex = 0.9, col = "#243B53")
mtext("Medias de 91 cuestionarios; línea de referencia = 3", side = 3,
      line = 0.6, cex = 0.78, col = "#667085")

# Se dejó una interpretación guiada para discutir el indicador de fiabilidad.
criterio_alfa <- if (alfa_cronbach >= 0.70) {
  "El alfa supera 0,70 y sugiere consistencia interna del instrumento de práctica."
} else {
  "El alfa no alcanza 0,70; corresponde revisar los ítems del instrumento de práctica."
}

# Se imprimieron los resultados que deben copiarse al informe.
cat("\n===== FASE 2: VARIABILIDAD Y FIABILIDAD =====\n")
cat("Registros académicos:", nrow(poblacion), "\n")
cat("Respuestas del instrumento de práctica:", nrow(encuesta), "\n")
cat("\nVariabilidad del indicador de la evaluación 3:\n")
resumen_e3_mostrar <- data.frame(
  Seccion = resumen_e3$Seccion,
  round(resumen_e3[, -1, drop = FALSE], 3)
)
print(resumen_e3_mostrar, row.names = FALSE)
cat("\nCambios académicos y criterios de alerta:\n")
print(resumen_cambios)
cat("\nDescriptivos de ítems Likert:\n")
print(resumen_items)
cat("\nAlfa de Cronbach:", round(alfa_cronbach, 4), "\n")
cat(criterio_alfa, "\n")
cat("Origen: registros sintéticos de práctica, no datos recogidos en la I.E.\n")
cat("Resultados CSV guardados en: ", normalizePath(carpeta), "\n")
cat("Gráficos en Plots (use Previous/Next):\n")
cat("1. Gráfico de dispersión del rendimiento por sección\n")
cat("2. Gráfico de coeficiente de variación por sección\n")
cat("3. Gráfico de respuestas del cuestionario estudiantil\n")

# Se redactó un resumen automático que podrá incorporarse al informe
# únicamente después de ejecutar y revisar los resultados en RStudio.
seccion_mas_variable <- resumen_e3$Seccion[
  which.max(resumen_e3$CV_porcentaje)
]
resumen_texto <- c(
  "FASE 2: ANÁLISIS DE VARIABILIDAD Y FIABILIDAD",
  sprintf("Se analizaron indicadores académicos de %d registros de estudiantes.",
          nrow(poblacion)),
  sprintf("La sección con mayor coeficiente de variación de E3 fue quinto %s (CV = %.2f%%).",
          seccion_mas_variable, max(resumen_e3$CV_porcentaje)),
  sprintf("Se analizaron %d respuestas del instrumento estudiantil de %d ítems.",
          nrow(encuesta), k),
  sprintf("El coeficiente alfa de Cronbach obtenido fue %.3f.",
          alfa_cronbach),
  criterio_alfa,
  "Origen: registros sintéticos creados para demostrar métodos estadísticos;",
  "no permiten inferir resultados reales de la I.E. Gabino Chacaltana Hernández.",
  "El cuestionario docente se elaboró como propuesta; no se estimó su fiabilidad."
)
writeLines(resumen_texto,
           con = file.path(carpeta, "fase2_interpretacion_para_revisar.txt"),
           useBytes = TRUE)


