# ==============================================================
# EVIDENCIA DE LOS 91 ESTUDIANTES SIMULADOS - ACTIVIDAD 5
# Sistema de Control Académico - I.E. Gabino Chacaltana Hernández
#
# Ejecutar primero 01_Muestreo_Encuestas_Plots.R.
# Este script NO simula ni altera notas nuevas: consolida los CSV
# generados previamente con set.seed(2026).
# ==============================================================

carpeta <- "salidas_clase6"

archivos <- c(
  "muestra_91_estudiantes.csv",
  "poblacion_105_simulada.csv",
  "encuesta_91_estudiantes_simulada.csv",
  "evaluaciones_525_registros_simulados.csv"
)

rutas <- file.path(carpeta, archivos)
if (!all(file.exists(rutas))) {
  stop(paste(
    "No se encontraron los CSV. Ejecuta primero",
    "01_Muestreo_Encuestas_Plots.R desde la misma carpeta.",
    "Archivos faltantes:",
    paste(archivos[!file.exists(rutas)], collapse = ", ")
  ))
}

muestra <- read.csv(rutas[1], stringsAsFactors = FALSE)
poblacion <- read.csv(rutas[2], stringsAsFactors = FALSE)
encuesta <- read.csv(rutas[3], stringsAsFactors = FALSE)
detalle <- read.csv(rutas[4], stringsAsFactors = FALSE)

stopifnot(nrow(muestra) == 91L,
          nrow(poblacion) == 105L,
          nrow(encuesta) == 91L,
          nrow(detalle) == 525L,
          !anyDuplicated(muestra$ID),
          !anyDuplicated(encuesta$ID),
          all(muestra$ID %in% poblacion$ID),
          all(muestra$ID %in% encuesta$ID))

pos_p <- match(muestra$ID, poblacion$ID)
pos_e <- match(muestra$ID, encuesta$ID)

stopifnot(identical(muestra$Seccion, poblacion$Seccion[pos_p]),
          identical(muestra$Seccion, encuesta$Seccion[pos_e]))

# Tabla única: 91 filas, una por cada estudiante de la muestra.
# Las evaluaciones son medias de cinco competencias por estudiante.
evidencia_91 <- data.frame(
  ID = muestra$ID,
  Grado = muestra$Grado,
  Seccion = muestra$Seccion,
  Media_E1 = poblacion$Media_E1[pos_p],
  Media_E2 = poblacion$Media_E2[pos_p],
  Media_E3 = poblacion$Media_E3[pos_p],
  Cambio_E3_E1 = poblacion$Cambio_Medio[pos_p],
  Competencias_Alerta = poblacion$Competencias_Alerta[pos_p],
  Alerta_General = poblacion$Alerta_General[pos_p],
  P1 = encuesta$P1[pos_e],
  P2 = encuesta$P2[pos_e],
  P3 = encuesta$P3[pos_e],
  P4 = encuesta$P4[pos_e],
  P5 = encuesta$P5[pos_e],
  stringsAsFactors = FALSE
)

stopifnot(nrow(evidencia_91) == 91L,
          all(as.integer(table(factor(evidencia_91$Seccion,
                                      levels = c("A","B","C")))) == c(31,30,30)),
          !anyNA(evidencia_91))

salida <- file.path(carpeta, "EVIDENCIA_91_ESTUDIANTES_SIMULADOS.csv")
write.csv(evidencia_91, salida, row.names = FALSE, fileEncoding = "UTF-8")

cat("\n=========================================\n")
cat("EVIDENCIA DE LA MUESTRA SIMULADA\n")
cat("=========================================\n")
cat("Población simulada:", nrow(poblacion), "estudiantes\n")
cat("Muestra seleccionada:", nrow(evidencia_91), "estudiantes\n")
cat("Encuestas simuladas:", nrow(encuesta), "respuestas\n")
cat("Registros por competencia:", nrow(detalle), "\n")
cat("Muestra por sección:\n")
print(table(evidencia_91$Seccion))
cat("\nPRIMERAS 10 FILAS DE LA EVIDENCIA:\n")
print(head(evidencia_91, 10), row.names = FALSE)
cat("\nArchivo CSV creado:\n", normalizePath(salida), "\n")
cat("NOTA: Son datos sintéticos; no proceden de la institución.\n")

# Abre la tabla completa de 91 estudiantes en el visor de RStudio.
if (interactive()) View(evidencia_91)
