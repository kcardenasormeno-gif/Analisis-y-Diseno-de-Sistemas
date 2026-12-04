# Sistema de Control Academico - I.E. Gabino Chacaltana Hernandez
# NOTA METODOLÓGICA: los datos son sintéticos y se emplean como
# práctica de análisis; no constituyen resultados reales de la I.E.
# Ejecutar antes: 01_Muestreo_Encuestas_Plots.R
# Nivel de confianza: 99%; significancia alfa = 0.01
# ==============================================================

# Se localizaron los archivos creados en la fase de muestreo.
carpeta <- "salidas_clase6"
ruta_poblacion <- file.path(carpeta, "poblacion_105_simulada.csv")
ruta_muestra <- file.path(carpeta, "muestra_91_estudiantes.csv")
if (!file.exists(ruta_poblacion) || !file.exists(ruta_muestra)) {
  stop("Ejecute primero 01_Muestreo_Encuestas_Plots.R en la misma carpeta.")
}

# Se importaron los registros ficticios y la muestra estratificada.
poblacion <- read.csv(ruta_poblacion, stringsAsFactors = FALSE)
muestra <- read.csv(ruta_muestra, stringsAsFactors = FALSE)
stopifnot(nrow(poblacion) == 105L, nrow(muestra) == 91L)
stopifnot(!anyDuplicated(muestra$ID))
stopifnot(all(muestra$ID %in% poblacion$ID))

# Se enlazaron los indicadores academicos por identificador ficticio.
columnas <- c("ID", "Seccion", "Media_E1", "Media_E3")
stopifnot(all(columnas %in% names(poblacion)))
datos <- merge(muestra[c("ID", "Seccion")],
               poblacion[c("ID", "Media_E1", "Media_E3")],
               by = "ID", sort = FALSE)
stopifnot(nrow(datos) == 91L, !anyNA(datos))

# Se calculo el cambio individual entre E1 y E3.
# Un cambio negativo indica disminucion del indicador simulado.
datos$Cambio <- datos$Media_E3 - datos$Media_E1
alfa <- 0.01
confianza <- 1 - alfa

# 1. Intervalo de confianza y prueba t pareada (E3 frente a E1).
# La prueba pareada equivale a una prueba t de una muestra
# aplicada a los 91 cambios individuales con H0: media(Cambio)=0.
prueba_t <- t.test(datos$Media_E3, datos$Media_E1,
                   paired = TRUE, alternative = "two.sided",
                   conf.level = confianza)

# 2. Correlacion de Pearson entre los dos momentos de evaluacion.
# Una correlacion alta NO significa ausencia de descensos individuales.
prueba_cor <- cor.test(datos$Media_E1, datos$Media_E3,
                       method = "pearson", conf.level = confianza)

# 3. ANOVA de una via para comparar el cambio medio A vs B vs C.
modelo_anova <- aov(Cambio ~ Seccion, data = datos)
tabla_anova <- summary(modelo_anova)[[1]]
p_anova <- tabla_anova[1, "Pr(>F)"]
F_anova <- tabla_anova[1, "F value"]

# 4. Se revisaron supuestos orientativos del ANOVA.
# Fligner-Killeen: comparacion de dispersion de cambios por seccion.
# Shapiro-Wilk: prueba sobre residuos, complementaria al grafico QQ.
prueba_varianzas <- fligner.test(Cambio ~ Seccion, data = datos)
prueba_normalidad <- shapiro.test(residuals(modelo_anova))

# Se sintetizaron resultados sin inferir causalidad ni hechos reales.
resumen_secciones <- do.call(rbind, lapply(c("A", "B", "C"), function(s) {
  subset <- datos[datos$Seccion == s, ]
  data.frame(Seccion = s, n = nrow(subset),
             Media_E1 = mean(subset$Media_E1),
             Media_E3 = mean(subset$Media_E3),
             Cambio_medio = mean(subset$Cambio),
             Con_disminucion = sum(subset$Cambio < 0))
}))

# Se elaboro la tabla de indicadores inferenciales de la SIMULACION.
resumen_pruebas <- data.frame(
  Prueba = c("t pareada: E3 vs E1", "Correlacion Pearson: E1 y E3",
             "ANOVA: cambio por seccion"),
  Estadistico = c(unname(prueba_t$statistic), unname(prueba_cor$estimate),
                  unname(F_anova)),
  Valor_p = c(prueba_t$p.value, prueba_cor$p.value, unname(p_anova)),
  Decision_alfa_0_01 = ifelse(
    c(prueba_t$p.value, prueba_cor$p.value, unname(p_anova)) < alfa,
    "Rechazar H0", "No rechazar H0"
  ),
  stringsAsFactors = FALSE
)
write.csv(datos, file.path(carpeta, "fase3_muestra_91_cambios.csv"),
          row.names = FALSE)
write.csv(resumen_secciones,
          file.path(carpeta, "fase3_comparacion_por_seccion.csv"),
          row.names = FALSE)
write.csv(resumen_pruebas,
          file.path(carpeta, "fase3_resultados_pruebas_NC99.csv"),
          row.names = FALSE)

# ============================================================
# GRAFICOS DEL APARTADO 5 - SE MUESTRAN EN Plots (SIN PNG)
# ============================================================
colores_seccion <- c(A = "#2364A0", B = "#168C84", C = "#E18B35")
colores_claros <- c(A = "#D4E5F5", B = "#CEEDE8", C = "#F9E5CE")

# GRÁFICO 1. Distribución del cambio E3 - E1 por sección.
par(mar = c(4.9, 5.6, 5, 1.5), las = 1,
    col.axis = "#344054", col.lab = "#243B53")
boxplot(Cambio ~ factor(Seccion, levels = c("A", "B", "C")),
        data = datos, names = paste("Quinto", c("A", "B", "C")),
        col = unname(colores_claros), border = unname(colores_seccion),
        medcol = "#243B53", medlwd = 2, outpch = 19,
        xlab = "Sección", ylab = "Cambio del indicador (E3 - E1)",
        main = "Gráfico de cambios del rendimiento por sección",
        cex.main = 1.03)
abline(h = 0, lty = 2, lwd = 1.5, col = "#667085")
mtext(sprintf("ANOVA: F = %.3f; p = %.3f", F_anova, p_anova),
      side = 3, line = 0.6, cex = 0.82, col = "#667085")

# GRÁFICO 2. Medias E1 y E3 por sección (muestra estratificada).
par(mar = c(4.9, 5.3, 5, 1.5), las = 1,
    col.axis = "#344054", col.lab = "#243B53")
medias_matriz <- rbind(E1 = resumen_secciones$Media_E1,
                       E3 = resumen_secciones$Media_E3)
colores_momento <- c("#2364A0", "#168C84")
barras <- barplot(medias_matriz, beside = TRUE,
                  names.arg = paste("Quinto", resumen_secciones$Seccion),
                  col = colores_momento, border = NA, ylim = c(0, 17),
                  xlab = "Sección", ylab = "Indicador académico medio (0-20)",
                  main = "Gráfico de comparación de evaluaciones E1 y E3",
                  cex.main = 1.03)
text(barras, medias_matriz + 0.37,
     labels = formatC(medias_matriz, format = "f", digits = 2),
     cex = 0.77, col = "#243B53")
legend("topright", legend = c("Evaluación 1", "Evaluación 3"),
       fill = colores_momento, bty = "n", cex = 0.8)
mtext("Promedios calculados sobre 91 registros seleccionados", side = 3,
      line = 0.6, cex = 0.78, col = "#667085")

# GRÁFICO 3. IC del 99% del cambio medio E3 - E1.
limites <- as.numeric(prueba_t$conf.int)
cambio_medio <- mean(datos$Cambio)
margen <- max(0.15, 0.18 * diff(range(c(limites, 0))))
par(mar = c(4.7, 4, 5.2, 2.0), las = 1,
    col.axis = "#344054", col.lab = "#243B53")
plot(NA, xlim = range(c(limites, 0)) + c(-margen, margen),
     ylim = c(0.68, 1.55), xlab = "Cambio medio (E3 - E1)",
     ylab = "", yaxt = "n", bty = "n",
     main = "Gráfico de intervalo de confianza del 99%",
     cex.main = 1.04)
abline(v = 0, col = "#9BA8B8", lty = 2, lwd = 1.5)
segments(limites[1], 1.08, limites[2], 1.08,
         col = "#2364A0", lwd = 6)
points(limites, c(1.08, 1.08), pch = 15, col = "#2364A0", cex = 1.35)
points(cambio_medio, 1.08, pch = 19, cex = 1.8, col = "#E18B35")
text(limites, c(1.28, 1.28),
     labels = formatC(limites, format = "f", digits = 3),
     cex = 0.88, col = "#243B53")
text(cambio_medio, 0.88,
     labels = paste("Media:", formatC(cambio_medio, format = "f", digits = 3)),
     cex = 0.88, col = "#9E5417")
mtext("Intervalo bilateral de la prueba t pareada (n = 91)",
      side = 3, line = 0.6, cex = 0.78, col = "#667085")

# Se guardaron resultados numericos para el informe (SOLO DEMOSTRATIVOS).
texto <- c(
  "FASE 3: HERRAMIENTAS ESTADÍSTICAS PARA DECISIONES",
  sprintf("Muestra estudiantil: %d; nivel de confianza: %.0f%%",
          nrow(datos), 100 * confianza),
  sprintf("Cambio medio E3-E1: %.3f", mean(datos$Cambio)),
  sprintf("IC 99%% del cambio medio: [%.3f, %.3f]",
          prueba_t$conf.int[1], prueba_t$conf.int[2]),
  sprintf("Prueba t pareada: t = %.3f; p = %.6f",
          unname(prueba_t$statistic), prueba_t$p.value),
  sprintf("Pearson: r = %.3f; p = %.6f",
          unname(prueba_cor$estimate), prueba_cor$p.value),
  sprintf("ANOVA del cambio entre secciones: F = %.3f; p = %.6f",
          unname(F_anova), unname(p_anova)),
  sprintf("Fligner-Killeen (homogeneidad): p = %.6f", prueba_varianzas$p.value),
  sprintf("Shapiro-Wilk (residuos): p = %.6f", prueba_normalidad$p.value),
  "NOTA: Revisar supuestos antes de interpretar p-valores.",
  "Origen: registros sintéticos de práctica; no son resultados de la institución."
)
writeLines(texto, file.path(carpeta, "fase3_interpretacion_NC99.txt"))
cat(paste(texto, collapse = "\n"), "\n\n")
print(resumen_secciones)
print(resumen_pruebas)
cat("Gráficos en Plots (use Previous/Next):\n")
cat("1. Gráfico de cambios del rendimiento por sección\n")
cat("2. Gráfico de comparación de evaluaciones E1 y E3\n")
cat("3. Gráfico de intervalo de confianza del 99%\n")


