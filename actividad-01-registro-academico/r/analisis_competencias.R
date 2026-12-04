# ============================================================
# SISTEMA DE GESTIÓN ACADÉMICA
# ANÁLISIS ESTADÍSTICO EN RSTUDIO
# ============================================================


# ============================================================
# 1. CARGAR LIBRERÍAS
# ============================================================

library(readr)
library(ggplot2)
library(dplyr)
library(tidyr)


# ============================================================
# 2. IMPORTAR ARCHIVO CSV
# ============================================================

archivo <- file.choose()


# Leer primeras líneas para ubicar la cabecera
lineas <- readLines(
  archivo,
  n = 20,
  encoding = "UTF-8"
)


# Buscar la fila donde aparece Nivel_Final
fila_cabecera <- which(
  grepl("Nivel_Final", lineas, fixed = TRUE)
)[1]


if (is.na(fila_cabecera)) {
  
  stop(
    "ERROR: No se encontró la columna Nivel_Final en las primeras líneas del archivo CSV."
  )
  
}


# Importar datos desde la fila correcta
datos <- read_delim(
  archivo,
  delim = ";",
  skip = fila_cabecera - 1,
  trim_ws = TRUE,
  col_types = cols(
    ID = col_character(),
    Codigo = col_character(),
    .default = col_character()
  )
)


# Limpiar espacios en los nombres de columnas
names(datos) <- trimws(names(datos))


# Mostrar nombres de columnas encontradas
cat("\n=========================================\n")
cat("COLUMNAS ENCONTRADAS EN EL ARCHIVO\n")
cat("=========================================\n\n")

print(names(datos))


# ============================================================
# 3. VERIFICAR COLUMNAS NECESARIAS
# ============================================================

columnas_necesarias <- c(
  "C01",
  "C02",
  "C03",
  "C04",
  "C05",
  "Nivel_Final",
  "Estado"
)


faltantes <- setdiff(
  columnas_necesarias,
  names(datos)
)


if (length(faltantes) > 0) {
  
  cat("\nERROR: Faltan las siguientes columnas:\n")
  print(faltantes)
  
  stop(
    "El archivo no contiene todas las columnas necesarias."
  )
  
} else {
  
  cat("\nArchivo cargado correctamente.\n")
  cat("Todas las columnas necesarias fueron encontradas.\n\n")
  
}


# Ver tabla
View(datos)


# ============================================================
# 4. INFORMACIÓN GENERAL DEL AULA
# ============================================================

cat("=========================================\n")
cat("REPORTE GENERAL DEL AULA\n")
cat("=========================================\n\n")


cat(
  "Cantidad total de estudiantes:",
  nrow(datos),
  "\n"
)


cat("\nDistribución general:\n")

print(
  table(datos$Nivel_Final)
)


# ============================================================
# 5. NIVELES DE LOGRO AD - A - B - C
# ============================================================

niveles <- datos %>%
  count(Nivel_Final)


print(niveles)


ggplot(
  niveles,
  aes(
    x = Nivel_Final,
    y = n
  )
) +
  geom_col() +
  labs(
    title = "Distribución de niveles de logro",
    x = "Nivel alcanzado",
    y = "Cantidad de estudiantes"
  )


# ============================================================
# 6. PORCENTAJE DE NIVELES DE LOGRO
# ============================================================

porcentaje <- datos %>%
  count(Nivel_Final) %>%
  mutate(
    porcentaje = round(
      n / sum(n) * 100,
      2
    )
  )


print(porcentaje)


ggplot(
  porcentaje,
  aes(
    x = "",
    y = porcentaje,
    fill = Nivel_Final
  )
) +
  geom_col() +
  coord_polar("y") +
  labs(
    title = "Porcentaje por nivel de logro"
  )


# ============================================================
# 7. ESTADO FINAL
# APROBADOS / REQUIEREN MEJORA
# ============================================================

estado <- datos %>%
  count(Estado)


print(estado)


ggplot(
  estado,
  aes(
    x = Estado,
    y = n
  )
) +
  geom_col() +
  labs(
    title = "Estado académico del aula",
    x = "Resultado",
    y = "Cantidad"
  )


# ============================================================
# 8. FUNCIÓN PARA ANALIZAR COMPETENCIAS
# ============================================================

analizar_competencia <- function(
    competencia,
    titulo
) {
  
  grafico <- datos %>%
    count(.data[[competencia]])
  
  
  print(grafico)
  
  
  print(
    ggplot(
      grafico,
      aes(
        x = .data[[competencia]],
        y = n
      )
    ) +
      geom_col() +
      labs(
        title = titulo,
        x = "Nivel de logro",
        y = "Cantidad de estudiantes"
      )
  )
}


# ============================================================
# 9. COMPETENCIAS FUNDAMENTALES
# ============================================================

analizar_competencia(
  "C01",
  "Competencia 01: Construye interpretaciones históricas"
)


analizar_competencia(
  "C02",
  "Competencia 02: Gestiona responsablemente el espacio y ambiente"
)


analizar_competencia(
  "C03",
  "Competencia 03: Gestiona responsablemente los recursos económicos"
)


# ============================================================
# 10. COMPETENCIAS TRANSVERSALES
# ============================================================

analizar_competencia(
  "C04",
  "Competencia transversal: Entornos virtuales generados por las TIC"
)


analizar_competencia(
  "C05",
  "Competencia transversal: Gestiona su aprendizaje autónomo"
)


# ============================================================
# 11. COMPARACIÓN DE TODAS LAS COMPETENCIAS
# ============================================================

competencias <- datos %>%
  select(
    C01,
    C02,
    C03,
    C04,
    C05
  )


competencias_largo <- competencias %>%
  pivot_longer(
    cols = everything(),
    names_to = "Competencia",
    values_to = "Nivel"
  )


ggplot(
  competencias_largo,
  aes(
    x = Competencia,
    fill = Nivel
  )
) +
  geom_bar() +
  labs(
    title = "Comparación general de competencias",
    x = "Competencia",
    y = "Cantidad de estudiantes"
  )


# ============================================================
# 12. PORCENTAJE DE LOGRO POR COMPETENCIA
# ============================================================

porcentaje_competencias <- competencias_largo %>%
  group_by(
    Competencia,
    Nivel
  ) %>%
  summarise(
    Cantidad = n(),
    .groups = "drop_last"
  ) %>%
  mutate(
    Porcentaje = round(
      Cantidad / sum(Cantidad) * 100,
      2
    )
  ) %>%
  ungroup()


print(porcentaje_competencias)


# ============================================================
# 13. NIVEL PREDOMINANTE
# ============================================================

nivel_mayor <- datos %>%
  count(Nivel_Final) %>%
  arrange(desc(n)) %>%
  slice(1)


cat("\n=========================================\n")

cat(
  "El nivel predominante del aula es:",
  nivel_mayor$Nivel_Final,
  "\n"
)

cat(
  "Cantidad de estudiantes:",
  nivel_mayor$n,
  "\n"
)

cat("=========================================\n")


# ============================================================
# FIN DEL ANÁLISIS
# ============================================================