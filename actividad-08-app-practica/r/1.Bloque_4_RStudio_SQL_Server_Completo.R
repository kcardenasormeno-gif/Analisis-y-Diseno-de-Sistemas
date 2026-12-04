# ============================================================
# ACTIVIDAD SEMANA 11 - ANALISIS Y DISENO DE SISTEMAS
# BLOQUE 4: CONEXION SQL SERVER - RSTUDIO
# Base de datos: BD_Hospitalaria_Bloque3_2026

# ============================================================

# ------------------------------------------------------------
# CONSULTA 1 - INSTALAR LOS PAQUETES NECESARIOS
# Se instalaran solamente los paquetes que falten.
# ------------------------------------------------------------

paquetes <- c(
  "odbc", "DBI", "dplyr", "dbplyr",
  "ggplot2", "tidyr", "shiny", "lubridate"
)

paquetes_faltantes <- paquetes[
  !vapply(paquetes, requireNamespace, logical(1), quietly = TRUE)
]

if (length(paquetes_faltantes) > 0) {
  install.packages(paquetes_faltantes, repos = "https://cloud.r-project.org")
}

# ------------------------------------------------------------
# CONSULTA 2 - CARGAR LOS PAQUETES
# ------------------------------------------------------------

suppressPackageStartupMessages({
  library(odbc)
  library(DBI)
  library(dplyr)
  library(dbplyr)
  library(ggplot2)
  library(tidyr)
  library(lubridate)
})

cat("Paquetes cargados correctamente.\n")

# ------------------------------------------------------------
# CONSULTA 3 - IDENTIFICAR EL CONTROLADOR ODBC INSTALADO
# El programa selecciona automaticamente el controlador disponible.
# ------------------------------------------------------------

drivers <- odbc::odbcListDrivers()
print(drivers)

if (!"name" %in% names(drivers)) {
  stop("No se pudo identificar la lista de controladores ODBC.")
}

controladores_preferidos <- c(
  "ODBC Driver 18 for SQL Server",
  "ODBC Driver 17 for SQL Server",
  "ODBC Driver 13 for SQL Server",
  "SQL Server Native Client 11.0",
  "SQL Server"
)

controladores_disponibles <- controladores_preferidos[
  controladores_preferidos %in% drivers$name
]

if (length(controladores_disponibles) == 0) {
  stop(paste(
    "No se encontro un controlador ODBC compatible con SQL Server.",
    "Instala ODBC Driver 18 o 17 for SQL Server y vuelve a ejecutar el archivo."
  ))
}

driver_sql <- controladores_disponibles[1]
cat("Controlador seleccionado:", driver_sql, "\n")

# ------------------------------------------------------------
# CONSULTA 4 - CONECTAR RSTUDIO CON SQL SERVER
# Servidor local y autenticacion de Windows.
# ------------------------------------------------------------

servidor_sql <- "localhost"
base_datos <- "BD_Hospitalaria_Bloque3_2026"

conexion <- DBI::dbConnect(
  odbc::odbc(),
  Driver = driver_sql,
  Server = servidor_sql,
  Database = base_datos,
  Trusted_Connection = "Yes",
  TrustServerCertificate = "Yes"
)

cat("Conexion realizada correctamente.\n")

# ------------------------------------------------------------
# CONSULTA 5 - COMPROBAR LA CONEXION Y LAS TABLAS
# ------------------------------------------------------------

print(DBI::dbGetQuery(conexion, "SELECT DB_NAME() AS Base_Datos"))

tablas_necesarias <- c(
  "Paciente", "Medico", "Especialidad", "Cita", "Diagnostico"
)

tablas_existentes <- DBI::dbGetQuery(
  conexion,
  "SELECT TABLE_NAME FROM INFORMATION_SCHEMA.TABLES WHERE TABLE_SCHEMA = 'dbo' AND TABLE_TYPE = 'BASE TABLE'"
)$TABLE_NAME

tablas_faltantes <- setdiff(tablas_necesarias, tablas_existentes)

if (length(tablas_faltantes) > 0) {
  stop(paste(
    "Faltan tablas en la base de datos:",
    paste(tablas_faltantes, collapse = ", "),
    ". Verifica que el Bloque 3 se haya ejecutado correctamente."
  ))
}

cat("Las cinco tablas del sistema hospitalario estan disponibles.\n")

# ------------------------------------------------------------
# CONSULTA 6 - CONSULTAR LOS PACIENTES CON DPLYR
# ------------------------------------------------------------

pacientes <- tbl(conexion, in_schema("dbo", "Paciente")) %>%
  collect()

print(pacientes)

# ------------------------------------------------------------
# CONSULTA 7 - CONSULTAR LAS CITAS CON DPLYR
# Se relacionan citas, pacientes, medicos y especialidades.
# ------------------------------------------------------------

pacientes_sql <- tbl(conexion, in_schema("dbo", "Paciente")) %>%
  select(ID_Paciente, Nombres, Apellidos) %>%
  rename(
    Nombres_Paciente = Nombres,
    Apellidos_Paciente = Apellidos
  )

medicos_sql <- tbl(conexion, in_schema("dbo", "Medico")) %>%
  select(ID_Medico, Nombres, Apellidos) %>%
  rename(
    Nombres_Medico = Nombres,
    Apellidos_Medico = Apellidos
  )

especialidades_sql <- tbl(conexion, in_schema("dbo", "Especialidad")) %>%
  select(ID_Especialidad, Nombre) %>%
  rename(Nombre_Especialidad = Nombre)

citas <- tbl(conexion, in_schema("dbo", "Cita")) %>%
  left_join(pacientes_sql, by = "ID_Paciente") %>%
  left_join(medicos_sql, by = "ID_Medico") %>%
  left_join(especialidades_sql, by = "ID_Especialidad") %>%
  select(
    ID_Cita, Fecha, Hora, Estado,
    ID_Paciente, Nombres_Paciente, Apellidos_Paciente,
    ID_Medico, Nombres_Medico, Apellidos_Medico,
    Nombre_Especialidad
  ) %>%
  collect()

print(citas)

if (nrow(citas) == 0) {
  stop("No hay citas registradas para realizar el analisis.")
}

# ------------------------------------------------------------
# CONSULTA 8 - RESUMEN ESTADISTICO DE CITAS POR ESPECIALIDAD
# ------------------------------------------------------------

resumen <- citas %>%
  count(Nombre_Especialidad, name = "Total_Citas") %>%
  arrange(desc(Total_Citas))

print(resumen)

# ------------------------------------------------------------
# CONSULTA 9 - GRAFICO DE CITAS POR ESPECIALIDAD
# ------------------------------------------------------------

grafico_citas <- ggplot(
  resumen,
  aes(x = Nombre_Especialidad, y = Total_Citas)
) +
  geom_col() +
  labs(
    title = "Cantidad de citas por especialidad",
    x = "Especialidad",
    y = "Total de citas"
  ) +
  theme_minimal()

print(grafico_citas)

# ------------------------------------------------------------
# CONSULTA 10 - GUARDAR EL RESUMEN EN SQL SERVER
# Si la tabla ya existe, se reemplaza por el nuevo resumen.
# ------------------------------------------------------------

DBI::dbWriteTable(
  conexion,
  DBI::Id(schema = "dbo", table = "Resumen_Citas_R"),
  resumen,
  overwrite = TRUE,
  row.names = FALSE
)

cat("Resumen guardado correctamente en SQL Server.\n")

# ------------------------------------------------------------
# CONSULTA 11 - VERIFICAR LOS DATOS GUARDADOS EN SQL SERVER
# ------------------------------------------------------------

resumen_guardado <- DBI::dbReadTable(
  conexion,
  DBI::Id(schema = "dbo", table = "Resumen_Citas_R")
)

print(resumen_guardado)

# ------------------------------------------------------------
# CONSULTA 12 - CERRAR LA CONEXION
# ------------------------------------------------------------

if (DBI::dbIsValid(conexion)) {
  DBI::dbDisconnect(conexion)
}

cat("BLOQUE 4 FINALIZADO CORRECTAMENTE.\n")
