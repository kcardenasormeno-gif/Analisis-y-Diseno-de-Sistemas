# ============================================================
# NEXA 3.6 - INSTITUTIONAL EDITION | BASE FUNCIONAL Y DATOS COMPATIBLES CON NEXA 3.1
# Edición institucional | RStudio + Shiny + SQL Server | Importación compatible con NEXA 3.1
# Perfiles: DIRECCION, DOCENTE y ESTUDIANTE
# 10 areas | 26 competencias | 3 estudiantes | 8 unidades
# Persistencia operativa en SQL Server; respaldos exportables en formato RDS.
# ============================================================

# 1. PAQUETES -------------------------------------------------
paquetes <- c("shiny", "bslib", "sodium", "DBI", "odbc")
faltantes <- paquetes[!vapply(paquetes, requireNamespace, logical(1), quietly = TRUE)]
if (length(faltantes) > 0) {
  install.packages(faltantes, repos = "https://cloud.r-project.org")
}
library(shiny)
library(bslib)

options(shiny.maxRequestSize = 20 * 1024^2)

# 2. CONEXION SQL SERVER Y CATALOGO ACADEMICO -----------------
# NEXA 3.6 utiliza SQL Server como almacenamiento principal.
# La base de pruebas se mantiene separada de la base anterior.
directorio_datos <- "datos"
directorio_respaldos <- file.path(directorio_datos, "backups")
if (!dir.exists(directorio_datos)) dir.create(directorio_datos, recursive = TRUE)
if (!dir.exists(directorio_respaldos)) dir.create(directorio_respaldos, recursive = TRUE)

# La carpeta de respaldos conserva exportaciones RDS descargables.
# No es el almacenamiento operativo de NEXA 3.6.
archivo_datos <- file.path(directorio_datos, "nexa31_datos.rds")
archivo_usuarios <- "usuarios_iniciales.csv"

if (exists("con_nexa36", inherits = FALSE)) {
  conexion_anterior <- get("con_nexa36", inherits = FALSE)
  if (tryCatch(DBI::dbIsValid(conexion_anterior), error = function(e) FALSE)) {
    try(DBI::dbDisconnect(conexion_anterior), silent = TRUE)
  }
}

con_nexa36 <- tryCatch(
  DBI::dbConnect(
    odbc::odbc(),
    Driver = "ODBC Driver 18 for SQL Server",
    Server = "localhost",
    Database = "NEXA_36_PRUEBAS",
    Trusted_Connection = "Yes",
    Encrypt = "Yes",
    TrustServerCertificate = "Yes"
  ),
  error = function(e) {
    stop(
      paste0(
        "No se pudo conectar con SQL Server. Verifica que el servicio esté iniciado, ",
        "que exista NEXA_36_PRUEBAS y que esté instalado ODBC Driver 18. Detalle: ",
        conditionMessage(e)
      )
    )
  }
)

base_sql_actual <- DBI::dbGetQuery(
  con_nexa36,
  "SELECT DB_NAME() AS BaseActual"
)$BaseActual[1]

if (!identical(toupper(as.character(base_sql_actual)), "NEXA_36_PRUEBAS")) {
  stop("NEXA 3.6 se detuvo porque la conexión no apunta a NEXA_36_PRUEBAS.")
}

# Los catálogos académicos se leen desde SQL Server.
unidades_academicas <- DBI::dbGetQuery(
  con_nexa36,
  "SELECT unidad, numero, bimestre FROM dbo.Unidades ORDER BY numero"
)
unidades_academicas$numero <- as.integer(unidades_academicas$numero)

competencias_catalogo <- DBI::dbGetQuery(
  con_nexa36,
  paste(
    "SELECT curso AS area, competencia, descripcion",
    "FROM dbo.Competencias",
    "ORDER BY curso, competencia"
  )
)

# Mantener el orden curricular original de NEXA 3.5 en los menús y reportes.
orden_areas <- c(
  "Matemática",
  "Comunicación",
  "Inglés como lengua extranjera",
  "Ciencia y Tecnología",
  "Ciencias Sociales",
  "Desarrollo Personal, Ciudadanía y Cívica",
  "Educación para el Trabajo (EPT)",
  "Arte y Cultura",
  "Educación Física",
  "Educación Religiosa"
)

orden_competencias <- c(
  "Resuelve problemas de cantidad",
  "Resuelve problemas de regularidad, equivalencia y cambio",
  "Resuelve problemas de forma, movimiento y localización",
  "Resuelve problemas de gestión de datos e incertidumbre",
  "Se comunica oralmente en su lengua materna",
  "Lee diversos tipos de textos escritos en su lengua materna",
  "Escribe diversos tipos de textos en su lengua materna",
  "Se comunica oralmente en inglés como lengua extranjera",
  "Lee diversos tipos de textos en inglés como lengua extranjera",
  "Escribe diversos tipos de textos en inglés como lengua extranjera",
  "Indaga mediante métodos científicos para construir sus conocimientos",
  "Explica el mundo físico basándose en conocimientos sobre los seres vivos, materia y energía, biodiversidad, Tierra y universo",
  "Diseña y construye soluciones tecnológicas para resolver problemas de su entorno",
  "Construye interpretaciones históricas",
  "Gestiona responsablemente el espacio y el ambiente",
  "Gestiona responsablemente los recursos económicos",
  "Construye su identidad",
  "Convive y participa democráticamente en la búsqueda del bien común",
  "Gestiona proyectos de emprendimiento económico o social",
  "Aprecia de manera crítica manifestaciones artístico-culturales",
  "Crea proyectos desde los lenguajes artísticos",
  "Se desenvuelve de manera autónoma a través de su motricidad",
  "Asume una vida saludable",
  "Interactúa a través de sus habilidades sociomotrices",
  "Construye su identidad como persona humana, amada por Dios, digna, libre y trascendente",
  "Asume la experiencia del encuentro personal y comunitario con Dios en su proyecto de vida en coherencia con su creencia religiosa"
)

competencias_catalogo$area <- as.character(competencias_catalogo$area)
competencias_catalogo$competencia <- as.character(competencias_catalogo$competencia)
competencias_catalogo <- competencias_catalogo[
  order(
    match(competencias_catalogo$area, orden_areas),
    match(competencias_catalogo$competencia, orden_competencias)
  ),
  ,
  drop = FALSE
]

if (nrow(unidades_academicas) != 8L) {
  stop("El catálogo SQL de NEXA debe contener exactamente 8 unidades.")
}
if (nrow(competencias_catalogo) != 26L) {
  stop("El catálogo SQL de NEXA debe contener exactamente 26 competencias.")
}
if (!setequal(unique(competencias_catalogo$area), orden_areas) ||
    !all(competencias_catalogo$competencia %in% orden_competencias)) {
  stop("El catálogo SQL no coincide con las áreas y competencias originales de NEXA.")
}

escala_calificacion <- c("AD", "A", "B", "C")
bimestres <- unique(unidades_academicas$bimestre)
areas_curriculares <- unique(competencias_catalogo$area)

# SQL DATETIME2 <-> formato legible que utiliza la interfaz original.
formatear_fecha_desde_sql <- function(x) {
  if (inherits(x, "POSIXt")) {
    return(format(x, "%d/%m/%Y %H:%M"))
  }
  as.character(x)
}

convertir_fecha_para_sql <- function(x) {
  if (inherits(x, "POSIXt")) return(as.POSIXct(x))
  x <- as.character(x)
  x[!nzchar(trimws(x))] <- NA_character_
  salida <- as.POSIXct(
    x,
    format = "%d/%m/%Y %H:%M",
    tz = ""
  )
  pendientes <- is.na(salida) & !is.na(x)
  if (any(pendientes)) {
    salida[pendientes] <- as.POSIXct(
      x[pendientes],
      format = "%Y-%m-%d %H:%M:%OS",
      tz = ""
    )
  }
  salida
}

cargar_estado_sql <- function(con = con_nexa36) {
  if (!DBI::dbIsValid(con)) {
    stop("La conexión con SQL Server no está disponible.")
  }
  
  usuarios_sql <- DBI::dbGetQuery(
    con,
    paste(
      "SELECT usuario, hash_clave, rol, nombre, area",
      "FROM dbo.Usuarios ORDER BY usuario"
    )
  )
  
  docentes_sql <- DBI::dbGetQuery(
    con,
    paste(
      "SELECT d.usuario, u.nombre, u.area",
      "FROM dbo.Docentes AS d",
      "INNER JOIN dbo.Usuarios AS u ON u.usuario = d.usuario"
    )
  )
  docentes_sql <- docentes_sql[
    order(match(docentes_sql$area, orden_areas)),
    ,
    drop = FALSE
  ]
  
  estudiantes_sql <- DBI::dbGetQuery(
    con,
    paste(
      "SELECT e.usuario, u.nombre",
      "FROM dbo.Estudiantes AS e",
      "INNER JOIN dbo.Usuarios AS u ON u.usuario = e.usuario",
      "ORDER BY u.nombre"
    )
  )
  
  cursos_sql <- DBI::dbGetQuery(
    con,
    "SELECT curso, docente_usuario FROM dbo.Cursos"
  )
  cursos_sql <- cursos_sql[
    order(match(cursos_sql$curso, orden_areas)),
    ,
    drop = FALSE
  ]
  
  planificacion_sql <- DBI::dbGetQuery(
    con,
    paste(
      "SELECT curso, unidad, titulo, proposito, descripcion",
      "FROM dbo.Planificaciones"
    )
  )
  planificacion_sql <- planificacion_sql[
    order(
      match(planificacion_sql$curso, orden_areas),
      match(planificacion_sql$unidad, unidades_academicas$unidad)
    ),
    ,
    drop = FALSE
  ]
  
  calificaciones_sql <- DBI::dbGetQuery(
    con,
    paste(
      "SELECT curso, competencia, estudiante_usuario, unidad,",
      "calificacion, docente_usuario, fecha_hora",
      "FROM dbo.Calificaciones"
    )
  )
  calificaciones_sql$fecha_hora <- formatear_fecha_desde_sql(
    calificaciones_sql$fecha_hora
  )
  
  cierres_sql <- DBI::dbGetQuery(
    con,
    paste(
      "SELECT curso, unidad, cerrada, fecha_hora, usuario",
      "FROM dbo.CierresUnidades"
    )
  )
  cierres_sql$cerrada <- as.logical(cierres_sql$cerrada)
  cierres_sql$fecha_hora <- formatear_fecha_desde_sql(cierres_sql$fecha_hora)
  
  historial_sql <- DBI::dbGetQuery(
    con,
    paste(
      "SELECT fecha_hora, usuario, rol, accion, detalle",
      "FROM dbo.HistorialActividad ORDER BY historial_id"
    )
  )
  historial_sql$fecha_hora <- formatear_fecha_desde_sql(
    historial_sql$fecha_hora
  )
  
  observaciones_sql <- DBI::dbGetQuery(
    con,
    paste(
      "SELECT curso, estudiante_usuario, unidad, observacion,",
      "docente_usuario, fecha_hora",
      "FROM dbo.Observaciones"
    )
  )
  observaciones_sql$fecha_hora <- formatear_fecha_desde_sql(
    observaciones_sql$fecha_hora
  )
  
  if (nrow(usuarios_sql) != 14L ||
      nrow(docentes_sql) != 10L ||
      nrow(estudiantes_sql) != 3L ||
      nrow(cursos_sql) != 10L ||
      nrow(planificacion_sql) != 80L) {
    stop(
      "Los datos maestros de NEXA_36_PRUEBAS no coinciden con la migración verificada. ",
      "No se iniciará la aplicación para evitar trabajar con datos incompletos."
    )
  }
  
  list(
    version = "3.6",
    usuarios = usuarios_sql,
    docentes = docentes_sql,
    estudiantes = estudiantes_sql,
    cursos = cursos_sql,
    planificacion = planificacion_sql,
    calificaciones = calificaciones_sql,
    cierres = cierres_sql,
    historial = historial_sql,
    observaciones = observaciones_sql
  )
}

guardar_estado_sql <- function(estado, con = con_nexa36) {
  if (!DBI::dbIsValid(con)) {
    stop("La conexión con SQL Server no está disponible.")
  }
  
  # Las tablas maestras Usuarios, Docentes, Estudiantes y Cursos ya existen.
  # NEXA 3.6 no ofrece CRUD para cambiar docentes/estudiantes/cursos;
  # por eso se conservan sus relaciones y solo se actualizan datos de Usuarios.
  # Competencias y Unidades son catálogos de solo lectura administrados en SQL.
  
  usuarios_sql <- estado$usuarios
  columnas_usuarios <- c("usuario", "hash_clave", "rol", "nombre", "area")
  usuarios_sql <- usuarios_sql[, columnas_usuarios, drop = FALSE]
  
  plan_sql <- estado$planificacion[
    , c("curso", "unidad", "titulo", "proposito", "descripcion"),
    drop = FALSE
  ]
  
  notas_sql <- estado$calificaciones[
    , c("curso", "competencia", "estudiante_usuario", "unidad",
        "calificacion", "docente_usuario", "fecha_hora"),
    drop = FALSE
  ]
  notas_sql$fecha_hora <- convertir_fecha_para_sql(notas_sql$fecha_hora)
  
  cierres_sql <- estado$cierres[
    , c("curso", "unidad", "cerrada", "fecha_hora", "usuario"),
    drop = FALSE
  ]
  cierres_sql$cerrada <- as.logical(cierres_sql$cerrada)
  cierres_sql$fecha_hora <- convertir_fecha_para_sql(cierres_sql$fecha_hora)
  
  observaciones_sql <- estado$observaciones[
    , c("curso", "estudiante_usuario", "unidad", "observacion",
        "docente_usuario", "fecha_hora"),
    drop = FALSE
  ]
  observaciones_sql$fecha_hora <- convertir_fecha_para_sql(
    observaciones_sql$fecha_hora
  )
  
  historial_sql <- estado$historial[
    , c("fecha_hora", "usuario", "rol", "accion", "detalle"),
    drop = FALSE
  ]
  historial_sql$fecha_hora <- convertir_fecha_para_sql(
    historial_sql$fecha_hora
  )
  
  insertar_si_hay_datos <- function(tabla, datos) {
    if (nrow(datos) > 0L) {
      DBI::dbWriteTable(
        con,
        DBI::Id(schema = "dbo", table = tabla),
        datos,
        append = TRUE,
        row.names = FALSE
      )
    }
  }
  
  DBI::dbWithTransaction(con, {
    # Eliminar primero las tablas hijas para respetar las claves foráneas.
    DBI::dbExecute(con, "DELETE FROM dbo.Calificaciones")
    DBI::dbExecute(con, "DELETE FROM dbo.Observaciones")
    DBI::dbExecute(con, "DELETE FROM dbo.CierresUnidades")
    DBI::dbExecute(con, "DELETE FROM dbo.Planificaciones")
    DBI::dbExecute(con, "DELETE FROM dbo.HistorialActividad")
    
    # Actualizar usuarios existentes sin reemplazar ni volver a generar hashes.
    for (i in seq_len(nrow(usuarios_sql))) {
      afectadas <- DBI::dbExecute(
        con,
        paste(
          "UPDATE dbo.Usuarios",
          "SET hash_clave = ?, rol = ?, nombre = ?, area = ?",
          "WHERE usuario = ?"
        ),
        params = list(
          as.character(usuarios_sql$hash_clave[i]),
          as.character(usuarios_sql$rol[i]),
          as.character(usuarios_sql$nombre[i]),
          as.character(usuarios_sql$area[i]),
          as.character(usuarios_sql$usuario[i])
        )
      )
      if (is.numeric(afectadas) && length(afectadas) == 1L &&
          !is.na(afectadas) && afectadas == 0L) {
        stop(paste("No se encontró el usuario SQL:", usuarios_sql$usuario[i]))
      }
    }
    
    # Insertar nuevamente las tablas operativas.
    insertar_si_hay_datos("Planificaciones", plan_sql)
    insertar_si_hay_datos("Calificaciones", notas_sql)
    insertar_si_hay_datos("Observaciones", observaciones_sql)
    insertar_si_hay_datos("CierresUnidades", cierres_sql)
    # historial_id es IDENTITY: SQL Server lo genera automáticamente.
    insertar_si_hay_datos("HistorialActividad", historial_sql)
  })
  
  invisible(TRUE)
}

# 3. COMPATIBILIDAD DE RESPALDOS RDS LEGADOS -----------------
# Las funciones de esta sección conservan compatibilidad con respaldos
# NEXA 3.1. No se utilizan para iniciar NEXA 3.6: SQL Server es la fuente.
leer_usuarios_iniciales <- function() {
  if (!file.exists(archivo_usuarios)) {
    stop("No se encuentra usuarios_iniciales.csv. Coloca ese archivo junto a app.R.")
  }
  x <- utils::read.csv(archivo_usuarios, stringsAsFactors = FALSE,
                       na.strings = c("", "NA"), check.names = FALSE,
                       fileEncoding = "UTF-8")
  requeridas <- c("usuario", "clave", "rol", "nombre", "area")
  if (!all(requeridas %in% names(x))) {
    stop("usuarios_iniciales.csv debe contener: usuario, clave, rol, nombre y area.")
  }
  x <- x[, requeridas, drop = FALSE]
  x$usuario <- trimws(as.character(x$usuario))
  x$clave <- as.character(x$clave)
  x$rol <- toupper(trimws(as.character(x$rol)))
  x$nombre <- trimws(as.character(x$nombre))
  x$area <- ifelse(is.na(x$area), "", trimws(as.character(x$area)))
  if (any(!nzchar(x$usuario)) || any(!nzchar(x$clave)) || any(!nzchar(x$nombre))) {
    stop("Hay usuarios, contraseñas o nombres vacíos en usuarios_iniciales.csv.")
  }
  if (anyDuplicated(x$usuario)) stop("Hay nombres de usuario duplicados en usuarios_iniciales.csv.")
  if (sum(x$rol == "DIRECTOR") != 1 || sum(x$rol == "DOCENTE") != 10 || sum(x$rol == "ESTUDIANTE") != 3) {
    stop("El archivo de usuarios debe incluir 1 director, 10 docentes y 3 estudiantes.")
  }
  if (!setequal(x$area[x$rol == "DOCENTE"], areas_curriculares)) {
    stop("Cada docente debe tener asignada exactamente una de las 10 áreas curriculares.")
  }
  x
}

crear_estado_inicial <- function() {
  cfg <- leer_usuarios_iniciales()
  usuarios <- data.frame(
    usuario = cfg$usuario,
    hash_clave = vapply(cfg$clave, function(z) as.character(sodium::password_store(z)), character(1)),
    rol = cfg$rol,
    nombre = cfg$nombre,
    area = cfg$area,
    stringsAsFactors = FALSE
  )
  docentes <- cfg[cfg$rol == "DOCENTE", c("usuario", "nombre", "area"), drop = FALSE]
  estudiantes <- cfg[cfg$rol == "ESTUDIANTE", c("usuario", "nombre"), drop = FALSE]
  cursos <- data.frame(
    curso = areas_curriculares,
    docente_usuario = docentes$usuario[match(areas_curriculares, docentes$area)],
    stringsAsFactors = FALSE
  )
  planificacion <- expand.grid(
    curso = areas_curriculares,
    unidad = unidades_academicas$unidad,
    stringsAsFactors = FALSE
  )
  planificacion$titulo <- planificacion$unidad
  planificacion$proposito <- ""
  planificacion$descripcion <- ""
  calificaciones <- data.frame(
    curso = character(), competencia = character(), estudiante_usuario = character(),
    unidad = character(), calificacion = character(), docente_usuario = character(),
    fecha_hora = character(), stringsAsFactors = FALSE
  )
  cierres <- data.frame(
    curso = character(), unidad = character(), cerrada = logical(),
    fecha_hora = character(), usuario = character(), stringsAsFactors = FALSE
  )
  historial <- data.frame(
    fecha_hora = character(), usuario = character(), rol = character(),
    accion = character(), detalle = character(), stringsAsFactors = FALSE
  )
  observaciones <- data.frame(
    curso = character(), estudiante_usuario = character(), unidad = character(),
    observacion = character(), docente_usuario = character(), fecha_hora = character(),
    stringsAsFactors = FALSE
  )
  list(version = "3.1", usuarios = usuarios, docentes = docentes,
       estudiantes = estudiantes, cursos = cursos,
       planificacion = planificacion, calificaciones = calificaciones,
       cierres = cierres, historial = historial, observaciones = observaciones)
}

validar_estado_guardado <- function(x) {
  if (!is.list(x) || is.null(x$version) || !(as.character(x$version) %in% c("3.1", "3.6"))) {
    stop("El archivo no corresponde a un respaldo compatible de NEXA 3.1 o 3.6.")
  }
  tablas <- c("usuarios", "docentes", "estudiantes", "cursos", "planificacion", "calificaciones", "cierres", "historial")
  columnas <- list(
    usuarios = c("usuario", "hash_clave", "rol", "nombre", "area"),
    docentes = c("usuario", "nombre", "area"),
    estudiantes = c("usuario", "nombre"),
    cursos = c("curso", "docente_usuario"),
    planificacion = c("curso", "unidad", "titulo", "proposito", "descripcion"),
    calificaciones = c("curso", "competencia", "estudiante_usuario", "unidad", "calificacion", "docente_usuario", "fecha_hora"),
    cierres = c("curso", "unidad", "cerrada", "fecha_hora", "usuario"),
    historial = c("fecha_hora", "usuario", "rol", "accion", "detalle")
  )
  if (!all(tablas %in% names(x))) stop("El archivo de datos está incompleto: faltan tablas necesarias.")
  for (nm in tablas) {
    if (!is.data.frame(x[[nm]]) || !all(columnas[[nm]] %in% names(x[[nm]]))) {
      stop(paste0("La tabla '", nm, "' no tiene la estructura esperada. El archivo original se conservará."))
    }
  }
  if (!is.null(x$observaciones)) {
    columnas_obs <- c("curso", "estudiante_usuario", "unidad", "observacion", "docente_usuario", "fecha_hora")
    if (!is.data.frame(x$observaciones) || !all(columnas_obs %in% names(x$observaciones))) {
      stop("La tabla de observaciones no tiene la estructura esperada. El archivo original se conservará.")
    }
  }
  invisible(TRUE)
}

crear_copia_seguridad_archivo <- function(origen, etiqueta = "auto") {
  if (!file.exists(origen)) return(NA_character_)
  dir.create(directorio_respaldos, showWarnings = FALSE, recursive = TRUE)
  destino <- tempfile(
    pattern = paste0("NEXA_3_6_", etiqueta, "_"),
    tmpdir = directorio_respaldos,
    fileext = ".rds"
  )
  if (!file.copy(origen, destino, overwrite = FALSE)) {
    stop("No se pudo crear la copia de seguridad. El archivo principal no será modificado.")
  }
  tryCatch(readRDS(destino), error = function(e) {
    unlink(destino)
    stop("La copia de seguridad no superó la verificación de lectura.")
  })
  destino
}

crear_copia_seguridad_estado <- function(estado, etiqueta = "manual") {
  dir.create(directorio_respaldos, showWarnings = FALSE, recursive = TRUE)
  destino <- tempfile(
    pattern = paste0("NEXA_3_6_", etiqueta, "_"),
    tmpdir = directorio_respaldos,
    fileext = ".rds"
  )
  saveRDS(estado, destino, version = 3)
  invisible(readRDS(destino))
  destino
}

limpiar_respaldos_antiguos <- function(maximo = 30L) {
  if (!dir.exists(directorio_respaldos)) return(invisible(NULL))
  archivos <- list.files(directorio_respaldos, pattern = "\\.rds$", full.names = TRUE)
  # Solo rotar copias automáticas; conservar respaldos manuales, de reinicio,
  # restauración y archivos puestos en cuarentena para recuperación.
  automaticos <- archivos[grepl("^NEXA_3_6_(automatico|antes_de_inicio)_", basename(archivos))]
  if (length(automaticos) <= maximo) return(invisible(NULL))
  info <- file.info(automaticos)
  orden <- order(info$mtime, decreasing = TRUE, na.last = TRUE)
  antiguos <- automaticos[orden[seq.int(maximo + 1L, length(orden))]]
  unlink(antiguos)
  invisible(NULL)
}

guardar_estado_atomico <- function(estado, crear_respaldo = TRUE) {
  dir.create(directorio_datos, showWarnings = FALSE, recursive = TRUE)
  validar_estado_guardado(estado)
  respaldo <- NULL
  if (file.exists(archivo_datos) && isTRUE(crear_respaldo)) {
    respaldo <- crear_copia_seguridad_archivo(archivo_datos, "automatico")
  }
  temporal <- tempfile(pattern = ".nexa_3_6_tmp_", tmpdir = directorio_datos, fileext = ".rds")
  on.exit(if (file.exists(temporal)) unlink(temporal), add = TRUE)
  saveRDS(estado, temporal, version = 3)
  validar_estado_guardado(readRDS(temporal))
  if (file.exists(archivo_datos) && !isTRUE(file.remove(archivo_datos))) {
    stop("No se pudo preparar el reemplazo del archivo principal. El respaldo permanece intacto.")
  }
  if (!isTRUE(file.rename(temporal, archivo_datos))) {
    if (!is.null(respaldo) && file.exists(respaldo)) {
      file.copy(respaldo, archivo_datos, overwrite = TRUE)
    }
    stop("No se pudo completar el guardado. Se intentó conservar/restaurar la copia anterior.")
  }
  verificado <- tryCatch(readRDS(archivo_datos), error = function(e) NULL)
  if (is.null(verificado)) {
    if (!is.null(respaldo) && file.exists(respaldo)) file.copy(respaldo, archivo_datos, overwrite = TRUE)
    stop("La verificación final del archivo falló. Se restauró la copia anterior cuando estuvo disponible.")
  }
  validar_estado_guardado(verificado)
  limpiar_respaldos_antiguos(30L)
  invisible(TRUE)
}

normalizar_estado <- function(x, inicial) {
  validar_estado_guardado(x)
  tablas <- c("usuarios", "docentes", "estudiantes", "cursos", "planificacion", "calificaciones", "cierres", "historial")
  columnas <- list(
    usuarios = c("usuario", "hash_clave", "rol", "nombre", "area"),
    docentes = c("usuario", "nombre", "area"),
    estudiantes = c("usuario", "nombre"),
    cursos = c("curso", "docente_usuario"),
    planificacion = c("curso", "unidad", "titulo", "proposito", "descripcion"),
    calificaciones = c("curso", "competencia", "estudiante_usuario", "unidad", "calificacion", "docente_usuario", "fecha_hora"),
    cierres = c("curso", "unidad", "cerrada", "fecha_hora", "usuario"),
    historial = c("fecha_hora", "usuario", "rol", "accion", "detalle")
  )
  for (nm in tablas) x[[nm]] <- x[[nm]][, columnas[[nm]], drop = FALSE]
  
  columnas_obs <- c("curso", "estudiante_usuario", "unidad", "observacion", "docente_usuario", "fecha_hora")
  if (is.null(x$observaciones)) {
    x$observaciones <- data.frame(
      curso = character(), estudiante_usuario = character(), unidad = character(),
      observacion = character(), docente_usuario = character(), fecha_hora = character(),
      stringsAsFactors = FALSE
    )
  } else {
    if (!is.data.frame(x$observaciones) || !all(columnas_obs %in% names(x$observaciones))) {
      stop("La tabla de observaciones del respaldo no es compatible.")
    }
    x$observaciones <- x$observaciones[, columnas_obs, drop = FALSE]
  }
  
  # Completar catálogos faltantes sin eliminar filas ni calificaciones existentes.
  for (i in seq_len(nrow(inicial$cursos))) {
    a <- inicial$cursos$curso[i]
    if (!a %in% x$cursos$curso) x$cursos <- rbind(x$cursos, inicial$cursos[i, , drop = FALSE])
  }
  for (i in seq_len(nrow(inicial$planificacion))) {
    f <- inicial$planificacion[i, , drop = FALSE]
    if (!any(x$planificacion$curso == f$curso & x$planificacion$unidad == f$unidad)) {
      x$planificacion <- rbind(x$planificacion, f)
    }
  }
  x$version <- "3.6"
  x
}

sincronizar_cuentas_estado <- function(estado, inicial) {
  cuentas_csv <- inicial$usuarios
  for (i in seq_len(nrow(cuentas_csv))) {
    posicion <- match(cuentas_csv$usuario[i], estado$usuarios$usuario)
    if (is.na(posicion)) {
      estado$usuarios <- rbind(estado$usuarios, cuentas_csv[i, , drop = FALSE])
    } else {
      # Actualiza datos institucionales, pero conserva el hash guardado para
      # que el cambio de contraseña realizado desde NEXA no se pierda al reiniciar.
      estado$usuarios$rol[posicion] <- cuentas_csv$rol[i]
      estado$usuarios$nombre[posicion] <- cuentas_csv$nombre[i]
      estado$usuarios$area[posicion] <- cuentas_csv$area[i]
    }
  }
  # Las cuentas retiradas del CSV se conservan para trazabilidad, pero pierden acceso.
  inactivas <- !estado$usuarios$usuario %in% cuentas_csv$usuario
  estado$usuarios$rol[inactivas] <- "INACTIVO"
  estado$docentes <- inicial$docentes
  estado$estudiantes <- inicial$estudiantes
  estado$cursos <- inicial$cursos
  estado
}

cargar_estado <- function() {
  inicial <- crear_estado_inicial()
  dir.create(directorio_datos, showWarnings = FALSE, recursive = TRUE)
  dir.create(directorio_respaldos, showWarnings = FALSE, recursive = TRUE)
  
  if (!file.exists(archivo_datos)) {
    guardar_estado_atomico(inicial, crear_respaldo = FALSE)
    return(inicial)
  }
  
  leer_y_normalizar <- function(ruta) {
    objeto <- readRDS(ruta)
    normalizar_estado(objeto, inicial)
  }
  
  estado <- tryCatch(leer_y_normalizar(archivo_datos), error = function(e) e)
  if (!inherits(estado, "error")) {
    # Copia previa al primer inicio de esta versión; no modifica el RDS original.
    try(crear_copia_seguridad_archivo(archivo_datos, "antes_de_inicio"), silent = TRUE)
  } else {
    # Conservar una copia del archivo problemático antes de intentar recuperación.
    try(crear_copia_seguridad_archivo(archivo_datos, "archivo_con_problemas"), silent = TRUE)
    candidatos <- c(
      if (file.exists(paste0(archivo_datos, ".bak"))) paste0(archivo_datos, ".bak"),
      list.files(directorio_respaldos, pattern = "\\.rds$", full.names = TRUE)
    )
    candidatos <- unique(candidatos[file.exists(candidatos)])
    if (length(candidatos)) {
      fechas <- file.info(candidatos)$mtime
      candidatos <- candidatos[order(fechas, decreasing = TRUE, na.last = TRUE)]
    }
    recuperado <- NULL
    for (ruta in candidatos) {
      prueba <- tryCatch(leer_y_normalizar(ruta), error = function(e) NULL)
      if (!is.null(prueba)) {
        recuperado <- prueba
        break
      }
    }
    if (is.null(recuperado)) {
      stop(paste0(
        "NEXA no pudo leer el archivo de datos y no encontró un respaldo compatible. ",
        "Por seguridad, no creó una base vacía ni reemplazó el archivo existente. ",
        "Conserva la carpeta datos y solicita revisar el RDS antes de continuar. Detalle: ",
        conditionMessage(estado)
      ))
    }
    estado <- recuperado
    guardar_estado_atomico(estado, crear_respaldo = FALSE)
  }
  
  estado <- sincronizar_cuentas_estado(estado, inicial)
  limpiar_respaldos_antiguos(30L)
  estado
}

estado_inicial <- cargar_estado_sql(con_nexa36)

# Datos compartidos por todas las sesiones conectadas a ESTA instancia de Shiny.
# Así, los cambios de un docente se reflejan en Dirección y en el portal del alumno.
# SQL Server es el almacenamiento persistente de NEXA 3.6.
usuarios <- reactiveVal(estado_inicial$usuarios)
docentes <- reactiveVal(estado_inicial$docentes)
estudiantes <- reactiveVal(estado_inicial$estudiantes)
cursos <- reactiveVal(estado_inicial$cursos)
planificacion <- reactiveVal(estado_inicial$planificacion)
calificaciones <- reactiveVal(estado_inicial$calificaciones)
cierres <- reactiveVal(estado_inicial$cierres)
historial <- reactiveVal(estado_inicial$historial)
observaciones <- reactiveVal(estado_inicial$observaciones)

asignar_estado_compartido <- function(x) {
  usuarios(x$usuarios)
  docentes(x$docentes)
  estudiantes(x$estudiantes)
  cursos(x$cursos)
  planificacion(x$planificacion)
  calificaciones(x$calificaciones)
  cierres(x$cierres)
  historial(x$historial)
  observaciones(x$observaciones)
  invisible(TRUE)
}

# 4. FUNCIONES GENERALES --------------------------------------
formatear_fecha <- function() format(Sys.time(), "%d/%m/%Y %H:%M")

id_calificacion <- function(competencia, estudiante) {
  limpio <- iconv(competencia, from = "", to = "ASCII//TRANSLIT")
  limpio <- gsub("[^A-Za-z0-9]+", "_", limpio)
  paste0("nota_", tolower(limpio), "_", estudiante)
}

id_observacion <- function(estudiante) {
  paste0("observacion_", gsub("[^A-Za-z0-9_]+", "_", as.character(estudiante)))
}

crear_reporte_estudiante <- function(usuario_estudiante, cursos, docentes, calificaciones,
                                     filtro_curso = "", filtro_bimestre = "", filtro_unidad = "",
                                     observaciones = NULL) {
  base <- calificaciones[calificaciones$estudiante_usuario == usuario_estudiante, , drop = FALSE]
  if (nzchar(filtro_curso)) base <- base[base$curso == filtro_curso, , drop = FALSE]
  if (nzchar(filtro_bimestre)) {
    unidades <- unidades_academicas$unidad[unidades_academicas$bimestre == filtro_bimestre]
    base <- base[base$unidad %in% unidades, , drop = FALSE]
  }
  # Boleta individual: aplicar también la unidad específica solicitada.
  # El parámetro es opcional para conservar las consultas y reportes existentes.
  if (nzchar(filtro_unidad)) {
    base <- base[base$unidad == filtro_unidad, , drop = FALSE]
  }
  if (nrow(base) == 0) {
    return(data.frame(Mensaje = "Todavía no hay calificaciones registradas para esta selección."))
  }
  base$Bimestre <- unidades_academicas$bimestre[match(base$unidad, unidades_academicas$unidad)]
  base$Estudiante <- usuario_estudiante
  base$Docente <- docentes$nombre[match(base$docente_usuario, docentes$usuario)]
  base <- base[order(match(base$curso, areas_curriculares), base$unidad,
                     match(base$competencia, competencias_catalogo$competencia)), , drop = FALSE]
  resultado <- data.frame(
    Área = base$curso,
    Competencia = base$competencia,
    Bimestre = base$Bimestre,
    Unidad = base$unidad,
    Calificación = base$calificacion,
    Docente = base$Docente,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  if (!is.null(observaciones) && is.data.frame(observaciones) &&
      nrow(observaciones) > 0 && nzchar(filtro_unidad)) {
    obs <- observaciones[
      observaciones$estudiante_usuario == usuario_estudiante &
        observaciones$unidad == filtro_unidad, , drop = FALSE
    ]
    texto_obs <- obs$observacion[match(base$curso, obs$curso)]
    texto_obs[is.na(texto_obs)] <- ""
    primera_area <- !duplicated(base$curso)
    texto_obs[!primera_area] <- ""
    resultado$`Observación del docente` <- texto_obs
  }
  rownames(resultado) <- NULL
  resultado
}

crear_html_reporte <- function(datos, titulo, subtitulo = "") {
  th <- paste0("<th>", htmltools::htmlEscape(names(datos)), "</th>", collapse = "")
  filas <- if (nrow(datos) == 0) "" else paste(vapply(seq_len(nrow(datos)), function(i) {
    celdas <- paste0("<td>", vapply(datos[i, , drop = FALSE], function(z) htmltools::htmlEscape(as.character(z)), character(1)), "</td>", collapse = "")
    paste0("<tr>", celdas, "</tr>")
  }, character(1)), collapse = "")
  paste0(
    "<!doctype html><html lang='es'><head><meta charset='UTF-8'><title>", htmltools::htmlEscape(titulo),
    "</title><style>body{font-family:Arial,sans-serif;margin:28px;color:#292929}h1{color:#292929;border-bottom:4px solid #E8C914;padding-bottom:10px}p{color:#77746d}table{border-collapse:collapse;width:100%;font-size:12px;margin-top:20px}th{background:#292929;color:#fff;border-bottom:3px solid #E8C914}th,td{border:1px solid #e7e4d9;padding:8px;text-align:left}tr:nth-child(even){background:#faf9f4}@media print{body{margin:10mm}}</style></head><body><h1>",
    htmltools::htmlEscape(titulo), "</h1><p>", htmltools::htmlEscape(subtitulo), "</p><p>Emitido: ",
    Sys.Date(), "</p><table><thead><tr>", th, "</tr></thead><tbody>", filas,
    "</tbody></table><p>I.E. Gabino Chacaltana Hernández · Pueblo Nuevo, Ica | NEXA 3.6 Institutional Edition · Gestión académica</p></body></html>"
  )
}


crear_pdf_reporte <- function(datos, titulo, subtitulo = "", archivo) {
  datos <- as.data.frame(datos, stringsAsFactors = FALSE, check.names = FALSE)
  
  if (ncol(datos) == 0) {
    datos <- data.frame(Mensaje = "No hay información para mostrar.", check.names = FALSE)
  }
  if (nrow(datos) == 0) {
    datos <- data.frame(Mensaje = "No hay registros para esta selección.", check.names = FALSE)
  }
  
  datos[] <- lapply(datos, function(z) {
    z <- as.character(z)
    z[is.na(z)] <- ""
    z
  })
  
  if (isTRUE(capabilities("cairo"))) {
    grDevices::cairo_pdf(archivo, width = 11.7, height = 8.3, onefile = TRUE)
  } else {
    grDevices::pdf(archivo, width = 11.7, height = 8.3,
                   onefile = TRUE, useDingbats = FALSE)
  }
  on.exit(grDevices::dev.off(), add = TRUE)
  
  envolver <- function(valor, ancho) {
    valor <- as.character(valor)
    if (is.na(valor) || !nzchar(trimws(valor))) return("")
    paste(strwrap(valor, width = max(8L, as.integer(ancho))), collapse = "
")
  }
  
  filas_por_pagina <- 10L
  indices <- split(seq_len(nrow(datos)),
                   ceiling(seq_len(nrow(datos)) / filas_por_pagina))
  total_paginas <- length(indices)
  columna_nivel <- which(tolower(names(datos)) %in%
                           c("calificación", "calificacion", "nivel de logro"))
  
  # El escudo se incorpora si el paquete png está disponible.
  # Si no está instalado, el reporte conserva un identificador institucional.
  logo <- NULL
  ruta_logo <- file.path("www", "escudo_gabino.png")
  if (file.exists(ruta_logo) && requireNamespace("png", quietly = TRUE)) {
    logo <- tryCatch(png::readPNG(ruta_logo), error = function(e) NULL)
  }
  
  for (pagina in seq_along(indices)) {
    idx <- indices[[pagina]]
    
    max_caracteres <- vapply(seq_len(ncol(datos)), function(j) {
      max(nchar(c(names(datos)[j], datos[[j]][idx]), type = "width"), na.rm = TRUE)
    }, numeric(1))
    
    pesos <- pmax(10, pmin(max_caracteres, 48))
    anchos <- (pesos / sum(pesos)) * 0.92
    textos <- lapply(seq_along(idx), function(k) {
      lapply(seq_len(ncol(datos)), function(j) {
        envolver(datos[[j]][idx[k]], floor(anchos[j] * 108))
      })
    })
    
    lineas_fila <- vapply(textos, function(fila) {
      max(vapply(fila, function(z) {
        if (!nzchar(z)) 1L else length(strsplit(z, "
", fixed = TRUE)[[1]])
      }, integer(1)))
    }, integer(1))
    
    alto_tabla <- 0.62
    unidad_alto <- alto_tabla / (1.5 + sum(lineas_fila))
    alto_cabecera <- 1.5 * unidad_alto
    
    grid::grid.newpage()
    
    # Banda institucional superior.
    grid::grid.rect(
      x = grid::unit(0.5, "npc"), y = grid::unit(0.94, "npc"),
      width = grid::unit(0.92, "npc"), height = grid::unit(0.105, "npc"),
      gp = grid::gpar(fill = "#242629", col = NA)
    )
    grid::grid.rect(
      x = grid::unit(0.044, "npc"), y = grid::unit(0.94, "npc"),
      width = grid::unit(0.008, "npc"), height = grid::unit(0.105, "npc"),
      gp = grid::gpar(fill = "#E7C629", col = NA)
    )
    
    if (!is.null(logo)) {
      grid::grid.raster(
        logo, x = grid::unit(0.085, "npc"), y = grid::unit(0.94, "npc"),
        width = grid::unit(0.055, "npc"), height = grid::unit(0.085, "npc"),
        interpolate = TRUE
      )
    } else {
      grid::grid.circle(
        x = grid::unit(0.085, "npc"), y = grid::unit(0.94, "npc"),
        r = grid::unit(0.026, "npc"),
        gp = grid::gpar(fill = "#E7C629", col = NA)
      )
      grid::grid.text(
        "G", x = grid::unit(0.085, "npc"), y = grid::unit(0.94, "npc"),
        gp = grid::gpar(col = "#242629", fontsize = 15, fontface = "bold")
      )
    }
    
    grid::grid.text(
      "I.E. GABINO CHACALTANA HERNÁNDEZ",
      x = grid::unit(0.13, "npc"), y = grid::unit(0.958, "npc"),
      just = c("left", "center"),
      gp = grid::gpar(col = "#FFFFFF", fontsize = 10.5, fontface = "bold")
    )
    grid::grid.text(
      "PUEBLO NUEVO · ICA  |  SISTEMA DE GESTIÓN ACADÉMICA",
      x = grid::unit(0.13, "npc"), y = grid::unit(0.925, "npc"),
      just = c("left", "center"),
      gp = grid::gpar(col = "#D8DDE2", fontsize = 7.2)
    )
    grid::grid.text(
      "NEXA 3.6",
      x = grid::unit(0.955, "npc"), y = grid::unit(0.94, "npc"),
      just = c("right", "center"),
      gp = grid::gpar(col = "#E7C629", fontsize = 9, fontface = "bold")
    )
    
    grid::grid.text(
      titulo,
      x = grid::unit(0.045, "npc"), y = grid::unit(0.855, "npc"),
      just = c("left", "center"),
      gp = grid::gpar(col = "#242629", fontsize = 15, fontface = "bold")
    )
    if (nzchar(subtitulo)) {
      grid::grid.text(
        envolver(subtitulo, 130),
        x = grid::unit(0.045, "npc"), y = grid::unit(0.812, "npc"),
        just = c("left", "center"),
        gp = grid::gpar(col = "#65717D", fontsize = 8.2)
      )
    }
    grid::grid.text(
      paste("EMITIDO", format(Sys.Date(), "%d/%m/%Y")),
      x = grid::unit(0.955, "npc"), y = grid::unit(0.855, "npc"),
      just = c("right", "center"),
      gp = grid::gpar(col = "#8A929A", fontsize = 7.5, fontface = "bold")
    )
    
    x_inicio <- 0.04
    y_superior <- 0.765
    x <- x_inicio
    
    # Encabezados de tabla.
    for (j in seq_len(ncol(datos))) {
      w <- anchos[j]
      grid::grid.rect(
        x = grid::unit(x + w / 2, "npc"),
        y = grid::unit(y_superior - alto_cabecera / 2, "npc"),
        width = grid::unit(w, "npc"),
        height = grid::unit(alto_cabecera, "npc"),
        gp = grid::gpar(fill = "#303438", col = "#E7C629", lwd = 1)
      )
      grid::grid.text(
        envolver(names(datos)[j], floor(w * 108)),
        x = grid::unit(x + 0.006, "npc"),
        y = grid::unit(y_superior - alto_cabecera / 2, "npc"),
        just = c("left", "center"),
        gp = grid::gpar(col = "#FFFFFF", fontsize = 7, fontface = "bold", lineheight = 0.9)
      )
      x <- x + w
    }
    
    y <- y_superior - alto_cabecera
    
    # Filas con sombreado alterno y distintivo cualitativo AD/A/B/C.
    for (k in seq_along(idx)) {
      alto_fila <- unidad_alto * lineas_fila[k]
      centro_y <- y - alto_fila / 2
      x <- x_inicio
      
      for (j in seq_len(ncol(datos))) {
        w <- anchos[j]
        es_nivel <- length(columna_nivel) > 0 && j == columna_nivel[1]
        nivel <- if (es_nivel) datos[[j]][idx[k]] else ""
        
        grid::grid.rect(
          x = grid::unit(x + w / 2, "npc"),
          y = grid::unit(centro_y, "npc"),
          width = grid::unit(w, "npc"),
          height = grid::unit(alto_fila, "npc"),
          gp = grid::gpar(
            fill = if (k %% 2 == 0) "#F6F7F8" else "#FFFFFF",
            col = "#E7EAED", lwd = 0.45
          )
        )
        
        if (es_nivel && nivel %in% c("AD", "A", "B", "C")) {
          estilo_nivel <- switch(
            nivel,
            AD = list(fondo = "#E3F2E9", texto = "#216342"),
            A  = list(fondo = "#FFF5D3", texto = "#765D08"),
            B  = list(fondo = "#FCEBDD", texto = "#96531E"),
            C  = list(fondo = "#FBE6E7", texto = "#A32E37")
          )
          grid::grid.roundrect(
            x = grid::unit(x + w / 2, "npc"),
            y = grid::unit(centro_y, "npc"),
            width = grid::unit(min(w * 0.48, 0.075), "npc"),
            height = grid::unit(min(alto_fila * 0.72, 0.045), "npc"),
            r = grid::unit(0.008, "npc"),
            gp = grid::gpar(fill = estilo_nivel$fondo, col = NA)
          )
          grid::grid.text(
            nivel,
            x = grid::unit(x + w / 2, "npc"),
            y = grid::unit(centro_y, "npc"),
            just = "center",
            gp = grid::gpar(col = estilo_nivel$texto, fontsize = 7, fontface = "bold")
          )
        } else {
          grid::grid.text(
            textos[[k]][[j]],
            x = grid::unit(x + 0.006, "npc"),
            y = grid::unit(centro_y, "npc"),
            just = c("left", "center"),
            gp = grid::gpar(col = "#303942", fontsize = 6.4, lineheight = 0.9)
          )
        }
        x <- x + w
      }
      y <- y - alto_fila
    }
    
    # Pie institucional y numeración.
    grid::grid.rect(
      x = grid::unit(0.5, "npc"), y = grid::unit(0.068, "npc"),
      width = grid::unit(0.92, "npc"), height = grid::unit(0.0015, "npc"),
      gp = grid::gpar(fill = "#E1E5E9", col = NA)
    )
    grid::grid.rect(
      x = grid::unit(0.08, "npc"), y = grid::unit(0.068, "npc"),
      width = grid::unit(0.08, "npc"), height = grid::unit(0.003, "npc"),
      gp = grid::gpar(fill = "#E7C629", col = NA)
    )
    grid::grid.text(
      "Documento generado por NEXA · I.E. Gabino Chacaltana Hernández",
      x = grid::unit(0.045, "npc"), y = grid::unit(0.04, "npc"),
      just = c("left", "center"),
      gp = grid::gpar(col = "#7C8791", fontsize = 7)
    )
    grid::grid.text(
      paste("Página", pagina, "de", total_paginas),
      x = grid::unit(0.955, "npc"), y = grid::unit(0.04, "npc"),
      just = c("right", "center"),
      gp = grid::gpar(col = "#7C8791", fontsize = 7, fontface = "bold")
    )
  }
  
  invisible(archivo)
}

# 5. INTERFAZ VISUAL ------------------------------------------
ui <- fluidPage(
  theme = bs_theme(version = 5, bootswatch = "flatly", primary = "#E7C629",
                   secondary = "#C94048", bg = "#F3F5F8", fg = "#273444"),
  
  tags$head(
    tags$link(rel = "preconnect", href = "https://fonts.googleapis.com"),
    tags$link(rel = "preconnect", href = "https://fonts.gstatic.com", crossorigin = "anonymous"),
    tags$link(rel = "stylesheet", href = "https://fonts.googleapis.com/css2?family=Inter:wght@400;500;600;700;800&family=Poppins:wght@400;500;600;700;800&display=swap"),
    tags$style(HTML("
      :root{
        --nexa-ink:#18232E;
        --nexa-ink-soft:#253443;
        --nexa-gold:#E7C629;
        --nexa-gold-dark:#B99A12;
        --nexa-red:#C94048;
        --nexa-paper:#F3F5F8;
        --nexa-border:#E4E9EF;
        --nexa-text:#273444;
        --nexa-muted:#7C8795;
        --nexa-pale-gold:#FFF8DD;
        --nexa-pale-red:#FFF0F1;
        --nexa-shadow:0 12px 32px rgba(24,35,46,.065);
      }

      *,*::before,*::after{box-sizing:border-box}
      html{scroll-behavior:smooth}
      body{
        background:radial-gradient(circle at 8% 0%,#fff 0,#F3F5F8 42%,#EEF1F5 100%);
        font-family:'Inter','Segoe UI',Arial,sans-serif;
        color:var(--nexa-text);
        font-size:14px;
        -webkit-font-smoothing:antialiased;
        text-rendering:optimizeLegibility;
      }
      h1,h2,h3,h4,h5,h6,.nexa-brand-name,.nexa-metric-value,.nexa-card-title{
        font-family:'Poppins','Inter','Segoe UI',sans-serif;
      }

      /* ACCESO INSTITUCIONAL */
      .nexa-login-wrap{
        min-height:calc(100vh - 18px);
        display:flex;
        align-items:center;
        justify-content:center;
        padding:30px 18px;
        background:radial-gradient(circle at 12% 10%,#fff 0,#F3F5F8 52%,#E9EDF2 100%);
      }
      .nexa-login-card{
        display:grid;
        grid-template-columns:minmax(0,1.05fr) minmax(390px,.95fr);
        width:100%;
        max-width:1160px;
        min-height:630px;
        background:#fff;
        border:1px solid rgba(220,227,235,.9);
        border-radius:26px;
        overflow:hidden;
        box-shadow:0 26px 75px rgba(24,35,46,.14);
      }
      .nexa-login-brand-panel{
        position:relative;
        display:flex;
        flex-direction:column;
        align-items:flex-start;
        justify-content:center;
        padding:54px;
        background:linear-gradient(135deg,rgba(18,28,38,.94),rgba(28,42,55,.76)),url('fachada_gabino.jpg') center/cover no-repeat;
        color:#fff;
        border-right:5px solid var(--nexa-gold);
        isolation:isolate;
      }
      .nexa-login-brand-panel:after{
        content:'';
        position:absolute;
        width:340px;
        height:340px;
        right:-145px;
        bottom:-175px;
        border:1px solid rgba(231,198,41,.26);
        border-radius:50%;
        box-shadow:0 0 0 32px rgba(231,198,41,.045),0 0 0 68px rgba(231,198,41,.025);
        z-index:-1;
      }
      .nexa-login-crest{
        width:112px;
        height:132px;
        object-fit:contain;
        background:#fff;
        border-radius:18px;
        padding:9px;
        margin-bottom:29px;
        box-shadow:0 15px 32px rgba(0,0,0,.24);
      }
      .nexa-login-school-kicker{
        font-size:10px;
        letter-spacing:2.2px;
        font-weight:800;
        color:var(--nexa-gold);
        text-transform:uppercase;
        margin-bottom:12px;
      }
      .nexa-login-school-title{
        font-family:'Poppins','Inter',sans-serif;
        font-size:31px;
        line-height:1.2;
        font-weight:800;
        letter-spacing:-.7px;
        color:#fff;
        margin:0 0 11px;
        max-width:490px;
      }
      .nexa-login-school-location{font-size:14px;color:#E5EAF0;font-weight:500;margin:0}
      .nexa-login-brand-line{width:58px;height:4px;background:var(--nexa-gold);border-radius:8px;margin:25px 0 16px}
      .nexa-login-brand-caption{font-size:13px;line-height:1.75;color:#E5EAF0;max-width:430px;margin:0}
      .nexa-login-form-panel{display:flex;flex-direction:column;justify-content:center;padding:54px 52px;background:linear-gradient(180deg,#fff 0%,#FCFDFE 100%)}
      .nexa-login-kicker{font-size:10px;font-weight:800;letter-spacing:1.9px;color:var(--nexa-red);text-transform:uppercase;margin-bottom:9px}
      .nexa-login-title{text-align:left;color:var(--nexa-ink);font-size:39px;font-weight:800;letter-spacing:-1.4px;margin:0}
      .nexa-login-subtitle{text-align:left;color:#9A8110;font-size:10px;letter-spacing:2.3px;font-weight:800;margin:7px 0 29px}
      .nexa-login-lead{text-align:left;color:var(--nexa-ink);font-size:17px;font-weight:700;margin:0 0 7px}
      .nexa-login-caption{text-align:left;color:var(--nexa-muted);font-size:12px;line-height:1.65;margin:0 0 27px}
      /* Mensajes de acceso: desaparecen suavemente tras 1 segundo.
         Los avisos de bloqueo permanecen visibles por seguridad. */
      .nexa-login-alert{
        overflow:hidden;
        animation:nexaLoginAlertDismiss 1s ease forwards;
        transform-origin:top;
      }
      .nexa-login-alert-persistent{
        animation:none!important;
        opacity:1!important;
        max-height:none!important;
      }
      @keyframes nexaLoginAlertDismiss{
        0%,80%{
          opacity:1;
          max-height:140px;
          margin-top:0;
          margin-bottom:16px;
          padding-top:12px;
          padding-bottom:12px;
        }
        100%{
          opacity:0;
          max-height:0;
          margin-top:0;
          margin-bottom:0;
          padding-top:0;
          padding-bottom:0;
          border-width:0;
        }
      }
      .nexa-login-form{max-width:100%;width:100%;margin:0}
      .nexa-login-form .shiny-input-container{width:100%!important;margin-bottom:17px}
      .nexa-login-form label{font-size:12px;color:#344252;font-weight:700;margin-bottom:8px}
      .nexa-login-form .form-control{width:100%!important;height:50px;border:1px solid #DCE3EA;border-radius:12px;background:#F9FAFC;font-size:14px;box-shadow:none;padding:10px 14px}
      .nexa-login-form .form-control:focus{border-color:var(--nexa-gold-dark);background:#fff;box-shadow:0 0 0 4px rgba(231,198,41,.16)}
      .btn-nexa-login{
        display:flex!important;
        align-items:center;
        justify-content:center;
        gap:11px;
        width:100%!important;
        height:53px;
        margin:9px 0 0;
        border:1px solid var(--nexa-gold-dark)!important;
        border-radius:12px!important;
        background:linear-gradient(135deg,#F0D64E,#E3BF18)!important;
        color:#202A33!important;
        font-size:14px!important;
        font-weight:800!important;
        box-shadow:0 8px 18px rgba(185,154,18,.19)!important;
        transition:transform .18s ease,box-shadow .18s ease,filter .18s ease;
      }
      .btn-nexa-login:hover{filter:brightness(1.025);transform:translateY(-2px);box-shadow:0 12px 23px rgba(185,154,18,.25)!important}
      .nexa-login-security{margin:20px 0 0;padding:12px 14px;background:#F6F8FA;border:1px solid #E8EDF2;border-radius:12px;color:#6F7C89;font-size:10.5px;line-height:1.65}
      .nexa-login-security .fa{color:#9A8110;margin-right:6px}
      .nexa-login-footer{text-align:left;color:#98A2AD;font-size:10px;margin-top:24px}

      /* ESTRUCTURA PRINCIPAL */
      .nexa-shell{
        display:flex;
        max-width:1720px;
        min-height:calc(100vh - 28px);
        margin:14px auto;
        background:var(--nexa-paper);
        border:1px solid rgba(222,229,237,.9);
        border-radius:23px;
        overflow:hidden;
        box-shadow:0 18px 55px rgba(24,35,46,.085);
      }
      .nexa-sidebar{
        position:relative;
        isolation:isolate;
        width:278px;
        flex:0 0 278px;
        background:linear-gradient(180deg,#1D2A36 0%,#17212B 58%,#141D26 100%);
        color:#fff;
        padding:24px 15px 18px;
        display:flex;
        flex-direction:column;
        min-height:calc(100vh - 28px);
        border-top:0;
      }
      .nexa-sidebar:before{
        content:'';
        position:absolute;
        z-index:-1;
        top:0;
        left:0;
        width:4px;
        height:100%;
        background:linear-gradient(180deg,var(--nexa-gold),rgba(231,198,41,.05) 78%);
      }
      .nexa-sidebar-brand{display:flex;align-items:center;gap:12px;padding:4px 9px 22px;border-bottom:1px solid rgba(255,255,255,.11);margin-bottom:17px}
      .nexa-sidebar-crest{width:49px;height:55px;object-fit:contain;background:#fff;border-radius:12px;padding:4px;flex:0 0 49px;box-shadow:0 5px 14px rgba(0,0,0,.16)}
      .nexa-brand-name{font-size:23px;font-weight:800;letter-spacing:2.4px;line-height:1.05;color:#fff}
      .nexa-brand-caption{font-size:9px;letter-spacing:.9px;color:#DCCB78;text-transform:uppercase;margin-top:6px;line-height:1.5}
      .nexa-menu-label{font-size:9px;font-weight:800;letter-spacing:1.6px;color:#DCCB78;text-transform:uppercase;padding:11px 12px 8px}
      .nexa-nav-btn{
        display:flex!important;
        align-items:center!important;
        gap:11px!important;
        width:100%;
        text-align:left!important;
        border:1px solid transparent!important;
        border-left:3px solid transparent!important;
        background:transparent!important;
        color:#C9D2DB!important;
        padding:10px 12px!important;
        border-radius:10px!important;
        margin:3px 0!important;
        font-size:12px!important;
        font-weight:600!important;
        box-shadow:none!important;
        white-space:normal!important;
        transition:background .18s ease,color .18s ease,transform .18s ease,border-color .18s ease;
      }
      .nexa-nav-btn .fa{width:18px;text-align:center;font-size:14px;color:#9EACB9;transition:color .18s ease}
      .nexa-nav-btn:hover{background:rgba(255,255,255,.075)!important;color:#fff!important;transform:translateX(2px)}
      .nexa-nav-btn:hover .fa{color:var(--nexa-gold)}
      .nexa-nav-btn.active{
        background:linear-gradient(90deg,rgba(231,198,41,.17),rgba(231,198,41,.055))!important;
        border-color:rgba(231,198,41,.12)!important;
        border-left-color:var(--nexa-gold)!important;
        color:#FFF4B5!important;
        box-shadow:0 5px 15px rgba(0,0,0,.12)!important;
      }
      .nexa-nav-btn.active .fa{color:var(--nexa-gold)}
      .nexa-sidebar-footer{margin-top:auto;padding:17px 10px 2px;border-top:1px solid rgba(255,255,255,.11);color:#AEB9C3;font-size:10px;line-height:1.8}
      .nexa-sidebar-footer strong{color:var(--nexa-gold);font-size:9px;letter-spacing:1px}
      .nexa-main{flex:1;min-width:0;display:flex;flex-direction:column;background:var(--nexa-paper)}

      /* BARRA SUPERIOR Y USUARIO */
      .nexa-topbar{
        position:sticky;
        top:0;
        z-index:20;
        background:rgba(255,255,255,.94);
        min-height:82px;
        padding:13px 27px;
        display:flex;
        align-items:center;
        justify-content:space-between;
        gap:16px;
        border-bottom:1px solid var(--nexa-border);
        box-shadow:0 4px 16px rgba(24,35,46,.025);
        backdrop-filter:blur(12px);
      }
      .nexa-topbar-brand{display:flex;align-items:center;gap:13px;min-width:0}
      .nexa-topbar-crest{width:44px;height:50px;object-fit:contain;flex:0 0 44px}
      .nexa-topbar-institution{font-family:'Poppins','Inter',sans-serif;font-size:13px;font-weight:800;color:var(--nexa-ink);line-height:1.35}
      .nexa-topbar-subtitle{font-size:10px;color:var(--nexa-muted);margin-top:4px;letter-spacing:.1px}
      .nexa-user-area{display:flex;align-items:center;gap:11px}
      .nexa-user-chip{display:flex;align-items:center;gap:9px;background:#F7F9FB;padding:7px 12px;border-radius:13px;border:1px solid #E8EDF2}
      .nexa-user-avatar{width:36px;height:36px;border-radius:11px;background:#FFF4C4;color:#8A7410;display:flex;align-items:center;justify-content:center}
      .nexa-user-label{display:block;font-size:11px;font-weight:800;color:var(--nexa-ink)}
      .nexa-session-label{display:block;font-size:10px;color:var(--nexa-muted);margin-top:2px}

      /* CONTENIDO, ENCABEZADOS Y TARJETAS */
      .nexa-content{padding:27px 29px 30px;flex:1;min-width:0}
      .nexa-hero{
        position:relative;
        isolation:isolate;
        overflow:hidden;
        background:linear-gradient(108deg,rgba(22,33,44,.96) 0%,rgba(28,42,55,.84) 68%,rgba(28,42,55,.70) 100%),url('fachada_gabino.jpg') center 42%/cover no-repeat;
        color:#fff;
        padding:29px 31px;
        border-radius:19px;
        margin-bottom:22px;
        border:1px solid rgba(255,255,255,.08);
        border-bottom:3px solid var(--nexa-gold);
        box-shadow:0 12px 28px rgba(24,35,46,.14);
      }
      .nexa-hero:after{
        content:'';
        position:absolute;
        z-index:-1;
        width:260px;
        height:260px;
        right:-80px;
        top:-145px;
        border:1px solid rgba(231,198,41,.24);
        border-radius:50%;
        box-shadow:0 0 0 28px rgba(231,198,41,.045),0 0 0 58px rgba(231,198,41,.025);
      }
      .nexa-hero-eyebrow{font-size:9px;letter-spacing:1.8px;font-weight:800;color:var(--nexa-gold);margin-bottom:9px}
      .nexa-hero h2{font-family:'Poppins','Inter',sans-serif;font-size:24px;font-weight:800;letter-spacing:-.55px;margin:0 0 8px;color:#fff}
      .nexa-hero p{font-size:12px;line-height:1.65;color:#E3E9EF;margin:0;max-width:760px}
      .nexa-page-heading{font-family:'Poppins','Inter',sans-serif;font-size:24px;font-weight:800;letter-spacing:-.6px;color:var(--nexa-ink);margin:3px 0 6px}
      .nexa-page-subtitle{font-size:11px;line-height:1.65;color:var(--nexa-muted);margin-bottom:20px;max-width:900px}
      .nexa-metric{
        position:relative;
        overflow:hidden;
        height:100%;
        min-height:105px;
        background:linear-gradient(145deg,#fff 0%,#FCFDFE 100%);
        border:1px solid var(--nexa-border);
        border-radius:16px;
        padding:17px 16px;
        display:flex;
        align-items:center;
        gap:13px;
        margin-bottom:15px;
        box-shadow:0 5px 17px rgba(24,35,46,.035);
        transition:transform .18s ease,box-shadow .18s ease,border-color .18s ease;
      }
      .nexa-metric:hover{transform:translateY(-3px);border-color:#D9D2A6;box-shadow:0 12px 25px rgba(24,35,46,.075)}
      .nexa-metric:after{content:'';position:absolute;right:0;bottom:0;width:55px;height:3px;background:var(--nexa-gold);border-radius:4px 0 0 0}
      .nexa-metric-icon{width:45px;height:45px;flex:0 0 45px;border-radius:13px;background:linear-gradient(145deg,#FFF7D1,#F9EDAE);color:#77620A;display:flex;align-items:center;justify-content:center;font-size:17px}
      .nexa-metric-label{font-size:10px;color:#758190;font-weight:700;letter-spacing:.2px;margin-bottom:3px}
      .nexa-metric-value{font-size:25px;line-height:1.2;font-weight:800;color:var(--nexa-ink);letter-spacing:-.7px}
      .nexa-metric-foot{font-size:9px;color:#98A2AD;margin-top:3px}
      .nexa-card{
        background:#fff;
        border:1px solid var(--nexa-border);
        border-radius:16px;
        padding:20px 21px;
        margin-bottom:17px;
        box-shadow:0 5px 18px rgba(24,35,46,.035);
        min-width:0;
      }
      .nexa-card-title{font-size:14px;font-weight:800;letter-spacing:-.15px;color:var(--nexa-ink);margin-bottom:5px}
      .nexa-card-subtitle{font-size:10px;line-height:1.55;color:#8994A0;margin-bottom:14px}
      .nexa-note{background:var(--nexa-pale-gold);border:1px solid #F1E6B6;border-left:4px solid var(--nexa-gold-dark);border-radius:10px;padding:12px 14px;color:#66571B;font-size:11px;line-height:1.6;margin:12px 0}
      .nexa-warning{background:#FFF7E9;border:1px solid #F3E4C7;border-left:4px solid #D49A36;border-radius:10px;padding:12px 14px;color:#795B25;font-size:11px;line-height:1.6;margin:12px 0}
      .nexa-danger{background:var(--nexa-pale-red);border:1px solid #F3DADB;border-left:4px solid var(--nexa-red);border-radius:10px;padding:12px 14px;color:#873B42;font-size:11px;line-height:1.6;margin:12px 0}
      .form-panel{background:#F8FAFC;border:1px solid #E8EDF2;border-radius:13px;padding:16px;margin:11px 0}
      .competency-panel{background:#fff;border:1px solid #E5EAF0;border-radius:14px;padding:17px;margin:13px 0;box-shadow:0 3px 12px rgba(24,35,46,.025)}
      .competency-title{color:var(--nexa-ink);font-size:13px;font-weight:800;margin-bottom:5px}
      .competency-description{font-size:10.5px;line-height:1.6;color:#7D8996;margin-bottom:13px}

      /* TABLAS */
      .nexa-card .table-wrap{width:100%;max-width:100%;overflow-x:auto;overflow-y:hidden;margin:13px 0 4px;border:1px solid #E6EBF0;border-radius:13px;background:#fff;box-shadow:0 3px 12px rgba(24,35,46,.025);scrollbar-width:thin;scrollbar-color:#D8C76B transparent}
      .nexa-card .table-wrap .shiny-html-output{display:block;width:100%;min-width:0}
      .nexa-card .table-wrap table,.nexa-card .table-wrap table.table,.nexa-card .table-wrap .table{width:100%!important;max-width:none!important;min-width:630px;margin:0!important;border:0!important;border-collapse:separate!important;border-spacing:0!important;background:transparent!important;font-size:11.5px;line-height:1.55;color:#3C4855;box-shadow:none!important}
      .nexa-card .table-wrap table thead th,.nexa-card .table-wrap .table thead th{background:#263543!important;color:#F8FAFC!important;font-size:10px;font-weight:700!important;letter-spacing:.35px;padding:14px 15px!important;vertical-align:middle;border:0!important;border-bottom:3px solid var(--nexa-gold)!important;white-space:nowrap;text-align:left}
      .nexa-card .table-wrap table tbody td,.nexa-card .table-wrap .table tbody td{background:#fff!important;padding:12px 15px!important;border:0!important;border-bottom:1px solid #EDF0F3!important;vertical-align:middle!important;white-space:normal;overflow-wrap:anywhere;transition:background-color .16s ease}
      .nexa-card .table-wrap table tbody tr:nth-child(even) td,.nexa-card .table-wrap .table tbody tr:nth-child(even) td{background:#F8FAFC!important}
      .nexa-card .table-wrap table tbody tr:hover td,.nexa-card .table-wrap .table tbody tr:hover td{background:#FFF9E2!important}
      .nexa-card .table-wrap table tbody tr:last-child td,.nexa-card .table-wrap .table tbody tr:last-child td{border-bottom:0!important}
      .nexa-card .table-wrap table tbody td:first-child{color:#263543;font-weight:700}
      .nexa-card .table-wrap table tbody td:only-child{color:#718090;font-weight:500;padding:18px 15px!important}
      .nexa-card .table-wrap table th:first-child{border-top-left-radius:11px}
      .nexa-card .table-wrap table th:last-child{border-top-right-radius:11px}
      .nexa-card .table-wrap table tbody tr:last-child td:first-child{border-bottom-left-radius:11px}
      .nexa-card .table-wrap table tbody tr:last-child td:last-child{border-bottom-right-radius:11px}
      .nexa-card .table-wrap table caption{caption-side:top;padding:12px 15px;color:#7C8795}

      /* CAMPOS Y BOTONES */
      label,.form-label{font-size:11px;font-weight:700;color:#435161;margin-bottom:7px}
      .form-control,.form-select{min-height:41px;border:1px solid #DCE3EA;border-radius:10px;background-color:#FBFCFD;color:#273444;font-size:12px;box-shadow:none;transition:border-color .18s ease,box-shadow .18s ease,background .18s ease}
      .form-control:focus,.form-select:focus{border-color:var(--nexa-gold-dark);background:#fff;box-shadow:0 0 0 .22rem rgba(231,198,41,.16)}
      textarea.form-control{min-height:90px}
      .shiny-input-container{margin-bottom:12px}
      .btn{border-radius:10px;font-size:11px;font-weight:700;padding:9px 14px;transition:transform .16s ease,box-shadow .16s ease,background .16s ease}
      .btn:hover{transform:translateY(-1px)}
      .btn-primary{background:linear-gradient(135deg,#EED34C,#E3C01D)!important;border-color:#C6A815!important;color:#202A33!important;font-weight:800!important;box-shadow:0 4px 10px rgba(185,154,18,.12)}
      .btn-primary:hover{background:#F2D957!important;border-color:#B99A12!important;color:#202A33!important;box-shadow:0 7px 15px rgba(185,154,18,.18)}
      .btn-outline-primary{color:#263543!important;border-color:#C7A91C!important;background:#fff!important;font-weight:700!important}
      .btn-outline-primary:hover{background:#FFF7D5!important;color:#263543!important}
      .btn-outline-secondary{color:#536171!important;border-color:#D8E0E8!important;background:#fff!important}
      .btn-outline-secondary:hover{background:#F2F5F8!important;color:#263543!important}
      .btn-danger{background:var(--nexa-red)!important;border-color:var(--nexa-red)!important;color:#fff!important}
      .alert{border-radius:11px;font-size:11px;line-height:1.55}
      .shiny-notification{border-radius:12px;box-shadow:0 12px 28px rgba(24,35,46,.16);font-family:'Inter','Segoe UI',sans-serif;font-size:12px}
      .small-note{font-size:10px;color:#8994A0;line-height:1.6}
      .nexa-footer{text-align:center;color:#97A1AC;font-size:9px;padding:13px 18px 17px;letter-spacing:.15px}

      /* CAPA PREMIUM: JERARQUIA, ESPACIADO Y COMPONENTES */
      body,button,input,select,textarea,.form-control,.form-select{
        font-family:'Inter','Segoe UI',Arial,sans-serif;
      }
      h1,h2,h3,h4,h5,h6,
      .nexa-brand-name,.nexa-topbar-institution,.nexa-hero h2,
      .nexa-page-heading,.nexa-card-title,.nexa-metric-value,
      .nexa-login-title,.nexa-login-school-title{
        font-family:'Poppins','Inter','Segoe UI',sans-serif;
        font-feature-settings:'ss01' on;
      }
      h1,h2,h3,h4,h5,h6{font-weight:700;line-height:1.2}
      body{font-size:14px;line-height:1.55;letter-spacing:-.08px}

      .nexa-shell{
        width:calc(100% - 28px);
        border:1px solid #E7EAF0;
        border-radius:24px;
        box-shadow:0 20px 58px rgba(27,34,43,.075);
      }
      .nexa-sidebar{
        background:linear-gradient(180deg,#25282B 0%,#202326 58%,#1B1E21 100%);
        width:270px;flex-basis:270px;
        padding:25px 16px 19px;
      }
      .nexa-sidebar-brand{padding:5px 9px 23px;gap:13px}
      .nexa-sidebar-crest{width:53px;height:60px;border-radius:14px;padding:5px}
      .nexa-brand-name{font-size:24px;letter-spacing:1.6px}
      .nexa-brand-caption{font-size:9px;letter-spacing:1px;color:#E8D77A}
      .nexa-menu-label{font-size:10px;letter-spacing:1.35px;color:#E7D36C}
      .nexa-nav-btn{
        min-height:43px;padding:11px 13px!important;border-radius:12px!important;
        font-size:12.5px!important;font-weight:600!important;color:#D5D9DE!important;
      }
      .nexa-nav-btn .fa{font-size:14px;color:#AEB5BC}
      .nexa-nav-btn.active{
        background:linear-gradient(135deg,#F0D34A,#E5C52D)!important;
        border:1px solid #D6B51E!important;border-left:1px solid #D6B51E!important;
        color:#242629!important;
        box-shadow:0 7px 18px rgba(220,187,34,.18)!important;
      }
      .nexa-nav-btn.active .fa{color:#242629}
      .nexa-sidebar-footer{font-size:10px;color:#B8BEC5}
      .nexa-sidebar-footer strong{color:#F0D34A}

      .nexa-topbar{
        min-height:86px;padding:14px 29px;background:rgba(255,255,255,.97);
        box-shadow:0 3px 14px rgba(27,34,43,.025);
      }
      .nexa-topbar-crest{width:48px;height:54px;flex-basis:48px}
      .nexa-topbar-institution{font-size:15px;font-weight:700;letter-spacing:-.25px}
      .nexa-topbar-subtitle{font-size:11px;line-height:1.5}
      .nexa-user-chip{background:#F7F8FA;border-color:#EAEDF1;border-radius:14px;padding:8px 13px}
      .nexa-user-avatar{background:#FFF4C5;color:#705D08;border-radius:12px}
      .nexa-user-label{font-size:11.5px;font-weight:700}

      .nexa-content{padding:30px 32px 34px}
      .nexa-hero{
        padding:34px 36px;border-radius:21px;margin-bottom:23px;
        border:0;border-left:6px solid var(--nexa-gold);border-bottom:0;
        background:linear-gradient(105deg,rgba(30,33,36,.96) 0%,rgba(38,42,46,.88) 70%,rgba(43,46,49,.80) 100%),url('fachada_gabino.jpg') center 42%/cover no-repeat;
        box-shadow:0 14px 32px rgba(28,32,36,.13);
      }
      .nexa-hero-eyebrow{font-size:10px;letter-spacing:1.7px;margin-bottom:11px}
      .nexa-hero h2{font-size:29px;line-height:1.2;font-weight:700;letter-spacing:-.8px;margin-bottom:9px}
      .nexa-hero p{font-size:13px;line-height:1.7;color:#EDF0F2}
      .nexa-page-heading{font-size:27px;line-height:1.22;letter-spacing:-.8px;margin:2px 0 7px}
      .nexa-page-subtitle{font-size:12px;line-height:1.7;margin-bottom:22px;color:#7B8794}

      .nexa-metric{
        min-height:124px;padding:21px 20px;border-radius:19px;
        border:1px solid #E8EBF0;background:#fff;
        box-shadow:0 7px 22px rgba(27,34,43,.045);
      }
      .nexa-metric:before{
        content:'';position:absolute;left:0;right:0;top:0;height:4px;
        background:var(--metric-accent,#E7C629);border-radius:19px 19px 0 0;
      }
      .nexa-metric:after{
        content:'';position:absolute;right:-25px;top:-31px;bottom:auto;
        width:88px;height:88px;border-radius:50%;
        background:var(--metric-wash,rgba(231,198,41,.13));
      }
      .row > [class*='col-']:nth-child(1) .nexa-metric{--metric-accent:#E7C629;--metric-wash:rgba(231,198,41,.16)}
      .row > [class*='col-']:nth-child(2) .nexa-metric{--metric-accent:#C94048;--metric-wash:rgba(201,64,72,.10)}
      .row > [class*='col-']:nth-child(3) .nexa-metric{--metric-accent:#D69A35;--metric-wash:rgba(214,154,53,.13)}
      .row > [class*='col-']:nth-child(4) .nexa-metric{--metric-accent:#59636E;--metric-wash:rgba(89,99,110,.10)}
      .nexa-metric-icon{width:48px;height:48px;flex-basis:48px;border-radius:15px;z-index:1}
      .nexa-metric-label{font-size:10.5px;font-weight:700;color:#778391}
      .nexa-metric-value{font-size:28px;letter-spacing:-.8px;font-weight:700}
      .nexa-metric-foot{font-size:10px;line-height:1.45}

      .nexa-card{
        border:1px solid #E7EBF0;border-radius:19px;padding:23px 24px;
        box-shadow:0 7px 23px rgba(27,34,43,.04);margin-bottom:19px;
      }
      .nexa-card-title{font-size:16px;font-weight:700;letter-spacing:-.35px;margin-bottom:6px}
      .nexa-card-subtitle{font-size:11px;line-height:1.65;color:#87919C;margin-bottom:16px}
      .form-panel,.competency-panel{border-radius:15px;border-color:#E8ECF1;box-shadow:0 4px 15px rgba(27,34,43,.025)}
      .competency-title{font-family:'Poppins','Inter',sans-serif;font-size:14px;font-weight:700}
      .competency-description{font-size:11px;line-height:1.7}

      .nexa-card .table-wrap{
        border-radius:14px;border-color:#E7EBF0;box-shadow:0 4px 14px rgba(27,34,43,.025);
      }
      .nexa-card .table-wrap table,.nexa-card .table-wrap .table{
        font-size:12px;line-height:1.6;color:#39434D;
      }
      .nexa-card .table-wrap table thead th,.nexa-card .table-wrap .table thead th{
        background:#292D31!important;color:#fff!important;font-family:'Poppins','Inter',sans-serif;
        font-size:10.5px;font-weight:600!important;letter-spacing:.2px;
        padding:14px 16px!important;border-bottom:3px solid var(--nexa-gold)!important;
      }
      .nexa-card .table-wrap table tbody td,.nexa-card .table-wrap .table tbody td{
        padding:13px 16px!important;border-bottom:1px solid #EDF0F3!important;
      }
      .nexa-card .table-wrap table tbody tr:nth-child(even) td,.nexa-card .table-wrap .table tbody tr:nth-child(even) td{background:#F8F9FB!important}
      .nexa-card .table-wrap table tbody tr:hover td,.nexa-card .table-wrap .table tbody tr:hover td{background:#FFF9E4!important}

      label,.form-label{font-size:12px;font-weight:600;color:#3F4954}
      .form-control,.form-select{
        min-height:44px;border-radius:12px;background:#FBFCFD;font-size:13px;
        border-color:#DDE3E9;padding:10px 13px;
      }
      textarea.form-control{min-height:96px}
      .btn{min-height:39px;border-radius:11px;font-size:12px;font-weight:600;padding:9px 15px}
      .btn-primary{background:linear-gradient(135deg,#F0D34A,#E4C32A)!important;border-color:#D2B21D!important;color:#242629!important}
      .btn-primary:hover{background:#F5DA58!important;border-color:#C8A916!important;color:#242629!important}
      .btn-danger{background:#C94048!important;border-color:#C94048!important}
      .alert{font-size:12px;line-height:1.65;border-radius:13px}
      .nexa-footer{font-size:10px;letter-spacing:.2px}

      /* ADAPTACION A TABLET Y MOVIL */
      @media(max-width:1100px){
        .nexa-sidebar{width:250px;flex-basis:250px}
        .nexa-content{padding:22px}
        .nexa-topbar{padding:12px 19px}
      }
      @media(max-width:900px){
        .nexa-shell{display:block;margin:8px;border-radius:17px;overflow:visible}
        .nexa-sidebar{width:100%;min-height:unset;border-radius:16px 16px 0 0;padding:13px 14px 12px}
        .nexa-sidebar-brand{padding:3px 7px 12px;margin-bottom:8px}
        .nexa-sidebar-footer{display:none}
        .nexa-menu-label{padding:8px 9px 5px}
        .nexa-menu-label:before{content:'';display:inline-block;width:5px;height:5px;background:var(--nexa-gold);border-radius:50%;margin:0 8px 1px 0}
        .nexa-nav-btn{display:inline-flex!important;width:auto!important;max-width:100%;padding:8px 10px!important;margin:2px!important;font-size:11px!important}
        .nexa-topbar{position:relative;padding:12px 15px;flex-wrap:wrap;min-height:70px}
        .nexa-content{padding:17px 15px 22px}
        .nexa-hero{padding:22px;border-radius:15px}
        .nexa-hero h2{font-size:21px}
        .nexa-login-card{grid-template-columns:1fr;max-width:680px}
        .nexa-login-brand-panel{min-height:280px;padding:32px;border-right:0;border-bottom:4px solid var(--nexa-gold)}
        .nexa-login-crest{width:78px;height:90px;margin-bottom:15px}
        .nexa-login-school-title{font-size:25px}
        .nexa-login-form-panel{padding:34px}
      }
      @media(max-width:560px){
        .nexa-login-wrap{padding:10px}
        .nexa-login-card{border-radius:17px;min-height:0}
        .nexa-login-brand-panel{min-height:235px;padding:23px}
        .nexa-login-form-panel{padding:27px 21px}
        .nexa-login-title{font-size:32px}
        .nexa-user-chip{display:none}
        .nexa-content{padding:13px 11px 18px}
        .nexa-metric{padding:13px;min-height:90px}
        .nexa-metric-value{font-size:22px}
        .nexa-topbar-crest{width:36px;height:42px}
        .nexa-topbar-subtitle{font-size:9px}
        .nexa-card{padding:15px 13px;border-radius:13px}
        .nexa-card .table-wrap table,.nexa-card .table-wrap .table{min-width:540px}
        .nexa-card .table-wrap table thead th{font-size:9.5px;padding:11px 12px!important}
        .nexa-card .table-wrap table tbody td{padding:10px 12px!important}
        .nexa-page-heading{font-size:21px}
      }
      @media(prefers-reduced-motion:reduce){
        *,*::before,*::after{scroll-behavior:auto!important;transition:none!important;animation:none!important}
      }


      /* ======================================================
         NEXA 3.6 · SIGNATURE EDITION
         Capa de refinamiento visual. No altera la lógica Shiny.
         ====================================================== */
      :root{
        --nexa-ink:#202428;
        --nexa-ink-soft:#30363B;
        --nexa-gold:#E7C629;
        --nexa-gold-dark:#B99A12;
        --nexa-red:#C94048;
        --nexa-paper:#F4F5F7;
        --nexa-border:#E6E9ED;
        --nexa-text:#303943;
        --nexa-muted:#7B8792;
        --nexa-shadow:0 14px 36px rgba(31,37,42,.055);
      }

      body{
        background:
          radial-gradient(ellipse at 5% 0%,rgba(231,198,41,.055),transparent 30%),
          linear-gradient(180deg,#F7F8FA 0%,#F1F3F5 100%);
        color:#303943;
        font-size:14px;
        line-height:1.62;
      }
      h1,h2,h3,h4,h5,h6,
      .nexa-brand-name,.nexa-topbar-institution,.nexa-hero h2,
      .nexa-page-heading,.nexa-card-title,.nexa-metric-value,
      .nexa-login-title,.nexa-login-school-title{
        font-family:'Poppins','Inter','Segoe UI',sans-serif;
        letter-spacing:-.45px;
      }

      .nexa-shell{
        width:calc(100% - 30px);
        max-width:1760px;
        margin:15px auto;
        border:1px solid rgba(222,226,231,.95);
        border-radius:25px;
        box-shadow:0 22px 64px rgba(28,34,39,.075);
      }
      .nexa-sidebar{
        width:274px;
        flex-basis:274px;
        background:linear-gradient(180deg,#24282C 0%,#202428 55%,#1A1E22 100%);
        padding:25px 16px 19px;
      }
      .nexa-sidebar:before{
        width:3px;
        background:linear-gradient(180deg,#E7C629 0%,rgba(231,198,41,.32) 45%,transparent 100%);
      }
      .nexa-sidebar-brand{
        padding:5px 9px 23px;
        gap:13px;
        border-bottom-color:rgba(255,255,255,.10);
      }
      .nexa-sidebar-crest{
        width:54px;height:62px;flex-basis:54px;
        border-radius:15px;padding:5px;
        box-shadow:0 8px 20px rgba(0,0,0,.22);
      }
      .nexa-brand-name{font-size:24px;letter-spacing:1.5px}
      .nexa-brand-caption{font-size:9px;letter-spacing:1px;color:#E8D77A}
      .nexa-menu-label{font-size:9.5px;letter-spacing:1.45px;color:#E7D36C}
      .nexa-nav-btn{
        min-height:44px;
        padding:11px 13px!important;
        border-radius:12px!important;
        font-size:12px!important;
        font-weight:600!important;
        color:#D6DADF!important;
      }
      .nexa-nav-btn .fa{font-size:14px;color:#AEB6BE}
      .nexa-nav-btn:hover{
        background:rgba(255,255,255,.075)!important;
        color:#fff!important;
        transform:translateX(2px);
      }
      .nexa-nav-btn.active{
        background:linear-gradient(100deg,rgba(231,198,41,.17),rgba(231,198,41,.055))!important;
        border:1px solid rgba(231,198,41,.14)!important;
        border-left:3px solid #E7C629!important;
        color:#FFF5C2!important;
        box-shadow:0 7px 18px rgba(0,0,0,.12)!important;
      }
      .nexa-nav-btn.active .fa{color:#E7C629}
      .nexa-sidebar-footer{
        border-top-color:rgba(255,255,255,.10);
        color:#B7BEC5;
        line-height:1.85;
      }
      .nexa-sidebar-footer strong{color:#E7C629}

      .nexa-topbar{
        min-height:88px;
        padding:15px 30px;
        background:rgba(255,255,255,.94);
        border-bottom:1px solid #E8EBEF;
        box-shadow:0 5px 18px rgba(32,36,40,.035);
        backdrop-filter:blur(16px);
      }
      .nexa-topbar-crest{
        width:49px;height:56px;flex-basis:49px;
        padding:2px;
        border-radius:12px;
        background:#fff;
      }
      .nexa-topbar-institution{font-size:15px;font-weight:800;letter-spacing:-.3px}
      .nexa-topbar-subtitle{font-size:10.5px;color:#89939D}
      .nexa-user-chip{
        padding:8px 13px;
        background:#F7F8F9;
        border:1px solid #EAEDF0;
        border-radius:14px;
      }
      .nexa-user-avatar{
        width:38px;height:38px;
        border-radius:12px;
        background:#FFF4C6;
        color:#6F5B08;
      }
      .nexa-user-label{font-size:11.5px;font-weight:800}
      .nexa-session-label{font-size:9.5px}

      .nexa-content{padding:31px 33px 36px}
      .nexa-hero{
        min-height:150px;
        padding:34px 38px;
        margin-bottom:24px;
        border:0;
        border-left:6px solid #E7C629;
        border-radius:22px;
        background:
          linear-gradient(105deg,rgba(31,35,38,.97) 0%,rgba(37,41,44,.90) 62%,rgba(37,41,44,.76) 100%),
          url('fachada_gabino.jpg') center 42%/cover no-repeat;
        box-shadow:0 16px 36px rgba(27,31,35,.14);
      }
      .nexa-hero:after{
        width:290px;height:290px;
        right:-82px;top:-160px;
        border-color:rgba(231,198,41,.28);
        box-shadow:0 0 0 32px rgba(231,198,41,.05),0 0 0 68px rgba(231,198,41,.025);
      }
      .nexa-hero-eyebrow{
        font-size:9.5px;
        letter-spacing:1.9px;
        color:#F1D64F;
        margin-bottom:12px;
      }
      .nexa-hero h2{
        font-size:30px;
        line-height:1.18;
        font-weight:800;
        letter-spacing:-.9px;
        margin-bottom:9px;
      }
      .nexa-hero p{font-size:13px;line-height:1.75;color:#E5E9EC}
      .nexa-page-heading{
        font-size:27px;
        font-weight:800;
        letter-spacing:-.85px;
        margin:2px 0 9px;
      }
      .nexa-page-heading:after{
        content:'';
        display:block;
        width:42px;height:4px;
        margin-top:11px;
        border-radius:5px;
        background:linear-gradient(90deg,#E7C629 0%,#C94048 100%);
      }
      .nexa-page-subtitle{
        font-size:12px;
        line-height:1.75;
        color:#7C8791;
        margin-bottom:23px;
      }

      .nexa-metric{
        min-height:128px;
        padding:22px 21px;
        border:1px solid #E7EAED;
        border-radius:20px;
        background:linear-gradient(145deg,#FFFFFF 0%,#FCFCFB 100%);
        box-shadow:0 8px 24px rgba(30,36,40,.045);
        transition:transform .2s ease,box-shadow .2s ease,border-color .2s ease;
      }
      .nexa-metric:hover{
        transform:translateY(-4px);
        border-color:#E5D78C;
        box-shadow:0 15px 30px rgba(30,36,40,.085);
      }
      .nexa-metric-icon{
        width:49px;height:49px;flex-basis:49px;
        border-radius:15px;
        background:linear-gradient(145deg,#FFF8D9,#F8EDB5);
        color:#6F5B08;
        font-size:18px;
      }
      .nexa-metric-label{
        font-size:10.5px;
        color:#78838D;
        letter-spacing:.35px;
        text-transform:uppercase;
      }
      .nexa-metric-value{
        font-size:29px;
        font-weight:800;
        letter-spacing:-1px;
        color:#24292D;
      }
      .nexa-metric-foot{font-size:10px;color:#929BA4}

      .nexa-card{
        position:relative;
        background:#fff;
        border:1px solid #E7EAED;
        border-radius:21px;
        padding:24px 25px;
        margin-bottom:20px;
        box-shadow:0 8px 26px rgba(30,36,40,.04);
        transition:border-color .2s ease,box-shadow .2s ease;
      }
      .nexa-card-title{
        font-size:16px;
        font-weight:800;
        letter-spacing:-.35px;
        color:#252A2E;
        margin-bottom:7px;
      }
      .nexa-card-subtitle{font-size:11px;line-height:1.7;color:#89939D}
      .competency-panel{
        border:1px solid #E9ECEF;
        border-left:3px solid #E7C629;
        border-radius:15px;
        padding:17px 19px;
        background:linear-gradient(110deg,#FFFFFF,#FCFCFA);
        box-shadow:0 5px 16px rgba(30,36,40,.035);
        transition:transform .18s ease,box-shadow .18s ease;
      }
      .competency-panel:hover{
        transform:translateY(-2px);
        box-shadow:0 9px 20px rgba(30,36,40,.06);
      }
      .competency-title{font-size:13px;font-weight:800;color:#252A2E}
      .competency-description{font-size:11px;line-height:1.75;color:#7E8993}

      .nexa-card .table-wrap{
        border:1px solid #E7EAED;
        border-radius:15px;
        box-shadow:0 5px 17px rgba(30,36,40,.025);
        scrollbar-color:#D7C45B transparent;
      }
      .nexa-card .table-wrap table,
      .nexa-card .table-wrap table.table,
      .nexa-card .table-wrap .table{
        font-size:12px;
        line-height:1.65;
        color:#3B454E;
      }
      .nexa-card .table-wrap table thead th,
      .nexa-card .table-wrap .table thead th{
        position:sticky;
        top:0;
        z-index:2;
        background:#292D31!important;
        color:#FFFFFF!important;
        font-family:'Poppins','Inter',sans-serif;
        font-size:10.5px;
        font-weight:700!important;
        letter-spacing:.35px;
        padding:15px 16px!important;
        border-bottom:3px solid #E7C629!important;
      }
      .nexa-card .table-wrap table tbody td,
      .nexa-card .table-wrap .table tbody td{
        padding:13px 16px!important;
        border-bottom:1px solid #ECEFF1!important;
      }
      .nexa-card .table-wrap table tbody tr:nth-child(even) td,
      .nexa-card .table-wrap .table tbody tr:nth-child(even) td{background:#F7F8F9!important}
      .nexa-card .table-wrap table tbody tr:hover td,
      .nexa-card .table-wrap .table tbody tr:hover td{background:#FFF9E3!important}

      label,.form-label{
        font-size:12px;
        font-weight:700;
        color:#3A444D;
        margin-bottom:8px;
      }
      .form-control,.form-select{
        min-height:45px;
        border:1px solid #DDE2E7;
        border-radius:12px;
        background:#FBFCFD;
        color:#303943;
        font-size:13px;
        padding:10px 14px;
        box-shadow:none;
        transition:border-color .18s ease,box-shadow .18s ease,background .18s ease;
      }
      .form-control:focus,.form-select:focus{
        border-color:#C5A91D;
        background:#fff;
        box-shadow:0 0 0 .23rem rgba(231,198,41,.17);
      }
      .shiny-input-container{margin-bottom:15px}
      textarea.form-control{min-height:105px}
      .btn{
        min-height:41px;
        border-radius:11px;
        font-size:12px;
        font-weight:700;
        padding:10px 16px;
        letter-spacing:.05px;
        transition:transform .18s ease,box-shadow .18s ease,background .18s ease;
      }
      .btn-primary{
        background:linear-gradient(135deg,#303438 0%,#202428 100%)!important;
        border:1px solid #B99A12!important;
        color:#FFFFFF!important;
        box-shadow:0 6px 15px rgba(31,36,40,.12);
      }
      .btn-primary .fa{color:#E7C629}
      .btn-primary:hover{
        background:linear-gradient(135deg,#F0D64E 0%,#E2BF1A 100%)!important;
        border-color:#C6A617!important;
        color:#242629!important;
        box-shadow:0 9px 19px rgba(185,154,18,.19);
      }
      .btn-primary:hover .fa{color:#242629}
      .btn-outline-primary{
        color:#303438!important;
        border:1px solid #C5A91D!important;
        background:#fff!important;
      }
      .btn-outline-primary:hover{background:#FFF7D5!important;color:#242629!important}
      .btn-danger{
        background:#C94048!important;
        border-color:#B93740!important;
        color:#fff!important;
        box-shadow:0 5px 13px rgba(201,64,72,.14);
      }
      .btn-danger:hover{background:#AD3038!important}
      .alert,.nexa-note,.nexa-warning,.nexa-danger{
        border-radius:14px;
        line-height:1.7;
      }
      .nexa-note{background:#FFF9E3;border-color:#F0E3A9;color:#685A20}
      .nexa-warning{background:#FFF5E8;border-color:#F0DDBE;color:#795B25}
      .nexa-danger{background:#FFF0F1;border-color:#F0D4D6;color:#873B42}
      .shiny-notification{
        border-radius:14px;
        border:1px solid #E7EAED;
        box-shadow:0 15px 35px rgba(25,30,34,.16);
        font-family:'Inter','Segoe UI',sans-serif;
      }
      .nexa-footer{
        padding:15px 18px 19px;
        color:#929BA4;
        font-size:10px;
        letter-spacing:.2px;
      }
      .nexa-card .shiny-plot-output{
        border-radius:14px;
        background:linear-gradient(180deg,#FFFFFF,#FCFCFB);
      }
      ::selection{background:rgba(231,198,41,.28);color:#202428}
      *{scrollbar-width:thin;scrollbar-color:#D2D8DE transparent}
      *::-webkit-scrollbar{width:9px;height:9px}
      *::-webkit-scrollbar-thumb{background:#D2D8DE;border-radius:20px;border:2px solid transparent;background-clip:padding-box}
      *::-webkit-scrollbar-thumb:hover{background:#B9C1C9;border:2px solid transparent;background-clip:padding-box}

      @media(max-width:1100px){
        .nexa-sidebar{width:250px;flex-basis:250px}
        .nexa-content{padding:24px}
      }
      @media(max-width:900px){
        .nexa-shell{width:calc(100% - 16px);margin:8px;border-radius:18px}
        .nexa-sidebar{width:100%;min-height:unset;border-radius:17px 17px 0 0;padding:13px 14px 12px}
        .nexa-sidebar-footer{display:none}
        .nexa-nav-btn{display:inline-flex!important;width:auto!important;max-width:100%;font-size:11px!important}
        .nexa-topbar{position:relative;padding:12px 16px;flex-wrap:wrap}
        .nexa-content{padding:19px 16px 24px}
        .nexa-hero{min-height:unset;padding:24px 23px;border-radius:17px}
        .nexa-hero h2{font-size:23px}
        .nexa-login-card{grid-template-columns:1fr;max-width:680px}
      }
      @media(max-width:560px){
        .nexa-shell{width:100%;margin:0;border-radius:0}
        .nexa-content{padding:14px 11px 20px}
        .nexa-topbar{padding:11px 12px}
        .nexa-user-chip{display:none}
        .nexa-hero{padding:20px 18px}
        .nexa-hero h2{font-size:21px}
        .nexa-page-heading{font-size:22px}
        .nexa-card{padding:16px 14px;border-radius:15px}
        .nexa-metric{min-height:98px;padding:14px}
        .nexa-metric-value{font-size:23px}
      }

      /* NEXA 3.6 | refinamiento de interacción y accesibilidad */
      .nexa-topbar{gap:12px}
      .nexa-user-area{flex-wrap:wrap;justify-content:flex-end}
      .nexa-card{transition:box-shadow .18s ease,border-color .18s ease}
      .nexa-card:hover{border-color:#DADDE0;box-shadow:0 11px 30px rgba(28,34,39,.055)}
      .nexa-nav-btn:focus-visible,.btn:focus-visible,.form-control:focus-visible,.form-select:focus-visible{
        outline:3px solid rgba(231,198,41,.38)!important;outline-offset:2px
      }
      .nexa-card .table-wrap{overscroll-behavior-x:contain}
      .nexa-login-security,.nexa-note,.nexa-warning,.nexa-danger{font-size:11.5px}
      .nexa-footer{line-height:1.6}
      @media(prefers-reduced-motion:reduce){
        *,*::before,*::after{scroll-behavior:auto!important;transition:none!important;animation:none!important}
      }


      /* =========================================================
         NEXA 3.6 | RESPONSIVE EDITION
         Mantiene la identidad grafito + dorado + rojo.
         Escritorio: menu lateral. Movil: navegacion inferior.
         Esta capa solo modifica presentacion; no altera datos,
         permisos, autenticacion ni operaciones del servidor.
         ========================================================= */

      html, body { min-width:320px; }
      body { overflow-x:hidden; }
      .nexa-shell { width:calc(100% - 32px); max-width:1640px; }
      .nexa-sidebar { flex:0 0 258px; width:258px; }
      .nexa-main { min-width:0; }
      .nexa-content { min-width:0; }
      .nexa-card, .nexa-metric { min-width:0; }
      .nexa-topbar-brand { min-width:0; }
      .nexa-topbar-institution { overflow-wrap:anywhere; }
      .nexa-user-area { flex-shrink:0; }

      /* Las tablas conservan sus columnas y se desplazan dentro de su tarjeta. */
      .nexa-card .table-wrap {
        max-width:100%;
        overflow-x:auto;
        -webkit-overflow-scrolling:touch;
      }

      /* Pantallas medianas y tablets */
      @media (max-width:1100px) and (min-width:901px) {
        .nexa-shell { width:calc(100% - 22px); margin:11px auto; }
        .nexa-sidebar { flex-basis:232px; width:232px; padding-left:12px; padding-right:12px; }
        .nexa-content { padding:22px 20px 26px; }
        .nexa-topbar { padding:12px 20px; }
      }

      /* Movil y tablet: la navegacion se convierte en barra inferior */
      @media (max-width:900px) {
        body { padding-bottom:0; }
        .nexa-shell {
          display:block;
          width:100%;
          max-width:none;
          min-height:100vh;
          margin:0;
          border:0;
          border-radius:0;
          overflow:visible;
          box-shadow:none;
          background:var(--nexa-paper);
        }
        .nexa-main {
          display:flex;
          flex-direction:column;
          width:100%;
          min-height:100vh;
        }
        .nexa-sidebar {
          position:fixed;
          z-index:1000;
          left:0;
          right:0;
          top:auto;
          bottom:0;
          display:flex;
          flex-direction:row;
          align-items:center;
          width:100%;
          height:calc(76px + env(safe-area-inset-bottom));
          min-height:0;
          flex:0 0 auto;
          padding:6px 8px calc(6px + env(safe-area-inset-bottom));
          border-radius:16px 16px 0 0;
          border-top:1px solid rgba(231,198,41,.55);
          background:rgba(29,34,39,.98);
          box-shadow:0 -8px 28px rgba(20,27,33,.16);
          backdrop-filter:blur(14px);
        }
        .nexa-sidebar:before {
          top:0;
          left:0;
          width:100%;
          height:2px;
          background:linear-gradient(90deg,transparent,var(--nexa-gold),transparent);
        }
        .nexa-sidebar-brand,
        .nexa-sidebar-footer,
        .nexa-menu-label { display:none!important; }

        #menu_principal {
          display:flex!important;
          align-items:stretch;
          justify-content:flex-start;
          gap:4px;
          width:100%;
          min-width:0;
          height:100%;
          overflow-x:auto;
          overflow-y:hidden;
          overscroll-behavior-x:contain;
          scrollbar-width:thin;
          scrollbar-color:rgba(231,198,41,.55) transparent;
          -webkit-overflow-scrolling:touch;
        }
        #menu_principal::-webkit-scrollbar { height:3px; }
        #menu_principal::-webkit-scrollbar-thumb {
          background:rgba(231,198,41,.55);
          border-radius:8px;
        }
        #menu_principal .nexa-nav-btn {
          display:flex!important;
          flex:1 0 82px;
          min-width:76px;
          max-width:116px;
          width:auto!important;
          height:60px;
          min-height:60px;
          flex-direction:column;
          align-items:center!important;
          justify-content:center;
          gap:4px!important;
          margin:0!important;
          padding:5px 4px!important;
          border:1px solid transparent!important;
          border-left:1px solid transparent!important;
          border-radius:11px!important;
          color:#D5DCE2!important;
          font-size:9px!important;
          line-height:1.15;
          text-align:center!important;
          white-space:normal!important;
          box-shadow:none!important;
          transform:none!important;
        }
        #menu_principal .nexa-nav-btn .fa,
        #menu_principal .nexa-nav-btn svg {
          display:block;
          width:auto;
          height:16px;
          margin:0;
          color:#AEB9C3;
          font-size:15px;
        }
        #menu_principal .nexa-nav-btn span {
          display:block;
          max-width:100%;
          overflow-wrap:anywhere;
        }
        #menu_principal .nexa-nav-btn.active {
          background:rgba(231,198,41,.15)!important;
          border:1px solid rgba(231,198,41,.22)!important;
          color:#FFF0A6!important;
        }
        #menu_principal .nexa-nav-btn.active .fa,
        #menu_principal .nexa-nav-btn.active svg {
          color:var(--nexa-gold)!important;
        }

        .nexa-topbar {
          position:sticky;
          top:0;
          z-index:100;
          display:flex;
          flex-wrap:nowrap;
          justify-content:space-between;
          gap:8px;
          min-height:68px;
          padding:9px 15px;
          background:rgba(255,255,255,.97);
          backdrop-filter:blur(14px);
        }
        .nexa-topbar-brand { gap:9px; flex:1 1 auto; }
        .nexa-topbar-crest { width:39px; height:43px; flex:0 0 39px; }
        .nexa-topbar-institution { font-size:12px; line-height:1.25; }
        .nexa-topbar-subtitle { font-size:9px; margin-top:3px; }
        .nexa-user-area { gap:6px; }
        .nexa-user-area .btn {
          min-height:34px;
          padding:7px 9px;
          font-size:10px;
          white-space:nowrap;
        }
        .nexa-content {
          width:100%;
          padding:19px 17px calc(104px + env(safe-area-inset-bottom));
        }
        .nexa-hero {
          padding:23px 22px;
          margin-bottom:17px;
          border-radius:16px;
        }
        .nexa-hero h2 { font-size:22px; }
        .nexa-page-heading { font-size:22px; }
        .nexa-card { padding:17px 16px; border-radius:15px; }
        .nexa-card-title { font-size:14px; }
        .nexa-metric { min-height:100px; padding:14px; gap:10px; }
        .nexa-metric-icon { width:39px; height:39px; flex-basis:39px; }
        .nexa-metric-value { font-size:22px; }
        .nexa-footer { padding-bottom:calc(90px + env(safe-area-inset-bottom)); }
      }

      /* Telefonos: densidad compacta sin perder legibilidad */
      @media (max-width:560px) {
        .nexa-topbar { min-height:60px; padding:8px 11px; }
        .nexa-topbar-crest { width:34px; height:38px; flex-basis:34px; }
        .nexa-topbar-institution {
          max-width:190px;
          font-size:10.5px;
          white-space:nowrap;
          overflow:hidden;
          text-overflow:ellipsis;
        }
        .nexa-topbar-subtitle { display:none; }
        .nexa-user-chip { display:none!important; }
        .nexa-user-area .btn {
          display:inline-flex;
          align-items:center;
          justify-content:center;
          width:34px;
          min-width:34px;
          height:34px;
          padding:0!important;
          overflow:hidden;
          font-size:0!important;
        }
        .nexa-user-area .btn .fa,
        .nexa-user-area .btn svg {
          font-size:13px;
          width:14px;
          height:14px;
          margin:0;
        }
        .nexa-content { padding:14px 11px calc(98px + env(safe-area-inset-bottom)); }
        .nexa-hero { padding:19px 17px; margin-bottom:14px; }
        .nexa-hero-eyebrow { font-size:8px; letter-spacing:1.25px; }
        .nexa-hero h2 { font-size:19px; line-height:1.3; }
        .nexa-hero p { font-size:11px; }
        .nexa-page-heading { font-size:20px; }
        .nexa-page-subtitle { font-size:10.5px; margin-bottom:14px; }
        .nexa-card { padding:14px 12px; margin-bottom:12px; border-radius:13px; }
        .nexa-card-title { font-size:13px; }
        .nexa-card-subtitle { font-size:9.5px; }
        .nexa-metric {
          min-height:104px;
          display:flex;
          flex-direction:column;
          align-items:flex-start;
          justify-content:flex-start;
          gap:5px;
          padding:11px 10px;
          margin-bottom:10px;
          border-radius:13px;
        }
        .nexa-metric-icon { width:30px; height:30px; flex:0 0 30px; border-radius:9px; font-size:13px; }
        .nexa-metric-label { font-size:9px; line-height:1.2; }
        .nexa-metric-value { font-size:19px; line-height:1.1; }
        .nexa-metric-foot { font-size:8px; line-height:1.25; }
        .nexa-content .row:has(.nexa-metric) {
          display:grid;
          grid-template-columns:repeat(2,minmax(0,1fr));
          gap:8px;
          margin-left:0;
          margin-right:0;
        }
        .nexa-content .row:has(.nexa-metric) > [class*='col-'] {
          width:auto;
          max-width:none;
          flex:none;
          padding-left:0;
          padding-right:0;
        }
        .nexa-card .table-wrap table,
        .nexa-card .table-wrap table.table,
        .nexa-card .table-wrap .table { min-width:520px; font-size:10px; }
        .nexa-card .table-wrap table thead th,
        .nexa-card .table-wrap .table thead th { padding:10px 11px!important; font-size:9px; }
        .nexa-card .table-wrap table tbody td,
        .nexa-card .table-wrap .table tbody td { padding:9px 11px!important; }
        .form-control, .form-select { min-height:39px; font-size:11px; }
        .btn { min-height:37px; font-size:10px; }
        .nexa-login-wrap { min-height:100vh; padding:10px; }
        .nexa-login-brand-panel { min-height:215px; padding:22px; }
        .nexa-login-form-panel { padding:24px 19px; }
      }

      @media (max-width:360px) {
        .nexa-topbar-institution { max-width:145px; }
        #menu_principal .nexa-nav-btn { flex-basis:72px; min-width:68px; font-size:8px!important; }
        .nexa-content { padding-left:9px; padding-right:9px; }
      }

      @media (prefers-reduced-motion:reduce) {
        *,*::before,*::after { scroll-behavior:auto!important; transition:none!important; animation:none!important; }
      }

      .nexa-login-keyboard-hint{
        margin-top:10px;
        text-align:center;
        color:#929BA4;
        font-size:10px;
        line-height:1.5;
      }
      .nexa-login-keyboard-hint kbd{
        display:inline-block;
        min-width:19px;
        padding:2px 5px;
        border:1px solid #DDE2E7;
        border-bottom-width:2px;
        border-radius:5px;
        background:#F8F9FA;
        color:#59636D;
        font-family:inherit;
        font-size:9px;
        font-weight:700;
      }

    ")),
    tags$script(HTML("
      (function () {
        if (window.__nexaLoginKeyboardBound) return;
        window.__nexaLoginKeyboardBound = true;

        document.addEventListener('keydown', function (event) {
          var target = event.target;
          if (!target || (target.id !== 'usuario' && target.id !== 'clave')) return;
          if (target.disabled || target.readOnly || event.isComposing || event.repeat) return;

          var userInput = document.getElementById('usuario');
          var passInput = document.getElementById('clave');
          var loginButton = document.getElementById('btn_ingresar');
          if (!userInput || !passInput || !loginButton) return;

          /* Flechas verticales: recorrer los dos campos del acceso. */
          if (event.key === 'ArrowDown' && target.id === 'usuario') {
            event.preventDefault();
            passInput.focus();
            return;
          }

          if (event.key === 'ArrowUp' && target.id === 'clave') {
            event.preventDefault();
            userInput.focus();
            return;
          }

          /* Enter: ingresar si ambos datos están completos. */
          if (event.key === 'Enter') {
            event.preventDefault();
            var userValue = userInput.value.trim();
            var passValue = passInput.value;

            if (userValue.length > 0 && passValue.length > 0) {
              loginButton.click();
            } else if (target.id === 'usuario' && userValue.length > 0) {
              passInput.focus();
            } else if (target.id === 'clave' && userValue.length === 0) {
              userInput.focus();
            }
          }
        });
      })();
    "))
  ),
  uiOutput("vista_principal"),
  div(class = "nexa-footer", "I.E. Gabino Chacaltana Hernández · Pueblo Nuevo, Ica | NEXA 3.6 Institutional Edition · Gestión académica")
)
# 6. SERVIDOR -------------------------------------------------
server <- function(input, output, session) {
  # Identidad y navegación son particulares de cada sesión.
  usuario_activo <- reactiveVal(NULL)
  pagina_actual <- reactiveVal("inicio")
  mensaje_login <- reactiveVal(NULL)
  respaldo_pendiente <- reactiveVal(NULL)
  intentos_login <- reactiveVal(0L)
  bloqueo_login_hasta <- reactiveVal(NULL)
  
  estado_actual <- function() list(
    version = "3.6", usuarios = usuarios(), docentes = docentes(),
    estudiantes = estudiantes(), cursos = cursos(), planificacion = planificacion(),
    calificaciones = calificaciones(), cierres = cierres(), historial = historial(),
    observaciones = observaciones()
  )
  
  guardar_datos <- function() {
    tryCatch({
      guardar_estado_sql(estado_actual(), con_nexa36)
      TRUE
    }, error = function(e) {
      showNotification(
        paste("No se pudo guardar la información en SQL Server:", conditionMessage(e),
              "La operación no se confirmó; revisa la conexión y las claves foráneas."),
        type = "error", duration = 12
      )
      FALSE
    })
  }
  
  registrar_evento <- function(accion, detalle, usuario_forzado = NULL, rol_forzado = NULL) {
    activo <- usuario_activo()
    usr <- if (!is.null(usuario_forzado)) usuario_forzado else if (!is.null(activo)) activo$usuario else "sistema"
    rol <- if (!is.null(rol_forzado)) rol_forzado else if (!is.null(activo)) activo$rol else "SISTEMA"
    nuevo <- data.frame(
      fecha_hora = formatear_fecha(), usuario = as.character(usr), rol = as.character(rol),
      accion = as.character(accion), detalle = as.character(detalle), stringsAsFactors = FALSE
    )
    h <- rbind(historial(), nuevo)
    if (nrow(h) > 3000) h <- tail(h, 3000)
    historial(h)
  }
  
  es_director <- function() !is.null(usuario_activo()) && identical(usuario_activo()$rol, "DIRECTOR")
  es_docente <- function() !is.null(usuario_activo()) && identical(usuario_activo()$rol, "DOCENTE")
  es_estudiante <- function() !is.null(usuario_activo()) && identical(usuario_activo()$rol, "ESTUDIANTE")
  
  unidad_cerrada <- function(curso, unidad) {
    z <- cierres()
    any(z$curso == curso & z$unidad == unidad & z$cerrada %in% TRUE)
  }
  
  estado_boleta_unidad <- function(usuario, unidad) {
    z <- calificaciones()
    z <- z[z$estudiante_usuario == usuario & z$unidad == unidad, , drop = FALSE]
    claves_esperadas <- paste(competencias_catalogo$area, competencias_catalogo$competencia, sep = "||")
    claves_registradas <- unique(paste(z$curso, z$competencia, sep = "||"))
    registradas <- sum(claves_esperadas %in% claves_registradas)
    esperadas <- length(claves_esperadas)
    cerradas <- vapply(areas_curriculares, function(a) unidad_cerrada(a, unidad), logical(1))
    completa <- registradas == esperadas
    estado <- if (completa && all(cerradas)) {
      "Definitiva"
    } else if (completa) {
      "Completa · pendiente de cierre por Dirección"
    } else {
      "Provisional · faltan calificaciones"
    }
    list(estado = estado, registradas = registradas, esperadas = esperadas,
         faltantes = max(0L, esperadas - registradas),
         areas_cerradas = sum(cerradas), total_areas = length(areas_curriculares),
         definitiva = completa && all(cerradas))
  }
  
  mis_areas_docente <- reactive({
    req(es_docente())
    cursos()$curso[cursos()$docente_usuario == usuario_activo()$usuario]
  })
  
  nav_btn <- function(id, texto, icono, pagina) {
    actionButton(id, tagList(icon(icono), span(texto)),
                 class = paste("nexa-nav-btn", if (identical(pagina_actual(), pagina)) "active" else ""))
  }
  
  # 6.1 Autenticacion -----------------------------------------
  observeEvent(input$btn_ingresar, {
    if (!is.null(bloqueo_login_hasta()) && Sys.time() < bloqueo_login_hasta()) {
      segundos <- ceiling(as.numeric(difftime(bloqueo_login_hasta(), Sys.time(), units = "secs")))
      mensaje_login(paste("Acceso temporalmente bloqueado. Intenta nuevamente en", segundos, "segundos."))
      return()
    }
    if (!is.null(bloqueo_login_hasta()) && Sys.time() >= bloqueo_login_hasta()) {
      bloqueo_login_hasta(NULL)
      intentos_login(0L)
    }
    usr <- trimws(if (is.null(input$usuario)) "" else input$usuario)
    clave <- if (is.null(input$clave)) "" else input$clave
    if (!nzchar(usr) || !nzchar(clave)) {
      mensaje_login("Completa tu usuario y contraseña para ingresar.")
      return()
    }
    base <- usuarios()
    fila <- which(base$usuario == usr)
    correcto <- FALSE
    if (length(fila) == 1 && base$rol[fila] %in% c("DIRECTOR", "DOCENTE", "ESTUDIANTE")) {
      correcto <- tryCatch(sodium::password_verify(base$hash_clave[fila], clave), error = function(e) FALSE)
    }
    if (isTRUE(correcto)) {
      intentos_login(0L)
      bloqueo_login_hasta(NULL)
      usuario_activo(list(usuario = base$usuario[fila], nombre = base$nombre[fila], rol = base$rol[fila]))
      pagina_actual("inicio")
      mensaje_login(NULL)
      registrar_evento("Inicio de sesión", "Acceso correcto", usr, base$rol[fila])
      guardar_datos()
    } else {
      nuevos_intentos <- intentos_login() + 1L
      if (nuevos_intentos >= 5L) {
        intentos_login(0L)
        bloqueo_login_hasta(Sys.time() + 5 * 60)
        mensaje_login("Se alcanzaron cinco intentos fallidos. El acceso se bloqueará durante cinco minutos en esta sesión.")
      } else {
        intentos_login(nuevos_intentos)
        mensaje_login(paste("Usuario o contraseña incorrectos. Intento", nuevos_intentos, "de 5."))
      }
    }
  }, ignoreInit = TRUE)
  
  output$mensaje_login <- renderUI({
    msg <- mensaje_login()
    if (is.null(msg)) return(NULL)
    
    # Los errores normales se ocultan visualmente después de 1 segundo.
    # Los avisos de bloqueo se mantienen para que el usuario pueda leerlos.
    es_bloqueo <- grepl("bloque", msg, ignore.case = TRUE)
    clase_mensaje <- if (es_bloqueo) {
      "alert alert-danger nexa-login-alert nexa-login-alert-persistent"
    } else {
      "alert alert-danger nexa-login-alert"
    }
    
    div(class = clase_mensaje, role = "alert", msg)
  })
  
  observeEvent(input$btn_cambiar_clave, {
    req(usuario_activo())
    activo <- usuario_activo()
    actual <- if (is.null(input$clave_actual_cuenta)) "" else input$clave_actual_cuenta
    nueva <- if (is.null(input$clave_nueva_cuenta)) "" else input$clave_nueva_cuenta
    confirmar <- if (is.null(input$clave_confirmar_cuenta)) "" else input$clave_confirmar_cuenta
    fila <- which(usuarios()$usuario == activo$usuario)
    if (length(fila) != 1 || !tryCatch(sodium::password_verify(usuarios()$hash_clave[fila], actual), error = function(e) FALSE)) {
      showNotification("La contraseña actual no es correcta.", type = "error")
      return()
    }
    if (nchar(nueva, type = "chars") < 10 || !grepl("[A-Z]", nueva) || !grepl("[a-z]", nueva) || !grepl("[0-9]", nueva)) {
      showNotification("La nueva contraseña debe tener 10 caracteres como mínimo, con mayúscula, minúscula y número.", type = "warning", duration = 8)
      return()
    }
    if (!identical(nueva, confirmar)) {
      showNotification("La confirmación no coincide con la nueva contraseña.", type = "error")
      return()
    }
    estado_anterior <- estado_actual()
    u <- usuarios()
    u$hash_clave[fila] <- as.character(sodium::password_store(nueva))
    usuarios(u)
    registrar_evento("Cambio de contraseña", "El usuario actualizó su contraseña")
    if (!guardar_datos()) {
      asignar_estado_compartido(estado_anterior)
      return()
    }
    showNotification("Tu contraseña se actualizó correctamente.", type = "message", duration = 7)
  }, ignoreInit = TRUE)
  
  observeEvent(input$btn_cerrar_sesion, {
    req(usuario_activo())
    activo <- usuario_activo()
    registrar_evento("Cierre de sesión", "El usuario cerró su sesión", activo$usuario, activo$rol)
    guardar_datos()
    usuario_activo(NULL)
    pagina_actual("inicio")
    mensaje_login(NULL)
  }, ignoreInit = TRUE)
  
  # Reinicio seguro: solo Dirección, con contraseña y frase de confirmación.
  # Se respalda el estado completo antes de restablecer los datos académicos.
  observeEvent(input$btn_reiniciar_sistema, {
    req(es_director())
    activo <- usuario_activo()
    frase <- toupper(trimws(if (is.null(input$confirmacion_reinicio)) "" else input$confirmacion_reinicio))
    clave <- if (is.null(input$clave_reinicio)) "" else input$clave_reinicio
    
    if (!nzchar(clave) || !identical(frase, "REINICIAR NEXA")) {
      showNotification("Escribe REINICIAR NEXA e ingresa la contraseña del director.", type = "error")
      return()
    }
    fila_director <- which(usuarios()$usuario == activo$usuario)
    clave_valida <- length(fila_director) == 1 &&
      tryCatch(sodium::password_verify(usuarios()$hash_clave[fila_director], clave), error = function(e) FALSE)
    if (!isTRUE(clave_valida)) {
      showNotification("La contraseña del director es incorrecta. No se realizó ningún cambio.", type = "error", duration = 10)
      return()
    }
    
    estado_anterior <- estado_actual()
    # Reinicio compatible con SQL: conserva usuarios, hashes, docentes,
    # estudiantes, cursos y catálogos maestros. Restablece solo los datos
    # operativos que pertenecen al trabajo académico.
    nuevo_estado <- estado_anterior
    nuevo_estado$version <- "3.6"
    
    nuevo_estado$planificacion <- expand.grid(
      curso = nuevo_estado$cursos$curso,
      unidad = unidades_academicas$unidad,
      stringsAsFactors = FALSE
    )
    nuevo_estado$planificacion$titulo <- nuevo_estado$planificacion$unidad
    nuevo_estado$planificacion$proposito <- ""
    nuevo_estado$planificacion$descripcion <- ""
    
    nuevo_estado$calificaciones <- data.frame(
      curso = character(), competencia = character(),
      estudiante_usuario = character(), unidad = character(),
      calificacion = character(), docente_usuario = character(),
      fecha_hora = character(), stringsAsFactors = FALSE
    )
    nuevo_estado$cierres <- data.frame(
      curso = character(), unidad = character(), cerrada = logical(),
      fecha_hora = character(), usuario = character(),
      stringsAsFactors = FALSE
    )
    nuevo_estado$observaciones <- data.frame(
      curso = character(), estudiante_usuario = character(),
      unidad = character(), observacion = character(),
      docente_usuario = character(), fecha_hora = character(),
      stringsAsFactors = FALSE
    )
    nuevo_estado$historial <- data.frame(
      fecha_hora = character(), usuario = character(), rol = character(),
      accion = character(), detalle = character(),
      stringsAsFactors = FALSE
    )
    archivo_respaldo <- tryCatch(crear_copia_seguridad_estado(estado_anterior, "antes_de_reinicio"), error = function(e) e)
    if (inherits(archivo_respaldo, "error")) {
      showNotification(paste("No se pudo crear el respaldo. NEXA no fue reiniciado:", conditionMessage(archivo_respaldo)), type = "error", duration = 12)
      return()
    }
    
    asignar_estado_compartido(nuevo_estado)
    fila_nuevo_director <- match(activo$usuario, nuevo_estado$usuarios$usuario)
    if (!is.na(fila_nuevo_director)) {
      usuario_activo(list(
        usuario = nuevo_estado$usuarios$usuario[fila_nuevo_director],
        nombre = nuevo_estado$usuarios$nombre[fila_nuevo_director],
        rol = nuevo_estado$usuarios$rol[fila_nuevo_director]
      ))
    }
    registrar_evento("Reinicio del sistema", paste("Datos académicos restablecidos. Respaldo:", basename(archivo_respaldo)))
    if (!guardar_datos()) {
      asignar_estado_compartido(estado_anterior)
      usuario_activo(activo)
      showNotification("El guardado del reinicio falló. Se restauró el estado que estaba en memoria.", type = "error", duration = 12)
      return()
    }
    updateTextInput(session, "confirmacion_reinicio", value = "")
    updateTextInput(session, "clave_reinicio", value = "")
    pagina_actual("mantenimiento")
    showNotification(paste("NEXA 3.6 fue reiniciado. Copia conservada en:", basename(archivo_respaldo)), type = "message", duration = 12)
  }, ignoreInit = TRUE)
  
  # Restauración controlada de una copia NEXA (.rds).
  observeEvent(input$preparar_restauracion, {
    req(es_director())
    if (is.null(input$archivo_respaldo) || !file.exists(input$archivo_respaldo$datapath)) {
      showNotification("Selecciona primero un archivo de respaldo NEXA (.rds).", type = "warning")
      return()
    }
    inicial <- tryCatch(estado_actual(), error = function(e) e)
    if (inherits(inicial, "error")) {
      showNotification(conditionMessage(inicial), type = "error", duration = 10)
      return()
    }
    candidato <- tryCatch({
      objeto <- readRDS(input$archivo_respaldo$datapath)
      normalizar_estado(objeto, inicial)
    }, error = function(e) e)
    if (inherits(candidato, "error")) {
      showNotification(paste("El archivo no es un respaldo compatible:", conditionMessage(candidato)), type = "error", duration = 12)
      return()
    }
    # La restauración afecta datos académicos, no el padrón maestro ni
    # las credenciales vigentes que ya están en SQL Server.
    candidato$usuarios <- inicial$usuarios
    candidato$docentes <- inicial$docentes
    candidato$estudiantes <- inicial$estudiantes
    candidato$cursos <- inicial$cursos
    respaldo_pendiente(candidato)
    showModal(modalDialog(
      title = "Confirmar restauración de respaldo",
      easyClose = FALSE,
      p("La restauración reemplazará las calificaciones, planificaciones, cierres e historial por los incluidos en el archivo seleccionado."),
      p("NEXA conservará primero una copia de seguridad del estado actual y mantendrá las contraseñas vigentes."),
      passwordInput("clave_restauracion", "Contraseña del director"),
      textInput("confirmacion_restauracion", "Escribe RESTAURAR NEXA para confirmar", placeholder = "RESTAURAR NEXA"),
      footer = tagList(modalButton("Cancelar"), actionButton("btn_confirmar_restauracion", "Restaurar datos", icon = icon("rotate-left"), class = "btn-danger"))
    ))
  }, ignoreInit = TRUE)
  
  observeEvent(input$btn_confirmar_restauracion, {
    req(es_director(), respaldo_pendiente())
    activo <- usuario_activo()
    frase <- toupper(trimws(if (is.null(input$confirmacion_restauracion)) "" else input$confirmacion_restauracion))
    clave <- if (is.null(input$clave_restauracion)) "" else input$clave_restauracion
    fila <- which(usuarios()$usuario == activo$usuario)
    valida <- length(fila) == 1 && tryCatch(sodium::password_verify(usuarios()$hash_clave[fila], clave), error = function(e) FALSE)
    if (!identical(frase, "RESTAURAR NEXA") || !isTRUE(valida)) {
      showNotification("La contraseña o la frase de confirmación no son correctas.", type = "error")
      return()
    }
    estado_anterior <- estado_actual()
    respaldo <- tryCatch(crear_copia_seguridad_estado(estado_anterior, "antes_de_restaurar"), error = function(e) e)
    if (inherits(respaldo, "error")) {
      showNotification(paste("No se pudo crear el respaldo preventivo:", conditionMessage(respaldo)), type = "error", duration = 12)
      return()
    }
    restaurado <- respaldo_pendiente()
    asignar_estado_compartido(restaurado)
    registrar_evento("Restauración de respaldo", paste("Se restauró una copia. Respaldo previo:", basename(respaldo)))
    if (!guardar_datos()) {
      asignar_estado_compartido(estado_anterior)
      showNotification("No se completó la restauración. Se mantuvo el estado anterior en memoria.", type = "error", duration = 12)
      return()
    }
    respaldo_pendiente(NULL)
    removeModal()
    pagina_actual("respaldos")
    showNotification("Respaldo restaurado correctamente. Las contraseñas vigentes se conservaron.", type = "message", duration = 10)
  }, ignoreInit = TRUE)
  
  observeEvent(input$btn_mi_cuenta, {
    req(usuario_activo())
    pagina_actual("cuenta")
  }, ignoreInit = TRUE)
  
  # 6.2 Navegacion --------------------------------------------
  nav_map <- c(
    nav_dir_inicio = "inicio", nav_dir_docentes = "docentes", nav_dir_estudiantes = "estudiantes",
    nav_dir_areas = "areas", nav_dir_reportes = "reportes",
    nav_dir_historial = "historial", nav_dir_respaldos = "respaldos", nav_dir_control = "control",
    nav_dir_mantenimiento = "mantenimiento",
    nav_doc_inicio = "inicio", nav_doc_area = "area", nav_doc_plan = "planificacion",
    nav_doc_notas = "calificaciones", nav_doc_reportes = "reportes", nav_doc_evolucion = "evolucion",
    nav_est_inicio = "inicio", nav_est_notas = "notas", nav_est_boleta = "boleta"
  )
  for (id in names(nav_map)) {
    local({
      id_local <- id
      pagina_local <- unname(nav_map[[id]])
      observeEvent(input[[id_local]], {
        req(usuario_activo())
        pagina_actual(pagina_local)
      }, ignoreInit = TRUE)
    })
  }
  
  output$nombre_usuario <- renderText({ req(usuario_activo()); usuario_activo()$nombre })
  output$rol_usuario <- renderText({
    req(usuario_activo())
    switch(usuario_activo()$rol, DIRECTOR = "Dirección", DOCENTE = "Docente", ESTUDIANTE = "Estudiante")
  })
  
  # 6.3 MENU PRINCIPAL -----------------------------------------
  # Se separa el menu del contenedor principal para evitar que
  # cada clic de navegacion reconstruya toda la pantalla. Esto
  # mantiene activo el uiOutput de contenido_pagina en Shiny.
  output$menu_principal <- renderUI({
    activo <- usuario_activo()
    req(activo)
    
    if (identical(activo$rol, "DIRECTOR")) {
      tagList(
        div(class = "nexa-menu-label", "Panel de dirección"),
        nav_btn("nav_dir_inicio", "Vista general", "chart-pie", "inicio"),
        nav_btn("nav_dir_docentes", "Docentes", "users", "docentes"),
        nav_btn("nav_dir_estudiantes", "Estudiantes", "graduation-cap", "estudiantes"),
        nav_btn("nav_dir_areas", "Áreas y competencias", "book-open", "areas"),
        nav_btn("nav_dir_reportes", "Reportes académicos", "file-chart-column", "reportes"),
        nav_btn("nav_dir_control", "Control de unidades", "lock", "control"),
        nav_btn("nav_dir_historial", "Historial", "clock-rotate-left", "historial"),
        nav_btn("nav_dir_respaldos", "Copias de seguridad", "database", "respaldos"),
        nav_btn("nav_dir_mantenimiento", "Mantenimiento del sistema", "rotate", "mantenimiento")
      )
    } else if (identical(activo$rol, "DOCENTE")) {
      tagList(
        div(class = "nexa-menu-label", "Espacio docente"),
        nav_btn("nav_doc_inicio", "Mi resumen", "chart-pie", "inicio"),
        nav_btn("nav_doc_area", "Mi área curricular", "book-open", "area"),
        nav_btn("nav_doc_plan", "Planificación", "calendar-days", "planificacion"),
        nav_btn("nav_doc_notas", "Registrar calificaciones", "clipboard-check", "calificaciones"),
        nav_btn("nav_doc_reportes", "Reportes del área", "file-chart-column", "reportes"),
        nav_btn("nav_doc_evolucion", "Evolución", "chart-line", "evolucion")
      )
    } else {
      tagList(
        div(class = "nexa-menu-label", "Mi espacio"),
        nav_btn("nav_est_inicio", "Mi resumen", "layout-dashboard", "inicio"),
        nav_btn("nav_est_notas", "Mis calificaciones", "graduation-cap", "notas"),
        nav_btn("nav_est_boleta", "Mi boleta", "file-pdf", "boleta")
      )
    }
  })
  
  # 6.4 ESTRUCTURA PRINCIPAL -----------------------------------
  # Este contenedor solo se reconstruye al iniciar/cerrar sesion.
  # La navegacion y el contenido se actualizan por separado.
  output$vista_principal <- renderUI({
    activo <- usuario_activo()
    if (is.null(activo)) {
      return(div(class = "nexa-login-wrap",
                 div(class = "nexa-login-card",
                     div(class = "nexa-login-brand-panel",
                         tags$img(src = "escudo_gabino.png", class = "nexa-login-crest",
                                  alt = "Escudo de la I.E. Gabino Chacaltana Hernández"),
                         div(class = "nexa-login-school-kicker", "Institución educativa"),
                         h2(class = "nexa-login-school-title", "Gabino Chacaltana Hernández"),
                         p(class = "nexa-login-school-location", "Pueblo Nuevo · Ica"),
                         div(class = "nexa-login-brand-line"),
                         p(class = "nexa-login-brand-caption",
                           "Una comunidad educativa comprometida con la formación, el aprendizaje y el desarrollo de sus estudiantes.")
                     ),
                     div(class = "nexa-login-form-panel",
                         div(class = "nexa-login-kicker", "Plataforma institucional"),
                         h1(class = "nexa-login-title", "NEXA 3.6"),
                         p(class = "nexa-login-subtitle", "GESTIÓN ACADÉMICA"),
                         div(class = "nexa-login-lead", "Bienvenido al portal académico"),
                         div(class = "nexa-login-caption", "Ingresa con tus credenciales institucionales para acceder a tus funciones."),
                         div(class = "nexa-login-form",
                             textInput("usuario", "Usuario", placeholder = "Ingrese su usuario"),
                             passwordInput("clave", "Contraseña", placeholder = "Ingrese su contraseña"),
                             actionButton("btn_ingresar", "Ingresar a NEXA", icon = icon("right-to-bracket"), class = "btn-nexa-login"),
                             div(class = "nexa-login-keyboard-hint",
                                 tags$kbd("↓"), " Contraseña · ",
                                 tags$kbd("↑"), " Usuario · ",
                                 tags$kbd("Enter"), " Ingresar")
                         ),
                         uiOutput("mensaje_login"),
                         div(class = "nexa-login-security", icon("shield-halved"),
                             "Acceso institucional protegido. Las credenciales se entregan por separado."),
                         div(class = "nexa-login-footer", "I.E. Gabino Chacaltana Hernández · Año escolar 2026")
                     )
                 )
      ))
    }
    
    pie <- switch(activo$rol,
                  DIRECTOR = "MÓDULO DE DIRECCIÓN",
                  DOCENTE = "MÓDULO DOCENTE",
                  ESTUDIANTE = "PORTAL DEL ESTUDIANTE",
                  "NEXA 3.6"
    )
    
    div(class = "nexa-shell",
        div(class = "nexa-sidebar",
            div(class = "nexa-sidebar-brand",
                tags$img(src = "escudo_gabino.png", class = "nexa-sidebar-crest",
                         alt = "Escudo institucional"),
                div(div(class = "nexa-brand-name", "NEXA"),
                    div(class = "nexa-brand-caption", "Gestión académica · I.E. Gabino Chacaltana"))
            ),
            uiOutput("menu_principal"),
            div(class = "nexa-sidebar-footer", strong(pie), br(),
                "I.E. Gabino Chacaltana Hernández", br(), "Pueblo Nuevo · Ica", br(), "NEXA 3.6")
        ),
        div(class = "nexa-main",
            div(class = "nexa-topbar",
                div(class = "nexa-topbar-brand",
                    tags$img(src = "escudo_gabino.png", class = "nexa-topbar-crest",
                             alt = "Escudo institucional"),
                    div(div(class = "nexa-topbar-institution", "I.E. Gabino Chacaltana Hernández"),
                        div(class = "nexa-topbar-subtitle", "NEXA 3.6 · Gestión académica | Pueblo Nuevo, Ica · Año escolar 2026"))),
                div(class = "nexa-user-area",
                    div(class = "nexa-user-chip", div(class = "nexa-user-avatar", icon("user")),
                        div(span(class = "nexa-user-label", textOutput("nombre_usuario", inline = TRUE)),
                            span(class = "nexa-session-label", textOutput("rol_usuario", inline = TRUE)))),
                    actionButton("btn_mi_cuenta", "Mi cuenta", icon = icon("key"), class = "btn-outline-secondary"),
                    actionButton("btn_cerrar_sesion", "Salir", icon = icon("right-from-bracket"), class = "btn-outline-secondary")
                )
            ),
            div(class = "nexa-content", uiOutput("contenido_pagina"))
        )
    )
  })
  
  # 7. PAGINAS DEL DIRECTOR ------------------------------------
  output$contenido_pagina <- renderUI({
    activo <- usuario_activo()
    req(activo)
    pagina <- pagina_actual()
    
    if (identical(pagina, "cuenta")) {
      return(tagList(
        h2(class = "nexa-page-heading", "Seguridad de mi cuenta"),
        p(class = "nexa-page-subtitle", "Actualiza tu contraseña personal. El cambio se guarda de forma protegida en el archivo local de NEXA."),
        div(class = "nexa-card",
            div(class = "nexa-card-title", "Cambiar contraseña"),
            passwordInput("clave_actual_cuenta", "Contraseña actual", placeholder = "Ingresa tu contraseña actual"),
            passwordInput("clave_nueva_cuenta", "Nueva contraseña", placeholder = "Mínimo 10 caracteres"),
            passwordInput("clave_confirmar_cuenta", "Confirmar nueva contraseña", placeholder = "Repite la nueva contraseña"),
            div(class = "nexa-note", icon("shield-check"), "Usa al menos 10 caracteres e incluye una mayúscula, una minúscula y un número."),
            actionButton("btn_cambiar_clave", "Actualizar contraseña", icon = icon("key"), class = "btn-primary")
        )
      ))
    }
    
    if (identical(activo$rol, "DIRECTOR")) {
      switch(pagina,
             inicio = tagList(
               div(class = "nexa-hero", div(class = "nexa-hero-eyebrow", "PANEL INSTITUCIONAL | NEXA 3.6"),
                   h2(paste("Bienvenido/a,", activo$nombre)),
                   p("Supervisa las áreas curriculares, el equipo docente y el avance de las calificaciones.")),
               fluidRow(
                 column(3, div(class = "nexa-metric", div(class = "nexa-metric-icon", icon("users")), div(div(class = "nexa-metric-label", "Docentes"), div(class = "nexa-metric-value", textOutput("kpi_docentes", inline = TRUE)), div(class = "nexa-metric-foot", "Uno por área curricular")))),
                 column(3, div(class = "nexa-metric", div(class = "nexa-metric-icon", icon("graduation-cap")), div(div(class = "nexa-metric-label", "Estudiantes"), div(class = "nexa-metric-value", textOutput("kpi_estudiantes", inline = TRUE)), div(class = "nexa-metric-foot", "Muestra de demostración")))),
                 column(3, div(class = "nexa-metric", div(class = "nexa-metric-icon", icon("book-open")), div(div(class = "nexa-metric-label", "Áreas"), div(class = "nexa-metric-value", textOutput("kpi_areas", inline = TRUE)), div(class = "nexa-metric-foot", "Currículo Nacional")))),
                 column(3, div(class = "nexa-metric", div(class = "nexa-metric-icon", icon("clipboard-check")), div(div(class = "nexa-metric-label", "Registros"), div(class = "nexa-metric-value", textOutput("kpi_notas", inline = TRUE)), div(class = "nexa-metric-foot", "Competencia por unidad"))))
               ),
               fluidRow(
                 column(6, div(class = "nexa-card", div(class = "nexa-card-title", "Distribución de niveles de logro"), div(class = "nexa-card-subtitle", "Registros acumulados AD, A, B y C"), plotOutput("grafico_niveles_director", height = "250px"))),
                 column(6, div(class = "nexa-card", div(class = "nexa-card-title", "Avance por unidad"), div(class = "nexa-card-subtitle", "Calificaciones registradas en las ocho unidades"), plotOutput("grafico_unidades_director", height = "250px")))
               ),
               div(class = "nexa-card", div(class = "nexa-card-title", "Seguimiento de las áreas curriculares"), div(class = "nexa-card-subtitle", "Registros ingresados y pendientes considerando estudiantes, competencias y unidades"), div(class = "table-wrap", tableOutput("tabla_resumen_director"))),
               div(class = "nexa-card",
                   div(class = "nexa-card-title", "Seguimiento académico por bimestre"),
                   div(class = "nexa-card-subtitle", "Consulta el avance de cada área y detecta pendientes del periodo seleccionado."),
                   selectInput("director_bimestre_seguimiento", "Bimestre que deseas revisar",
                               choices = bimestres, selected = bimestres[1]),
                   div(class = "table-wrap", tableOutput("tabla_avance_bimestre_director")),
                   uiOutput("alertas_academicas_director")
               )
             ),
             docentes = tagList(
               h2(class = "nexa-page-heading", "Equipo docente"), p(class = "nexa-page-subtitle", "Diez docentes de demostración, cada uno vinculado a su área curricular desde la configuración inicial."),
               div(class = "nexa-card", div(class = "nexa-card-title", "Docentes y áreas que enseñan"), div(class = "table-wrap", tableOutput("tabla_docentes")))
             ),
             estudiantes = tagList(
               h2(class = "nexa-page-heading", "Estudiantes"), p(class = "nexa-page-subtitle", "Relación de los tres estudiantes utilizados para demostrar el funcionamiento de NEXA."),
               div(class = "nexa-card", div(class = "nexa-card-title", "Matrícula de demostración"), div(class = "table-wrap", tableOutput("tabla_estudiantes")))
             ),
             areas = tagList(
               h2(class = "nexa-page-heading", "Áreas y competencias"), p(class = "nexa-page-subtitle", "Catálogo de las 26 competencias específicas distribuidas en las diez áreas curriculares."),
               div(class = "nexa-card", selectInput("director_area_comp", "Seleccionar área curricular", choices = areas_curriculares),
                   uiOutput("resumen_competencias_director"))
             ),
             reportes = tagList(
               h2(class = "nexa-page-heading", "Reportes académicos"), p(class = "nexa-page-subtitle", "Consulta resultados por estudiante, área curricular y bimestre."),
               div(class = "nexa-card", fluidRow(column(4, selectInput("reporte_estudiante", "Estudiante", choices = setNames(estudiantes()$usuario, estudiantes()$nombre))), column(4, selectInput("reporte_area", "Área curricular", choices = c("Todas las áreas" = "", areas_curriculares))), column(4, selectInput("reporte_bimestre", "Bimestre", choices = c("Todos los bimestres" = "", bimestres)))),
                   div(class = "table-wrap", tableOutput("tabla_reporte_director")), br(),
                   downloadButton("descargar_reporte_director_pdf", "Descargar PDF", icon = icon("file-pdf"), class = "btn-primary"), " ",
                   downloadButton("descargar_reporte_director", "Descargar CSV", class = "btn-outline-primary"), " ",
                   downloadButton("descargar_reporte_director_html", "Reporte imprimible (HTML)", class = "btn-outline-secondary"))
             ),
             control = tagList(
               h2(class = "nexa-page-heading", "Control de unidades"), p(class = "nexa-page-subtitle", "Dirección puede cerrar una unidad para evitar modificaciones posteriores y reabrirla cuando sea necesario."),
               div(class = "nexa-card", fluidRow(column(6, selectInput("control_curso", "Área curricular", choices = areas_curriculares)), column(6, selectInput("control_unidad", "Unidad", choices = unidades_academicas$unidad))),
                   uiOutput("estado_cierre"), fluidRow(column(6, actionButton("btn_cerrar_unidad", "Cerrar unidad", icon = icon("lock"), class = "btn-primary w-100")), column(6, actionButton("btn_reabrir_unidad", "Reabrir unidad", icon = icon("lock-open"), class = "btn-outline-primary w-100")))
               )
             ),
             historial = tagList(
               h2(class = "nexa-page-heading", "Historial de actividad"), p(class = "nexa-page-subtitle", "Registro de accesos y operaciones académicas."),
               div(class = "nexa-card", div(class = "table-wrap", tableOutput("tabla_historial")))
             ),
             respaldos = tagList(
               h2(class = "nexa-page-heading", "Copias de seguridad"),
               p(class = "nexa-page-subtitle", "Descarga, consulta o restaura copias de los datos académicos de NEXA."),
               div(class = "nexa-warning", icon("circle-info"), "El almacenamiento RDS se comparte entre usuarios conectados a una misma instancia de NEXA. No abras dos instancias independientes de RStudio usando simultáneamente la misma carpeta de datos."),
               div(class = "nexa-card", div(class = "nexa-card-title", "Crear respaldo completo"),
                   p("Incluye cuentas, docentes, estudiantes, cursos, planificación, calificaciones, observaciones, cierres e historial."),
                   downloadButton("descargar_respaldo", "Descargar respaldo NEXA 3.6", icon = icon("download"), class = "btn-primary")),
               div(class = "nexa-card", div(class = "nexa-card-title", "Restaurar una copia"),
                   p("Selecciona un archivo RDS generado por NEXA. Antes de restaurar, se guardará automáticamente una copia del estado actual."),
                   fileInput("archivo_respaldo", "Archivo de respaldo (.rds)", accept = c(".rds")),
                   actionButton("preparar_restauracion", "Validar y preparar restauración", icon = icon("shield-check"), class = "btn-outline-primary")),
               div(class = "nexa-card", div(class = "nexa-card-title", "Copias locales disponibles"),
                   div(class = "table-wrap", tableOutput("tabla_respaldos_locales")))
             ),
             mantenimiento = tagList(
               h2(class = "nexa-page-heading", "Mantenimiento del sistema"),
               p(class = "nexa-page-subtitle", "Restablece los datos académicos de demostración cuando necesites comenzar un nuevo periodo de pruebas."),
               div(class = "nexa-warning", icon("triangle-exclamation"),
                   strong(" Atención: "),
                   "El reinicio elimina las calificaciones, planificaciones, cierres de unidades y el historial actual. Las cuentas, los docentes, los estudiantes y el catálogo curricular se vuelven a cargar desde usuarios_iniciales.csv. Cada docente conserva el curso definido en ese archivo."),
               div(class = "nexa-card",
                   div(class = "nexa-card-title", "Reiniciar NEXA 3.6"),
                   p("Antes de reiniciar, el sistema creará automáticamente una copia de seguridad completa de los datos actuales."),
                   passwordInput("clave_reinicio", "Contraseña del director", placeholder = "Ingrese su contraseña para autorizar el reinicio"),
                   textInput("confirmacion_reinicio", "Escriba REINICIAR NEXA para confirmar", placeholder = "REINICIAR NEXA"),
                   actionButton("btn_reiniciar_sistema", "Reiniciar sistema", icon = icon("rotate"), class = "btn-danger")
               ),
               div(class = "nexa-note", icon("shield-halved"),
                   "Esta operación solo está disponible para Dirección. El sistema no realizará el reinicio si la contraseña o la frase de confirmación no son correctas.")
             ),
             div(class = "nexa-note", "Selecciona una sección del menú de Dirección.")
      )
    } else if (identical(activo$rol, "DOCENTE")) {
      mis_cursos <- cursos()[cursos()$docente_usuario == activo$usuario, , drop = FALSE]
      mi_area <- if (nrow(mis_cursos) > 0) mis_cursos$curso[1] else ""
      n_comp <- sum(competencias_catalogo$area == mi_area)
      switch(pagina,
             inicio = tagList(
               div(class = "nexa-hero", div(class = "nexa-hero-eyebrow", "ESPACIO DOCENTE | NEXA 3.6"), h2(paste("Bienvenido/a,", activo$nombre)), p(if (nzchar(mi_area)) paste("Área a cargo:", mi_area) else "Tu cuenta no tiene un área configurada. Revisa usuarios_iniciales.csv.")),
               div(class = "nexa-card",
                   fluidRow(
                     column(5, selectInput("doc_unidad_resumen", "Consultar pendientes de la unidad",
                                           choices = setNames(unidades_academicas$unidad,
                                                              paste(unidades_academicas$bimestre, "·", unidades_academicas$unidad)),
                                           selected = unidades_academicas$unidad[1])),
                     column(7, div(class = "nexa-note",
                                   "El indicador de pendientes muestra únicamente las notas faltantes de la unidad seleccionada, no el acumulado de las ocho unidades."))
                   )
               ),
               fluidRow(
                 column(4, div(class = "nexa-metric", div(class = "nexa-metric-icon", icon("book-open")), div(div(class = "nexa-metric-label", "Área que enseña"), div(class = "nexa-metric-value", textOutput("kpi_area_docente", inline = TRUE)), div(class = "nexa-metric-foot", "Responsabilidad curricular")))),
                 column(4, div(class = "nexa-metric", div(class = "nexa-metric-icon", icon("clipboard-check")), div(div(class = "nexa-metric-label", "Calificaciones"), div(class = "nexa-metric-value", textOutput("kpi_notas_docente", inline = TRUE)), div(class = "nexa-metric-foot", "Registros ingresados")))),
                 column(4, div(class = "nexa-metric", div(class = "nexa-metric-icon", icon("hourglass-half")), div(div(class = "nexa-metric-label", "Pendientes en la unidad"), div(class = "nexa-metric-value", textOutput("kpi_pendientes_docente", inline = TRUE)), div(class = "nexa-metric-foot", textOutput("kpi_pendientes_detalle_docente", inline = TRUE)))))
               ),
               div(class = "nexa-card", div(class = "nexa-card-title", "Mi área curricular"), p(if (nzchar(mi_area)) mi_area else "Sin área definida"), p(class = "small-note", paste("Competencias del área:", n_comp, "| Estudiantes:", nrow(estudiantes()), "| Unidades:", nrow(unidades_academicas))))
             ),
             area = tagList(
               h2(class = "nexa-page-heading", "Mi área curricular"), p(class = "nexa-page-subtitle", "Consulta las competencias específicas del área que enseñas."),
               div(class = "nexa-card", uiOutput("competencias_docente"))
             ),
             planificacion = tagList(
               h2(class = "nexa-page-heading", "Planificación por unidad"), p(class = "nexa-page-subtitle", "Completa el título, propósito y descripción de cada una de las ocho unidades de tu área."),
               div(class = "nexa-card", fluidRow(column(6, selectInput("doc_plan_unidad", "Unidad", choices = setNames(unidades_academicas$unidad, paste(unidades_academicas$bimestre, "·", unidades_academicas$unidad)))), column(6, uiOutput("doc_plan_estado"))),
                   uiOutput("editor_planificacion_docente"), actionButton("btn_guardar_plan_docente", "Guardar planificación", icon = icon("floppy-disk"), class = "btn-primary")),
               div(class = "nexa-card", div(class = "nexa-card-title", "Planificación registrada"), div(class = "table-wrap", tableOutput("tabla_plan_docente")))
             ),
             calificaciones = tagList(
               h2(class = "nexa-page-heading", "Registro de calificaciones"), p(class = "nexa-page-subtitle", "Registra el nivel AD, A, B o C para cada competencia, estudiante y unidad."),
               if (nrow(mis_cursos) == 0) {
                 div(class = "nexa-warning", "Tu cuenta no tiene un área curricular configurada. Revisa el archivo usuarios_iniciales.csv.")
               } else {
                 tagList(
                   div(class = "nexa-card", fluidRow(column(6, uiOutput("doc_curso_ui")), column(6, selectInput("doc_unidad", "Unidad de aprendizaje", choices = setNames(unidades_academicas$unidad, paste(unidades_academicas$bimestre, "·", unidades_academicas$unidad))))),
                       div(class = "nexa-note", strong("Escala de logro: "), "AD = Logro destacado · A = Logro esperado · B = En proceso · C = En inicio"),
                       uiOutput("estado_unidad_docente"), uiOutput("formulario_notas_docente"),
                       uiOutput("formulario_observaciones_docente"),
                       actionButton("btn_guardar_notas", "Guardar calificaciones y observaciones", icon = icon("floppy-disk"), class = "btn-primary")),
                   div(class = "nexa-card", div(class = "nexa-card-title", "Registros guardados"), div(class = "table-wrap", tableOutput("tabla_notas_docente")))
                 )
               }
             ),
             reportes = tagList(
               h2(class = "nexa-page-heading", "Reporte de mi área"), p(class = "nexa-page-subtitle", "Consulta las calificaciones registradas por unidad y estudiante."),
               div(class = "nexa-card", selectInput("reporte_doc_unidad", "Unidad", choices = c("Todas las unidades" = "", unidades_academicas$unidad)), div(class = "table-wrap", tableOutput("tabla_reporte_docente")), br(), downloadButton("descargar_reporte_docente", "Descargar reporte PDF", icon = icon("file-pdf"), class = "btn-outline-primary"))
             ),
             evolucion = tagList(
               h2(class = "nexa-page-heading", "Evolución de aprendizaje"), p(class = "nexa-page-subtitle", "Visualiza el avance cualitativo de un estudiante en una competencia."),
               div(class = "nexa-card", fluidRow(column(4, selectInput("evolucion_estudiante_docente", "Estudiante", choices = setNames(estudiantes()$usuario, estudiantes()$nombre))), column(8, uiOutput("evolucion_competencia_docente"))),
                   p(class = "small-note", "La escala se muestra en orden cualitativo; no se convierte a una nota numérica."), plotOutput("grafico_evolucion_docente", height = "300px"))
             ),
             div(class = "nexa-note", "Selecciona una sección del menú docente.")
      )
    } else if (identical(activo$rol, "ESTUDIANTE")) {
      switch(pagina,
             inicio = tagList(
               div(class = "nexa-hero", div(class = "nexa-hero-eyebrow", "PORTAL DEL ESTUDIANTE | NEXA 3.6"), h2(paste("Hola,", activo$nombre)), p("Consulta tus calificaciones por área, competencia, unidad y bimestre.")),
               fluidRow(
                 column(4, div(class = "nexa-metric", div(class = "nexa-metric-icon", icon("book-open")), div(div(class = "nexa-metric-label", "Áreas"), div(class = "nexa-metric-value", textOutput("kpi_areas_estudiante", inline = TRUE)), div(class = "nexa-metric-foot", "Áreas curriculares")))),
                 column(4, div(class = "nexa-metric", div(class = "nexa-metric-icon", icon("clipboard-check")), div(div(class = "nexa-metric-label", "Calificaciones"), div(class = "nexa-metric-value", textOutput("kpi_notas_estudiante", inline = TRUE)), div(class = "nexa-metric-foot", "Competencias registradas")))),
                 column(4, div(class = "nexa-metric", div(class = "nexa-metric-icon", icon("hourglass-half")), div(div(class = "nexa-metric-label", "Pendientes"), div(class = "nexa-metric-value", textOutput("kpi_pendientes_estudiante", inline = TRUE)), div(class = "nexa-metric-foot", "Registros por completar"))))
               ),
               div(class = "nexa-card", div(class = "nexa-card-title", "Mis niveles de logro"), plotOutput("grafico_niveles_estudiante", height = "240px")),
               div(class = "nexa-note", "Tu cuenta solo puede consultar sus propios resultados académicos.")
             ),
             notas = tagList(
               h2(class = "nexa-page-heading", "Mis calificaciones"), p(class = "nexa-page-subtitle", "Consulta tus resultados individuales por área curricular, competencia y unidad."),
               div(class = "nexa-card", fluidRow(column(6, selectInput("filtro_area_estudiante", "Área curricular", choices = c("Todas las áreas" = "", areas_curriculares))), column(6, selectInput("filtro_bimestre_estudiante", "Bimestre", choices = c("Todos los bimestres" = "", bimestres)))),
                   div(class = "table-wrap", tableOutput("tabla_calificaciones_estudiante")))
             ),
             boleta = tagList(
               h2(class = "nexa-page-heading", "Mi boleta académica"),
               p(class = "nexa-page-subtitle", "Descarga tu boleta PDF de una sola unidad. Puedes volver a consultar cualquier unidad anterior con calificaciones registradas."),
               div(class = "nexa-card",
                   div(class = "nexa-card-title", "Boleta por unidad de aprendizaje"),
                   p("Selecciona la unidad. El documento incluirá únicamente las calificaciones de esa unidad, con su bimestre, competencia, área y docente."),
                   div(class = "row", div(class = "col-md-6", uiOutput("selector_unidad_boleta_estudiante"))),
                   uiOutput("resumen_boleta_estudiante"),
                   uiOutput("acciones_boleta_estudiante")
               ),
               div(class = "nexa-card",
                   div(class = "nexa-card-title", "Vista previa de mi boleta"),
                   div(class = "nexa-card-subtitle", "Solo aparecen las calificaciones de la unidad seleccionada."),
                   div(class = "table-wrap", tableOutput("tabla_previa_boleta_estudiante"))
               )
             ),
             div(class = "nexa-note", "Selecciona una sección del portal del estudiante.")
      )
    } else {
      div(class = "nexa-danger", "El perfil de usuario no está reconocido. Cierra sesión y verifica usuarios_iniciales.csv.")
    }
  })
  
  # 10. INDICADORES Y TABLAS DEL DIRECTOR ----------------------
  output$kpi_area_docente <- renderText({
    req(es_docente())
    areas <- mis_areas_docente()
    if (length(areas) == 0) "Sin área definida" else areas[1]
  })
  output$kpi_notas_docente <- renderText({
    req(es_docente())
    areas <- mis_areas_docente()
    if (length(areas) == 0) 0 else sum(calificaciones()$curso %in% areas)
  })
  output$kpi_pendientes_docente <- renderText({
    req(es_docente(), input$doc_unidad_resumen)
    areas <- mis_areas_docente()
    if (length(areas) == 0) return(0)
    esperado_unidad <- sum(competencias_catalogo$area %in% areas) * nrow(estudiantes())
    base <- calificaciones()
    registradas_unidad <- sum(base$curso %in% areas & base$unidad == input$doc_unidad_resumen)
    max(0, esperado_unidad - registradas_unidad)
  })
  
  output$kpi_pendientes_detalle_docente <- renderText({
    req(es_docente(), input$doc_unidad_resumen)
    paste(input$doc_unidad_resumen, "· solo esta unidad")
  })
  
  output$kpi_docentes <- renderText(nrow(docentes()))
  output$kpi_estudiantes <- renderText(nrow(estudiantes()))
  output$kpi_areas <- renderText(length(areas_curriculares))
  output$kpi_notas <- renderText(nrow(calificaciones()))
  
  output$grafico_niveles_director <- renderPlot({
    base <- calificaciones()
    conteo <- table(factor(base$calificacion, levels = escala_calificacion))
    if (sum(conteo) == 0) {
      plot.new()
      par(usr = c(0, 1, 0, 1), mar = c(0, 0, 0, 0))
      rect(0, 0, 1, 1, col = "#F8F9FA", border = NA)
      text(0.5, 0.55, "Aún no hay calificaciones registradas",
           col = "#53606C", cex = 1.05, font = 2)
      text(0.5, 0.44, "Los resultados aparecerán aquí cuando se registren notas.",
           col = "#929BA4", cex = 0.82)
      return(invisible(NULL))
    }
    par(bg = "transparent", mar = c(4.2, 4.2, 2.8, 1),
        col.axis = "#697581", col.lab = "#697581", fg = "#DDE2E6")
    barplot(conteo, col = c("#39845F", "#E7C629", "#D98A35", "#C94048"),
            border = NA, ylab = "Cantidad de registros",
            main = "Niveles de logro", las = 1,
            col.main = "#303943", cex.main = 1,
            cex.axis = 0.86, cex.names = 0.95)
  })
  
  output$grafico_unidades_director <- renderPlot({
    base <- calificaciones()
    conteo <- vapply(unidades_academicas$unidad, function(u) as.integer(sum(base$unidad == u)), integer(1))
    if (sum(conteo) == 0) {
      plot.new()
      par(usr = c(0, 1, 0, 1), mar = c(0, 0, 0, 0))
      rect(0, 0, 1, 1, col = "#F8F9FA", border = NA)
      text(0.5, 0.55, "Todavía no hay avance por unidad",
           col = "#53606C", cex = 1.05, font = 2)
      text(0.5, 0.44, "El gráfico se actualizará automáticamente con las calificaciones.",
           col = "#929BA4", cex = 0.82)
      return(invisible(NULL))
    }
    par(bg = "transparent", mar = c(4.2, 4.2, 2.8, 1),
        col.axis = "#697581", col.lab = "#697581", fg = "#DDE2E6")
    barplot(conteo, names.arg = paste0("U", 1:8),
            col = "#D8B91F", border = NA, ylab = "Registros",
            main = "Avance por unidad", las = 1,
            col.main = "#303943", cex.main = 1,
            cex.axis = 0.86, cex.names = 0.9)
  })
  
  output$tabla_resumen_director <- renderTable({
    base <- calificaciones(); d <- docentes(); e <- estudiantes(); c <- cursos()
    data.frame(
      Área = c$curso,
      Docente = d$nombre[match(c$docente_usuario, d$usuario)],
      Competencias = vapply(c$curso, function(a) as.integer(sum(competencias_catalogo$area == a)), integer(1)),
      Registradas = vapply(c$curso, function(a) as.integer(sum(base$curso == a)), integer(1)),
      Pendientes = vapply(c$curso, function(a) as.integer(max(0, sum(competencias_catalogo$area == a) * nrow(e) * nrow(unidades_academicas) - sum(base$curso == a))), integer(1)),
      check.names = FALSE
    )
  }, striped = FALSE, bordered = FALSE, hover = FALSE)
  
  output$tabla_avance_bimestre_director <- renderTable({
    req(es_director(), input$director_bimestre_seguimiento)
    unidades_bim <- unidades_academicas$unidad[unidades_academicas$bimestre == input$director_bimestre_seguimiento]
    base <- calificaciones()
    d <- docentes()
    e <- estudiantes()
    filas <- lapply(areas_curriculares, function(a) {
      comps <- competencias_catalogo$competencia[competencias_catalogo$area == a]
      esperado <- length(comps) * nrow(e) * length(unidades_bim)
      z <- base[base$curso == a & base$unidad %in% unidades_bim, , drop = FALSE]
      if (nrow(z)) z <- unique(z[, c("curso", "competencia", "estudiante_usuario", "unidad"), drop = FALSE])
      registrado <- nrow(z)
      # Mostrar cantidades y porcentaje como números enteros.
      registrado <- as.integer(registrado)
      porcentaje <- if (esperado > 0) as.integer(round(100 * registrado / esperado)) else 0L
      pendientes <- as.integer(max(0, esperado - registrado))
      docente_usuario <- cursos()$docente_usuario[match(a, cursos()$curso)]
      docente <- d$nombre[match(docente_usuario, d$usuario)]
      data.frame(
        Área = a, Docente = if (length(docente) && !is.na(docente)) docente else "Sin asignar",
        Unidades = paste(unidades_bim, collapse = " y "),
        Registradas = registrado, Pendientes = pendientes,
        `Avance (%)` = porcentaje,
        Estado = if (porcentaje >= 100) "Completo" else if (registrado > 0) "En progreso" else "Sin registros",
        check.names = FALSE, stringsAsFactors = FALSE
      )
    })
    do.call(rbind, filas)
  }, striped = FALSE, bordered = FALSE, hover = FALSE, digits = 0)
  
  output$alertas_academicas_director <- renderUI({
    req(es_director(), input$director_bimestre_seguimiento)
    z <- calificaciones()
    us <- unidades_academicas$unidad[unidades_academicas$bimestre == input$director_bimestre_seguimiento]
    pendientes <- lapply(areas_curriculares, function(a) {
      comps <- competencias_catalogo$competencia[competencias_catalogo$area == a]
      esperado <- length(comps) * nrow(estudiantes()) * length(us)
      base <- z[z$curso == a & z$unidad %in% us, , drop = FALSE]
      if (nrow(base)) base <- unique(base[, c("curso", "competencia", "estudiante_usuario", "unidad"), drop = FALSE])
      faltan <- max(0, esperado - nrow(base))
      if (faltan > 0) data.frame(area = a, faltan = faltan, stringsAsFactors = FALSE) else NULL
    })
    pendientes <- Filter(Negate(is.null), pendientes)
    if (!length(pendientes)) {
      return(div(class = "nexa-note", icon("circle-check"),
                 paste("No se detectan calificaciones pendientes para", input$director_bimestre_seguimiento, ".")))
    }
    pendientes <- do.call(rbind, pendientes)
    pendientes <- pendientes[order(pendientes$faltan, decreasing = TRUE), , drop = FALSE]
    tagList(
      div(class = "nexa-warning", icon("bell"),
          strong(paste(sum(pendientes$faltan), "registros pendientes")),
          paste("en", input$director_bimestre_seguimiento, "distribuidos en", nrow(pendientes), "áreas.")),
      lapply(seq_len(min(5, nrow(pendientes))), function(i) {
        div(class = "nexa-note",
            strong(pendientes$area[i]), paste("·", pendientes$faltan[i], "calificaciones por completar"))
      })
    )
  })
  
  output$tabla_docentes <- renderTable({
    d <- docentes()
    data.frame(
      Docente = d$nombre,
      Usuario = d$usuario,
      `Área que enseña` = d$area,
      Estado = "Docente del área (demostración)",
      check.names = FALSE
    )
  }, striped = FALSE, bordered = FALSE, hover = FALSE)
  
  output$tabla_estudiantes <- renderTable({
    e <- estudiantes()
    data.frame(Nombre = e$nombre, Usuario = e$usuario, Estado = "Cuenta de demostración")
  }, striped = FALSE, bordered = FALSE, hover = FALSE)
  
  output$resumen_competencias_director <- renderUI({
    req(input$director_area_comp)
    z <- competencias_catalogo[competencias_catalogo$area == input$director_area_comp, , drop = FALSE]
    tagList(h4(input$director_area_comp), p(class = "small-note", paste(nrow(z), "competencias específicas")),
            lapply(seq_len(nrow(z)), function(i) div(class = "competency-panel", div(class = "competency-title", paste(i, ". ", z$competencia[i])), div(class = "competency-description", z$descripcion[i])))
    )
  })
  
  # 11. PLANIFICACION DEL DOCENTE ------------------------------
  output$competencias_docente <- renderUI({
    req(es_docente())
    areas <- mis_areas_docente()
    if (length(areas) == 0) return(div(class = "nexa-warning", "Tu cuenta no tiene un área curricular configurada."))
    z <- competencias_catalogo[competencias_catalogo$area == areas[1], , drop = FALSE]
    tagList(h4(areas[1]), lapply(seq_len(nrow(z)), function(i) {
      div(class = "competency-panel", div(class = "competency-title", paste(i, ". ", z$competencia[i])), div(class = "competency-description", z$descripcion[i]))
    }))
  })
  
  output$doc_plan_estado <- renderUI({
    req(es_docente(), input$doc_plan_unidad)
    areas <- mis_areas_docente(); if (length(areas) == 0) return(NULL)
    if (unidad_cerrada(areas[1], input$doc_plan_unidad)) div(class = "nexa-warning", icon("lock"), "Unidad cerrada por Dirección.") else div(class = "nexa-note", icon("lock-open"), "Unidad abierta para planificación.")
  })
  
  output$editor_planificacion_docente <- renderUI({
    req(es_docente(), input$doc_plan_unidad)
    areas <- mis_areas_docente(); if (length(areas) == 0) return(NULL)
    p <- planificacion(); fila <- p[p$curso == areas[1] & p$unidad == input$doc_plan_unidad, , drop = FALSE]
    if (nrow(fila) == 0) return(NULL)
    tagList(
      textInput("doc_plan_titulo", "Título de la unidad", value = fila$titulo[1]),
      textAreaInput("doc_plan_proposito", "Propósito o competencia priorizada", value = fila$proposito[1], rows = 3),
      textAreaInput("doc_plan_descripcion", "Descripción de actividades o contenidos", value = fila$descripcion[1], rows = 4)
    )
  })
  
  output$tabla_plan_docente <- renderTable({
    req(es_docente()); areas <- mis_areas_docente()
    if (length(areas) == 0) return(data.frame(Mensaje = "Tu cuenta no tiene un área curricular configurada."))
    p <- planificacion()[planificacion()$curso == areas[1], , drop = FALSE]
    p <- p[match(unidades_academicas$unidad, p$unidad), , drop = FALSE]
    data.frame(Bimestre = unidades_academicas$bimestre, Unidad = p$unidad,
               Título = p$titulo, Propósito = p$proposito, check.names = FALSE)
  }, striped = FALSE, bordered = FALSE, hover = FALSE)
  
  observeEvent(input$btn_guardar_plan_docente, {
    req(es_docente(), input$doc_plan_unidad)
    areas <- mis_areas_docente(); if (length(areas) == 0) return()
    if (unidad_cerrada(areas[1], input$doc_plan_unidad)) {
      showNotification("No puedes modificar la planificación porque esta unidad está cerrada por Dirección.", type = "error", duration = 8)
      return()
    }
    titulo <- trimws(if (is.null(input$doc_plan_titulo)) "" else input$doc_plan_titulo)
    if (!nzchar(titulo)) { showNotification("Escribe el título de la unidad.", type = "error"); return() }
    p_anterior <- planificacion()
    historial_anterior <- historial()
    p <- p_anterior
    fila <- which(p$curso == areas[1] & p$unidad == input$doc_plan_unidad)
    if (length(fila) != 1) return()
    p$titulo[fila] <- titulo
    p$proposito[fila] <- if (is.null(input$doc_plan_proposito)) "" else trimws(input$doc_plan_proposito)
    p$descripcion[fila] <- if (is.null(input$doc_plan_descripcion)) "" else trimws(input$doc_plan_descripcion)
    planificacion(p); registrar_evento("Actualización de planificación", paste(areas[1], input$doc_plan_unidad))
    if (guardar_datos()) {
      showNotification("Planificación guardada correctamente.", type = "message")
    } else {
      planificacion(p_anterior)
      historial(historial_anterior)
    }
  })
  
  # 12. REGISTRO DE CALIFICACIONES POR COMPETENCIA -----------
  output$doc_curso_ui <- renderUI({
    req(es_docente()); areas <- mis_areas_docente()
    if (length(areas) == 0) return(div(class = "nexa-warning", "Tu cuenta no tiene un área curricular configurada."))
    selectInput("doc_curso", "Mi área curricular", choices = areas, selected = areas[1])
  })
  
  output$estado_unidad_docente <- renderUI({
    req(es_docente(), input$doc_curso, input$doc_unidad)
    if (!input$doc_curso %in% mis_areas_docente()) return(div(class = "nexa-danger", "No tienes permiso para calificar esta área."))
    if (unidad_cerrada(input$doc_curso, input$doc_unidad)) {
      div(class = "nexa-warning", icon("lock"), "Esta unidad está cerrada por Dirección. No puedes modificar las calificaciones.")
    } else {
      div(class = "nexa-note", icon("unlock"), paste("Unidad abierta:", input$doc_unidad, "·", input$doc_curso))
    }
  })
  
  output$formulario_notas_docente <- renderUI({
    req(es_docente(), input$doc_curso, input$doc_unidad)
    curso_sel <- input$doc_curso; unidad_sel <- input$doc_unidad
    if (!curso_sel %in% mis_areas_docente()) return(div(class = "nexa-danger", "No tienes permiso para calificar esta área."))
    if (unidad_cerrada(curso_sel, unidad_sel)) return(div(class = "nexa-warning", "La unidad está cerrada. Solicita a Dirección que la reabra."))
    comps <- competencias_catalogo[competencias_catalogo$area == curso_sel, , drop = FALSE]
    e <- estudiantes(); base <- calificaciones()
    bloques <- lapply(seq_len(nrow(comps)), function(i) {
      comp <- comps$competencia[i]
      controles <- lapply(seq_len(nrow(e)), function(j) {
        actual <- base$calificacion[base$curso == curso_sel & base$competencia == comp &
                                      base$estudiante_usuario == e$usuario[j] & base$unidad == unidad_sel]
        seleccionado <- if (length(actual) > 0) actual[1] else ""
        column(4, selectInput(id_calificacion(comp, e$usuario[j]), e$nombre[j],
                              choices = c("Seleccionar" = "", escala_calificacion),
                              selected = seleccionado, width = "100%"))
      })
      div(class = "competency-panel",
          div(class = "competency-title", paste("Competencia", i, "·", comp)),
          div(class = "competency-description", comps$descripcion[i]),
          fluidRow(controles)
      )
    })
    tagList(bloques)
  })
  
  output$formulario_observaciones_docente <- renderUI({
    req(es_docente(), input$doc_curso, input$doc_unidad)
    curso_sel <- input$doc_curso
    unidad_sel <- input$doc_unidad
    if (!curso_sel %in% mis_areas_docente()) return(NULL)
    if (unidad_cerrada(curso_sel, unidad_sel)) return(NULL)
    e <- estudiantes()
    base_obs <- observaciones()
    tagList(
      div(class = "competency-panel",
          div(class = "competency-title", "Observaciones cualitativas por estudiante"),
          div(class = "competency-description",
              "Escribe una recomendación breve para esta área y unidad. La observación aparecerá en la boleta individual del estudiante."),
          lapply(seq_len(nrow(e)), function(j) {
            actual <- base_obs$observacion[
              base_obs$curso == curso_sel &
                base_obs$estudiante_usuario == e$usuario[j] &
                base_obs$unidad == unidad_sel
            ]
            textAreaInput(
              id_observacion(e$usuario[j]),
              paste("Observación para", e$nombre[j]),
              value = if (length(actual)) actual[1] else "",
              rows = 2,
              placeholder = "Ej.: Reconoce sus avances y continúa practicando..."
            )
          })
      )
    )
  })
  
  observeEvent(input$btn_guardar_notas, {
    req(es_docente(), input$doc_curso, input$doc_unidad)
    curso_sel <- input$doc_curso
    unidad_sel <- input$doc_unidad
    usr <- usuario_activo()$usuario
    
    if (!curso_sel %in% mis_areas_docente()) {
      showNotification("No tienes permiso para calificar esta área.", type = "error")
      return()
    }
    if (unidad_cerrada(curso_sel, unidad_sel)) {
      showNotification("La unidad está cerrada por Dirección.", type = "error")
      return()
    }
    
    comps <- competencias_catalogo[competencias_catalogo$area == curso_sel, , drop = FALSE]
    e <- estudiantes()
    base_anterior <- calificaciones()
    base <- base_anterior
    obs_anterior <- observaciones()
    obs_base <- obs_anterior
    historial_anterior <- historial()
    guardadas <- 0L
    observaciones_guardadas <- 0L
    
    # Registrar altas y modificaciones reales de niveles de logro.
    for (i in seq_len(nrow(comps))) {
      comp <- comps$competencia[i]
      for (j in seq_len(nrow(e))) {
        nota <- input[[id_calificacion(comp, e$usuario[j])]]
        if (!is.null(nota) && nota %in% escala_calificacion) {
          fila <- which(base$curso == curso_sel & base$competencia == comp &
                          base$estudiante_usuario == e$usuario[j] & base$unidad == unidad_sel)
          if (length(fila) > 0) {
            anterior <- as.character(base$calificacion[fila[1]])
            if (!identical(anterior, as.character(nota))) {
              base$calificacion[fila[1]] <- nota
              base$docente_usuario[fila[1]] <- usr
              base$fecha_hora[fila[1]] <- formatear_fecha()
              registrar_evento(
                "Modificación de calificación",
                paste("Área:", curso_sel, "| Unidad:", unidad_sel,
                      "| Estudiante:", e$nombre[j], "| Competencia:", comp,
                      "| Nivel anterior:", anterior, "| Nivel nuevo:", nota)
              )
              guardadas <- guardadas + 1L
            }
          } else {
            base <- rbind(base, data.frame(
              curso = curso_sel, competencia = comp,
              estudiante_usuario = e$usuario[j], unidad = unidad_sel,
              calificacion = nota, docente_usuario = usr,
              fecha_hora = formatear_fecha(), stringsAsFactors = FALSE
            ))
            registrar_evento(
              "Registro de calificación",
              paste("Área:", curso_sel, "| Unidad:", unidad_sel,
                    "| Estudiante:", e$nombre[j], "| Competencia:", comp,
                    "| Nivel registrado:", nota)
            )
            guardadas <- guardadas + 1L
          }
        }
      }
    }
    
    # Guardar una observación por estudiante, área y unidad.
    for (j in seq_len(nrow(e))) {
      valor <- input[[id_observacion(e$usuario[j])]]
      if (is.null(valor)) next
      valor <- trimws(as.character(valor))
      fila_obs <- which(obs_base$curso == curso_sel &
                          obs_base$estudiante_usuario == e$usuario[j] &
                          obs_base$unidad == unidad_sel)
      if (length(fila_obs) > 0) {
        anterior <- as.character(obs_base$observacion[fila_obs[1]])
        if (!identical(anterior, valor)) {
          if (nzchar(valor)) {
            obs_base$observacion[fila_obs[1]] <- valor
            obs_base$docente_usuario[fila_obs[1]] <- usr
            obs_base$fecha_hora[fila_obs[1]] <- formatear_fecha()
            registrar_evento(
              "Modificación de observación",
              paste("Área:", curso_sel, "| Unidad:", unidad_sel,
                    "| Estudiante:", e$nombre[j], "| Observación actualizada")
            )
          } else {
            obs_base <- obs_base[-fila_obs[1], , drop = FALSE]
            registrar_evento(
              "Eliminación de observación",
              paste("Área:", curso_sel, "| Unidad:", unidad_sel,
                    "| Estudiante:", e$nombre[j])
            )
          }
          observaciones_guardadas <- observaciones_guardadas + 1L
        }
      } else if (nzchar(valor)) {
        obs_base <- rbind(obs_base, data.frame(
          curso = curso_sel, estudiante_usuario = e$usuario[j],
          unidad = unidad_sel, observacion = valor,
          docente_usuario = usr, fecha_hora = formatear_fecha(),
          stringsAsFactors = FALSE
        ))
        registrar_evento(
          "Registro de observación",
          paste("Área:", curso_sel, "| Unidad:", unidad_sel,
                "| Estudiante:", e$nombre[j])
        )
        observaciones_guardadas <- observaciones_guardadas + 1L
      }
    }
    
    if (guardadas == 0L && observaciones_guardadas == 0L) {
      showNotification("No hay cambios nuevos para guardar. Revisa las calificaciones y observaciones.", type = "warning")
      return()
    }
    
    calificaciones(base)
    observaciones(obs_base)
    registrar_evento(
      "Guardado de unidad",
      paste(guardadas, "calificaciones y", observaciones_guardadas,
            "observaciones |", curso_sel, "|", unidad_sel)
    )
    
    if (guardar_datos()) {
      showNotification(
        paste("Guardado correcto:", guardadas, "calificaciones y",
              observaciones_guardadas, "observaciones actualizadas."),
        type = "message", duration = 8
      )
    } else {
      calificaciones(base_anterior)
      observaciones(obs_anterior)
      historial(historial_anterior)
    }
  }, ignoreInit = TRUE)
  
  output$tabla_notas_docente <- renderTable({
    req(es_docente(), input$doc_curso)
    base <- calificaciones(); base <- base[base$curso == input$doc_curso, , drop = FALSE]
    if (nrow(base) == 0) return(data.frame(Mensaje = "Todavía no hay calificaciones registradas."))
    e <- estudiantes()
    data.frame(Estudiante = e$nombre[match(base$estudiante_usuario, e$usuario)],
               Competencia = base$competencia, Unidad = base$unidad,
               Bimestre = unidades_academicas$bimestre[match(base$unidad, unidades_academicas$unidad)],
               Calificación = base$calificacion, Fecha = base$fecha_hora,
               check.names = FALSE)
  }, striped = FALSE, bordered = FALSE, hover = FALSE)
  
  # 13. CONTROL DE CIERRE DE UNIDADES --------------------------
  output$estado_cierre <- renderUI({
    req(es_director(), input$control_curso, input$control_unidad)
    esperado <- sum(competencias_catalogo$area == input$control_curso) * nrow(estudiantes())
    base_unidad <- calificaciones()
    base_unidad <- base_unidad[base_unidad$curso == input$control_curso &
                                 base_unidad$unidad == input$control_unidad, , drop = FALSE]
    if (nrow(base_unidad)) {
      base_unidad <- unique(base_unidad[, c("competencia", "estudiante_usuario"), drop = FALSE])
    }
    registradas <- nrow(base_unidad)
    avance <- if (esperado > 0) round(100 * registradas / esperado) else 0
    if (unidad_cerrada(input$control_curso, input$control_unidad)) {
      z <- cierres()
      f <- z[z$curso == input$control_curso & z$unidad == input$control_unidad & z$cerrada, , drop = FALSE]
      div(class = "nexa-warning", icon("lock"), strong("Unidad cerrada. "),
          paste0(" Avance al cierre: ", registradas, " de ", esperado, " registros (", avance, "%). "),
          if (nrow(f) > 0) paste("Cierre registrado:", f$fecha_hora[nrow(f)], "por", f$usuario[nrow(f)])
      )
    } else {
      div(class = if (avance < 100) "nexa-warning" else "nexa-note",
          icon("lock-open"),
          paste0("Unidad abierta. Avance: ", registradas, " de ", esperado,
                 " registros (", avance, "%). Puedes cerrar cuando termines la revisión."))
    }
  })
  
  observeEvent(input$btn_cerrar_unidad, {
    req(es_director(), input$control_curso, input$control_unidad)
    z_anterior <- cierres(); historial_anterior <- historial()
    z <- z_anterior[!(z_anterior$curso == input$control_curso & z_anterior$unidad == input$control_unidad), , drop = FALSE]
    z <- rbind(z, data.frame(curso = input$control_curso, unidad = input$control_unidad,
                             cerrada = TRUE, fecha_hora = formatear_fecha(), usuario = usuario_activo()$usuario, stringsAsFactors = FALSE))
    cierres(z); registrar_evento("Cierre de unidad", paste(input$control_curso, input$control_unidad))
    if (guardar_datos()) {
      showNotification("Unidad cerrada correctamente.", type = "message")
    } else {
      cierres(z_anterior); historial(historial_anterior)
    }
  })
  
  observeEvent(input$btn_reabrir_unidad, {
    req(es_director(), input$control_curso, input$control_unidad)
    z_anterior <- cierres(); historial_anterior <- historial()
    z <- z_anterior[!(z_anterior$curso == input$control_curso & z_anterior$unidad == input$control_unidad), , drop = FALSE]
    z <- rbind(z, data.frame(curso = input$control_curso, unidad = input$control_unidad,
                             cerrada = FALSE, fecha_hora = formatear_fecha(), usuario = usuario_activo()$usuario, stringsAsFactors = FALSE))
    cierres(z); registrar_evento("Reapertura de unidad", paste(input$control_curso, input$control_unidad))
    if (guardar_datos()) {
      showNotification("Unidad reabierta correctamente.", type = "message")
    } else {
      cierres(z_anterior); historial(historial_anterior)
    }
  })
  
  # 14. REPORTES Y CONSULTAS ----------------------------------
  reporte_director <- reactive({
    req(es_director(), input$reporte_estudiante)
    base <- crear_reporte_estudiante(input$reporte_estudiante, cursos(), docentes(), calificaciones(),
                                     if (is.null(input$reporte_area)) "" else input$reporte_area,
                                     if (is.null(input$reporte_bimestre)) "" else input$reporte_bimestre)
    base
  })
  output$tabla_reporte_director <- renderTable({ reporte_director() }, striped = FALSE, bordered = FALSE, hover = FALSE)
  output$descargar_reporte_director_pdf <- downloadHandler(
    filename = function() paste0("NEXA_Reporte_Direccion_", Sys.Date(), ".pdf"),
    content = function(file) {
      req(es_director())
      area_txt <- if (!is.null(input$reporte_area) && nzchar(input$reporte_area)) input$reporte_area else "Todas las áreas"
      bim_txt <- if (!is.null(input$reporte_bimestre) && nzchar(input$reporte_bimestre)) input$reporte_bimestre else "Todos"
      est_txt <- if (!is.null(input$reporte_estudiante)) input$reporte_estudiante else "No seleccionado"
      subtitulo <- paste("Estudiante:", est_txt, "| Área:", area_txt, "| Bimestre:", bim_txt)
      crear_pdf_reporte(reporte_director(), "Reporte académico institucional", subtitulo, file)
    }
  )
  output$descargar_reporte_director <- downloadHandler(
    filename = function() paste0("NEXA_Reporte_Direccion_", Sys.Date(), ".csv"),
    content = function(file) utils::write.csv(reporte_director(), file, row.names = FALSE, fileEncoding = "UTF-8")
  )
  output$descargar_reporte_director_html <- downloadHandler(
    filename = function() paste0("NEXA_Reporte_Direccion_", Sys.Date(), ".html"),
    content = function(file) writeLines(crear_html_reporte(reporte_director(), "Reporte académico NEXA 3.6", "Consulta de Dirección"), file, useBytes = TRUE)
  )
  
  reporte_docente <- reactive({
    req(es_docente())
    areas <- mis_areas_docente(); if (length(areas) == 0) return(data.frame(Mensaje = "Tu cuenta no tiene un área curricular configurada."))
    base <- calificaciones()[calificaciones()$curso == areas[1], , drop = FALSE]
    if (!is.null(input$reporte_doc_unidad) && nzchar(input$reporte_doc_unidad)) base <- base[base$unidad == input$reporte_doc_unidad, , drop = FALSE]
    if (nrow(base) == 0) return(data.frame(Mensaje = "Todavía no hay calificaciones para esta selección."))
    e <- estudiantes()
    data.frame(Estudiante = e$nombre[match(base$estudiante_usuario, e$usuario)],
               Competencia = base$competencia, Bimestre = unidades_academicas$bimestre[match(base$unidad, unidades_academicas$unidad)],
               Unidad = base$unidad, Calificación = base$calificacion, check.names = FALSE)
  })
  output$tabla_reporte_docente <- renderTable({ reporte_docente() }, striped = FALSE, bordered = FALSE, hover = FALSE)
  output$descargar_reporte_docente <- downloadHandler(
    filename = function() paste0("NEXA_Reporte_Docente_", Sys.Date(), ".pdf"),
    content = function(file) {
      req(es_docente())
      areas <- mis_areas_docente()
      area_txt <- if (length(areas) > 0) areas[1] else "Sin área asignada"
      unidad_txt <- if (!is.null(input$reporte_doc_unidad) && nzchar(input$reporte_doc_unidad)) input$reporte_doc_unidad else "Todas las unidades"
      subtitulo <- paste("Docente:", usuario_activo()$nombre, "| Área:", area_txt, "| Unidad:", unidad_txt)
      crear_pdf_reporte(reporte_docente(), "Reporte de mi área", subtitulo, file)
    }
  )
  
  # 15. EVOLUCION CUALITATIVA ---------------------------------
  output$evolucion_competencia_docente <- renderUI({
    req(es_docente())
    areas <- mis_areas_docente(); if (length(areas) == 0) return(NULL)
    z <- competencias_catalogo[competencias_catalogo$area == areas[1], , drop = FALSE]
    selectInput("evolucion_competencia_docente_sel", "Competencia", choices = z$competencia)
  })
  
  dibujar_evolucion <- function(curso_sel, competencia_sel, estudiante_sel) {
    base <- calificaciones()
    niveles <- vapply(unidades_academicas$unidad, function(u) {
      n <- base$calificacion[base$curso == curso_sel & base$competencia == competencia_sel &
                               base$estudiante_usuario == estudiante_sel & base$unidad == u]
      if (length(n) > 0) n[1] else NA_character_
    }, character(1))
    valores <- match(niveles, c("C", "B", "A", "AD"))
    if (all(is.na(valores))) { plot.new(); text(0.5, 0.5, "No hay calificaciones para mostrar"); return(invisible(NULL)) }
    par(bg = "transparent", mar = c(4.4, 4.4, 3.1, 1),
        col.axis = "#697581", col.lab = "#697581", fg = "#DDE2E6")
    plot(seq_along(valores), valores, type = "b", pch = 21, lwd = 2.5,
         col = "#C94048", bg = "#E7C629", cex = 1.15,
         xaxt = "n", yaxt = "n", ylim = c(0.8, 4.2),
         xlab = "Unidad de aprendizaje",
         ylab = "Nivel de logro", main = paste(curso_sel, "|", estudiante_sel),
         col.main = "#303943", cex.main = 0.95)
    axis(1, at = 1:8, labels = paste0("U", 1:8), col = "#DDE2E6", col.axis = "#697581")
    axis(2, at = 1:4, labels = c("C", "B", "A", "AD"), las = 1,
         col = "#DDE2E6", col.axis = "#697581")
    grid(nx = 8, ny = 3, col = "#E9ECEF")
  }
  output$grafico_evolucion_docente <- renderPlot({
    req(es_docente(), input$evolucion_estudiante_docente, input$evolucion_competencia_docente_sel)
    areas <- mis_areas_docente(); validate(need(length(areas) > 0, "Tu cuenta no tiene un área curricular configurada."))
    dibujar_evolucion(areas[1], input$evolucion_competencia_docente_sel, input$evolucion_estudiante_docente)
  })
  
  # 16. PORTAL DEL ESTUDIANTE ---------------------------------
  output$kpi_areas_estudiante <- renderText(length(areas_curriculares))
  output$kpi_notas_estudiante <- renderText({ req(es_estudiante()); sum(calificaciones()$estudiante_usuario == usuario_activo()$usuario) })
  output$kpi_pendientes_estudiante <- renderText({
    req(es_estudiante())
    total <- nrow(competencias_catalogo) * nrow(unidades_academicas)
    max(0, total - sum(calificaciones()$estudiante_usuario == usuario_activo()$usuario))
  })
  
  output$tabla_calificaciones_estudiante <- renderTable({
    req(es_estudiante())
    crear_reporte_estudiante(usuario_activo()$usuario, cursos(), docentes(), calificaciones(),
                             if (is.null(input$filtro_area_estudiante)) "" else input$filtro_area_estudiante,
                             if (is.null(input$filtro_bimestre_estudiante)) "" else input$filtro_bimestre_estudiante)
  }, striped = FALSE, bordered = FALSE, hover = FALSE)
  
  output$grafico_niveles_estudiante <- renderPlot({
    req(es_estudiante())
    base <- calificaciones()
    base <- base[base$estudiante_usuario == usuario_activo()$usuario, , drop = FALSE]
    conteo <- table(factor(base$calificacion, levels = escala_calificacion))
    if (sum(conteo) == 0) {
      plot.new()
      par(usr = c(0, 1, 0, 1), mar = c(0, 0, 0, 0))
      rect(0, 0, 1, 1, col = "#F8F9FA", border = NA)
      text(0.5, 0.55, "Aún no tienes calificaciones registradas",
           col = "#53606C", cex = 1.05, font = 2)
      text(0.5, 0.44, "Cuando tu docente registre resultados, los verás aquí.",
           col = "#929BA4", cex = 0.82)
      return(invisible(NULL))
    }
    par(bg = "transparent", mar = c(4.2, 4.2, 2.8, 1),
        col.axis = "#697581", col.lab = "#697581", fg = "#DDE2E6")
    barplot(conteo, col = c("#39845F", "#E7C629", "#D98A35", "#C94048"),
            border = NA, ylab = "Cantidad de registros",
            main = "Mis niveles de logro", las = 1,
            col.main = "#303943", cex.main = 1,
            cex.axis = 0.86, cex.names = 0.95)
  })
  
  # Boletas por unidad: las unidades disponibles se derivan exclusivamente
  # de notas ya registradas para el estudiante que inició sesión.
  # Nunca se propone una boleta general ni unidades futuras sin notas.
  unidades_boleta_disponibles <- reactive({
    req(es_estudiante())
    z <- calificaciones()
    z <- z$unidad[z$estudiante_usuario == usuario_activo()$usuario]
    unidades_academicas$unidad[unidades_academicas$unidad %in% unique(z)]
  })
  
  output$selector_unidad_boleta_estudiante <- renderUI({
    req(es_estudiante())
    disponibles <- unidades_boleta_disponibles()
    if (!length(disponibles)) {
      return(div(class = "nexa-note", icon("circle-info"),
                 "Todavía no tienes unidades con calificaciones registradas. Cuando un docente guarde una nota, aparecerá aquí la unidad correspondiente."))
    }
    numero <- match(disponibles, unidades_academicas$unidad)
    etiquetas <- paste0(disponibles, "  ·  ", unidades_academicas$bimestre[numero])
    # La lista no depende del selector: al elegir una unidad anterior no se reconstruye el menú.
    selectInput("unidad_boleta_estudiante", "Unidad de la boleta",
                choices = stats::setNames(disponibles, etiquetas), selected = tail(disponibles, 1))
  })
  
  # Se utiliza el mismo filtro de la descarga para la vista previa.
  datos_boleta_unidad <- reactive({
    req(es_estudiante(), input$unidad_boleta_estudiante)
    unidad <- input$unidad_boleta_estudiante
    req(unidad %in% unidades_boleta_disponibles())
    crear_reporte_estudiante(usuario_activo()$usuario, cursos(), docentes(), calificaciones(),
                             filtro_unidad = unidad, observaciones = observaciones())
  })
  
  output$resumen_boleta_estudiante <- renderUI({
    req(es_estudiante(), input$unidad_boleta_estudiante)
    unidad <- input$unidad_boleta_estudiante
    req(unidad %in% unidades_boleta_disponibles())
    bim <- unidades_academicas$bimestre[match(unidad, unidades_academicas$unidad)]
    z <- datos_boleta_unidad()
    estado <- estado_boleta_unidad(usuario_activo()$usuario, unidad)
    clase <- if (estado$definitiva) "nexa-note" else "nexa-warning"
    div(class = clase, icon(if (estado$definitiva) "file-pdf" else "circle-info"),
        strong(paste("Estado de la boleta:", estado$estado)),
        p(paste0(unidad, " | ", bim, " | ", estado$registradas, " de ",
                 estado$esperadas, " competencias registradas.")),
        p(paste0("Áreas con unidad cerrada por Dirección: ",
                 estado$areas_cerradas, " de ", estado$total_areas, ".")),
        p("El PDF incluirá únicamente las calificaciones y observaciones de la unidad seleccionada."),
        p(class = "small-note",
          "La condición definitiva requiere las 26 competencias registradas y las 10 áreas cerradas por Dirección.")
    )
  })
  
  output$tabla_previa_boleta_estudiante <- renderTable({
    req(es_estudiante())
    if (!length(unidades_boleta_disponibles())) {
      return(data.frame(Mensaje = "Aún no hay calificaciones para descargar."))
    }
    req(input$unidad_boleta_estudiante)
    datos_boleta_unidad()
  }, striped = FALSE, bordered = FALSE, hover = FALSE)
  
  output$acciones_boleta_estudiante <- renderUI({
    req(es_estudiante())
    if (!length(unidades_boleta_disponibles())) return(NULL)
    downloadButton("descargar_boleta_estudiante", "Descargar PDF de esta unidad",
                   icon = icon("file-pdf"), class = "btn-primary")
  })
  
  output$descargar_boleta_estudiante <- downloadHandler(
    filename = function() {
      req(es_estudiante(), input$unidad_boleta_estudiante)
      unidad <- input$unidad_boleta_estudiante
      req(unidad %in% unidades_boleta_disponibles())
      numero <- match(unidad, unidades_academicas$unidad)
      paste0("NEXA_Boleta_", usuario_activo()$usuario,
             "_Unidad_", numero, "_", Sys.Date(), ".pdf")
    },
    content = function(file) {
      req(es_estudiante(), input$unidad_boleta_estudiante)
      unidad <- input$unidad_boleta_estudiante
      req(unidad %in% unidades_boleta_disponibles())
      datos <- datos_boleta_unidad()
      # Validación adicional: impide incluir por error notas de otras unidades.
      if (!"Unidad" %in% names(datos) || nrow(datos) == 0 ||
          any(datos$Unidad != unidad)) {
        stop("No se encontraron calificaciones válidas para la unidad seleccionada.")
      }
      bim <- unidades_academicas$bimestre[match(unidad, unidades_academicas$unidad)]
      estado <- estado_boleta_unidad(usuario_activo()$usuario, unidad)
      subtitulo <- paste("Estudiante:", usuario_activo()$nombre,
                         "| Año escolar 2026 |", unidad, "|", bim,
                         "| Estado:", estado$estado,
                         "| Competencias:", estado$registradas, "de", estado$esperadas)
      crear_pdf_reporte(datos, paste("Mi boleta académica -", unidad), subtitulo, file)
    }
  )
  
  # 17. HISTORIAL Y RESPALDOS ---------------------------------
  output$tabla_historial <- renderTable({
    req(es_director())
    h <- historial()
    if (nrow(h) == 0) return(data.frame(Mensaje = "Todavía no hay actividad registrada."))
    h <- h[rev(seq_len(nrow(h))), , drop = FALSE]
    head(h, 100)
  }, striped = FALSE, bordered = FALSE, hover = FALSE)
  
  output$descargar_respaldo <- downloadHandler(
    filename = function() { req(es_director()); paste0("NEXA_3_6_Respaldo_", Sys.Date(), ".rds") },
    content = function(file) { req(es_director()); saveRDS(estado_actual(), file) }
  )
  
  output$tabla_respaldos_locales <- renderTable({
    req(es_director())
    archivos <- if (dir.exists(directorio_respaldos)) {
      list.files(directorio_respaldos, pattern = "[.]rds$", full.names = TRUE)
    } else character()
    if (length(archivos) == 0) {
      return(data.frame(Mensaje = "Todavía no hay exportaciones de respaldo SQL."))
    }
    info <- file.info(archivos)
    data.frame(
      Archivo = ifelse(grepl("backups", archivos, fixed = TRUE),
                       paste0("backups/", basename(archivos)), basename(archivos)),
      Tamaño_KB = round(info$size / 1024, 1),
      Modificado = format(info$mtime, "%d/%m/%Y %H:%M:%S"),
      check.names = FALSE
    )[order(info$mtime, decreasing = TRUE), , drop = FALSE]
  }, striped = FALSE, bordered = FALSE, hover = FALSE)
}

# Cerrar la conexión compartida cuando se detenga la aplicación.
local({
  conexion_al_cierre <- con_nexa36
  shiny::onStop(function() {
    try({
      if (DBI::dbIsValid(conexion_al_cierre)) {
        DBI::dbDisconnect(conexion_al_cierre)
      }
    }, silent = TRUE)
  })
})

# 18. INICIAR APLICACION --------------------------------------
shinyApp(ui = ui, server = server)
