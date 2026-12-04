# ================================================================
# HOSPITAL CARE 2.0 - FASE 5
# Diagnostico de conexion y consistencia de datos desde RStudio.
# Este script SOLO consulta SQL Server; no inserta, actualiza ni elimina.
# ================================================================

paquetes <- c("DBI", "odbc")
faltantes <- paquetes[!vapply(paquetes, requireNamespace, logical(1), quietly = TRUE)]
if (length(faltantes) > 0) {
  stop(paste("Instala primero estos paquetes:", paste(faltantes, collapse = ", ")))
}

verificar_hospital_care <- function() {
  base_datos <- "BD_Hospitalaria_Bloque3_2026"
  servidor <- Sys.getenv("HOSPITAL_SQL_SERVER", unset = "localhost")
  drivers <- odbc::odbcListDrivers()
  preferidos <- c("ODBC Driver 18 for SQL Server", "ODBC Driver 17 for SQL Server", "SQL Server")
  disponibles <- preferidos[preferidos %in% as.character(drivers$name)]
  if (length(disponibles) == 0) {
    stop("No se encontro un controlador ODBC de SQL Server. Instala ODBC Driver 17 o 18.")
  }

  con <- DBI::dbConnect(
    odbc::odbc(),
    Driver = disponibles[[1]],
    Server = servidor,
    Database = base_datos,
    Trusted_Connection = "Yes",
    TrustServerCertificate = "Yes",
    timeout = 10
  )
  on.exit(try(DBI::dbDisconnect(con), silent = TRUE), add = TRUE)

  resultados <- data.frame(
    Prueba = character(),
    Estado = character(),
    Detalle = character(),
    stringsAsFactors = FALSE
  )

  agregar <- function(nombre, estado, detalle) {
    resultados <<- rbind(
      resultados,
      data.frame(Prueba = nombre, Estado = estado, Detalle = detalle,
                 stringsAsFactors = FALSE)
    )
  }

  db <- DBI::dbGetQuery(con, "SELECT DB_NAME() AS BaseDatos, d.state_desc AS Estado FROM sys.databases d WHERE d.name = DB_NAME();")
  agregar("Conexion SQL Server", "OK", paste(db$BaseDatos[1], "-", db$Estado[1], "-", disponibles[[1]]))

  tablas <- c("Paciente", "Medico", "Especialidad", "Cita", "Diagnostico",
              "UsuarioSistema", "AuditoriaSistema", "RespaldoSistema")
  tablas_sql <- DBI::dbGetQuery(con, paste(
    "SELECT t.name AS Tabla FROM sys.tables t",
    "INNER JOIN sys.schemas s ON s.schema_id = t.schema_id",
    "WHERE s.name = 'dbo'"
  ))$Tabla
  faltantes_tabla <- setdiff(tablas, tablas_sql)
  if (length(faltantes_tabla) == 0) {
    agregar("Tablas requeridas", "OK", paste(length(tablas), "de", length(tablas), "tablas encontradas"))
  } else {
    agregar("Tablas requeridas", "ERROR", paste("Faltan:", paste(faltantes_tabla, collapse = ", ")))
  }

  tablas_conteo <- intersect(tablas, tablas_sql)
  for (tabla in tablas_conteo) {
    total <- tryCatch(
      DBI::dbGetQuery(con, paste0("SELECT COUNT_BIG(*) AS Total FROM dbo.[", tabla, "]"))$Total[1],
      error = function(e) NA_real_
    )
    estado <- if (is.na(total)) "ERROR" else "OK"
    detalle <- if (is.na(total)) "No se pudo consultar la tabla" else paste("Registros:", format(total, big.mark = ",", scientific = FALSE))
    agregar(paste("Conteo", tabla), estado, detalle)
  }

  if (all(c("Paciente", "Medico", "Especialidad", "Cita", "Diagnostico") %in% tablas_sql)) {
    integridad <- DBI::dbGetQuery(con, "
      SELECT
        (SELECT COUNT_BIG(*) FROM dbo.Cita C LEFT JOIN dbo.Paciente P ON P.ID_Paciente = C.ID_Paciente WHERE P.ID_Paciente IS NULL) AS CitasSinPaciente,
        (SELECT COUNT_BIG(*) FROM dbo.Cita C LEFT JOIN dbo.Medico M ON M.ID_Medico = C.ID_Medico WHERE M.ID_Medico IS NULL) AS CitasSinMedico,
        (SELECT COUNT_BIG(*) FROM dbo.Cita C LEFT JOIN dbo.Especialidad E ON E.ID_Especialidad = C.ID_Especialidad WHERE E.ID_Especialidad IS NULL) AS CitasSinEspecialidad,
        (SELECT COUNT_BIG(*) FROM dbo.Diagnostico D LEFT JOIN dbo.Cita C ON C.ID_Cita = D.ID_Cita WHERE C.ID_Cita IS NULL) AS DiagnosticosSinCita;
    ")
    total_huerfanos <- sum(as.numeric(integridad[1, ]), na.rm = TRUE)
    estado <- if (total_huerfanos == 0) "OK" else "REVISAR"
    agregar("Integridad de relaciones", estado, paste("Registros sin relacion:", total_huerfanos))

    duplicados <- DBI::dbGetQuery(con, "
      SELECT COUNT_BIG(*) AS Total FROM (
        SELECT Documento FROM dbo.Paciente
        WHERE Documento IS NOT NULL AND LTRIM(RTRIM(Documento)) <> ''
        GROUP BY Documento HAVING COUNT_BIG(*) > 1
      ) D;
    ")$Total[1]
    agregar("Documentos duplicados", if (duplicados == 0) "OK" else "REVISAR", paste("Grupos duplicados:", duplicados))

    estados_invalidos <- DBI::dbGetQuery(con, "
      SELECT COUNT_BIG(*) AS Total FROM dbo.Cita
      WHERE Estado NOT IN ('Programada', 'Atendida', 'Cancelada') OR Estado IS NULL;
    ")$Total[1]
    agregar("Estados de citas", if (estados_invalidos == 0) "OK" else "REVISAR", paste("Estados no reconocidos:", estados_invalidos))
  }

  if ("UsuarioSistema" %in% tablas_sql && "Medico" %in% tablas_sql) {
    cuentas_medicas <- DBI::dbGetQuery(con, "
      SELECT COUNT_BIG(*) AS Total
      FROM dbo.UsuarioSistema U
      LEFT JOIN dbo.Medico M ON M.ID_Medico = U.ID_Medico
      WHERE U.Rol = 'MEDICO' AND (U.ID_Medico IS NULL OR M.ID_Medico IS NULL);
    ")$Total[1]
    agregar("Vinculacion de cuentas medicas", if (cuentas_medicas == 0) "OK" else "REVISAR",
            paste("Cuentas sin medico vinculado:", cuentas_medicas))

    administrador <- DBI::dbGetQuery(con, "
      SELECT COUNT_BIG(*) AS Total FROM dbo.UsuarioSistema
      WHERE Rol = 'ADMINISTRADOR' AND Activo = 1;
    ")$Total[1]
    agregar("Administrador activo", if (administrador > 0) "OK" else "REVISAR",
            paste("Administradores activos:", administrador))
  }

  if ("AuditoriaSistema" %in% tablas_sql) {
    auditoria <- DBI::dbGetQuery(con, "SELECT COUNT_BIG(*) AS Total FROM dbo.AuditoriaSistema;")$Total[1]
    agregar("Auditoria disponible", "OK", paste("Eventos registrados:", auditoria))
  }

  if ("RespaldoSistema" %in% tablas_sql) {
    respaldos <- DBI::dbGetQuery(con, "
      SELECT
        SUM(CASE WHEN Estado = 'VERIFICADO' THEN 1 ELSE 0 END) AS Verificados,
        SUM(CASE WHEN Estado = 'ERROR' THEN 1 ELSE 0 END) AS Fallidos
      FROM dbo.RespaldoSistema;
    ")
    verificados <- ifelse(is.na(respaldos$Verificados[1]), 0, respaldos$Verificados[1])
    fallidos <- ifelse(is.na(respaldos$Fallidos[1]), 0, respaldos$Fallidos[1])
    estado <- if (verificados > 0) "OK" else "REVISAR"
    agregar("Respaldos SQL", estado, paste("Verificados:", verificados, "| Fallidos:", fallidos))
  }

  claves <- DBI::dbGetQuery(con, "
    SELECT COUNT_BIG(*) AS Total FROM sys.foreign_keys
    WHERE is_disabled = 1 OR is_not_trusted = 1;
  ")$Total[1]
  agregar("Restricciones FK", if (claves == 0) "OK" else "REVISAR",
          paste("Claves foraneas deshabilitadas o no confiables:", claves))

  resultados
}

resultado <- tryCatch(
  verificar_hospital_care(),
  error = function(e) {
    message("No se pudo completar el diagnostico: ", conditionMessage(e))
    NULL
  }
)

if (is.null(resultado)) {
  stop("Revisa el servidor, el controlador ODBC y los permisos de Windows; luego vuelve a ejecutar este archivo.")
}

print(resultado, row.names = FALSE)
cat("\nResumen de pruebas:\n")
print(table(resultado$Estado))

archivo_salida <- file.path(
  getwd(),
  paste0("Hospital_Care_Verificacion_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv")
)
utils::write.csv(resultado, archivo_salida, row.names = FALSE, fileEncoding = "UTF-8")
cat("\nInforme CSV guardado en:\n", normalizePath(archivo_salida, winslash = "/", mustWork = FALSE), "\n")
cat("\nEste diagnostico solo consulto la base de datos; no modifico registros.\n")
