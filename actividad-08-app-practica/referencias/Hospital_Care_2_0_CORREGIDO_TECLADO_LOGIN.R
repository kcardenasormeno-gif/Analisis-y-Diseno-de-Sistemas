# ================================================================
# HOSPITAL CARE 2.0 | PREMIUM INSTITUCIONAL - EDICION FINAL MEJORADA
# Bloque 5 - Aplicacion Shiny conectada a SQL Server
# Base de datos: BD_Hospitalaria_Bloque3_2026
# Mejoras: dashboard inteligente, ficha integral del paciente y agenda medica mensual.
# Mantiene: conexion SQL Server, roles, auditoria, reportes y respaldos verificados.
# ================================================================

# 0. PAQUETES ------------------------------------------------------
paquetes <- c("shiny", "DBI", "odbc", "ggplot2", "DT", "sodium")
paquetes_faltantes <- paquetes[!vapply(paquetes, requireNamespace, logical(1), quietly = TRUE)]
if (length(paquetes_faltantes) > 0) {
  install.packages(paquetes_faltantes, repos = "https://cloud.r-project.org")
}
invisible(lapply(paquetes, library, character.only = TRUE))

options(shiny.maxRequestSize = 20 * 1024^2)

# 1. CONFIGURACION -------------------------------------------------
NOMBRE_BASE_DATOS <- "BD_Hospitalaria_Bloque3_2026"
SERVIDOR_PREDETERMINADO <- Sys.getenv("HOSPITAL_SQL_SERVER", unset = "localhost")
ROLES_SISTEMA <- c("ADMINISTRADOR", "RECEPCIONISTA", "MEDICO")
INTERVALO_ACTUALIZACION <- 15000L
DIRECTORIO_RESPALDOS_SQL <- Sys.getenv("HOSPITAL_BACKUP_DIR", unset = "C:\\SQLBackups")

# Comprueba una conexion sin detener la aplicacion si el controlador devuelve un error.
es_conexion_valida <- function(con) {
  if (is.null(con)) return(FALSE)
  resultado <- try(DBI::dbIsValid(con), silent = TRUE)
  if (inherits(resultado, "try-error")) return(FALSE)
  isTRUE(resultado)
}

obtener_controlador <- function() {
  controladores <- try(odbc::odbcListDrivers(), silent = TRUE)
  if (inherits(controladores, "try-error")) {
    stop("No se pudo consultar la lista de controladores ODBC.")
  }
  if (!is.data.frame(controladores) || !("name" %in% names(controladores))) {
    stop("La lista de controladores ODBC no contiene la columna name.")
  }
  preferidos <- c("ODBC Driver 18 for SQL Server", "ODBC Driver 17 for SQL Server", "SQL Server")
  disponibles <- preferidos[preferidos %in% as.character(controladores$name)]
  if (length(disponibles) == 0) {
    stop("No se encontro ODBC Driver 17 o 18 para SQL Server.")
  }
  disponibles[[1]]
}

conectar_sql <- function(servidor) {
  DBI::dbConnect(
    odbc::odbc(),
    Driver = obtener_controlador(),
    Server = servidor,
    Database = NOMBRE_BASE_DATOS,
    Trusted_Connection = "Yes",
    TrustServerCertificate = "Yes",
    timeout = 10
  )
}

etiqueta_rol <- function(rol) {
  switch(as.character(rol),
    ADMINISTRADOR = "Administrador",
    RECEPCIONISTA = "Recepcionista",
    MEDICO = "Médico",
    "Usuario"
  )
}

permisos_por_rol <- list(
  ADMINISTRADOR = c("inicio", "pacientes", "registrar_paciente", "medicos", "especialidades", "citas", "registrar_cita", "diagnosticos", "reportes", "usuarios", "historial", "respaldos", "cambiar_clave"),
  RECEPCIONISTA = c("inicio", "pacientes", "registrar_paciente", "medicos", "especialidades", "citas", "registrar_cita", "reportes", "cambiar_clave"),
  MEDICO = c("inicio", "pacientes", "citas", "diagnosticos", "reportes", "cambiar_clave")
)

leer_datos_hospital <- function(con, usuario_sistema = NULL) {
  es_medico <- !is.null(usuario_sistema) && identical(as.character(usuario_sistema$Rol), "MEDICO")
  filtro_medico <- ""
  if (es_medico) {
    if (is.null(usuario_sistema$ID_Medico) || is.na(usuario_sistema$ID_Medico) || !nzchar(as.character(usuario_sistema$ID_Medico))) {
      stop("La cuenta de medico no tiene un medico vinculado.")
    }
    id_medico_sql <- as.character(DBI::dbQuoteString(con, as.character(usuario_sistema$ID_Medico)))
    filtro_medico <- paste0(" WHERE C.ID_Medico = ", id_medico_sql, " ")
  }
  if (es_medico) {
    pacientes <- DBI::dbGetQuery(con, paste0("
      SELECT DISTINCT P.ID_Paciente, P.Nombres, P.Apellidos, P.Documento, P.Telefono
      FROM dbo.Paciente AS P
      INNER JOIN dbo.Cita AS C ON C.ID_Paciente = P.ID_Paciente
      ", filtro_medico, "
      ORDER BY P.Apellidos, P.Nombres;"))
    medicos <- DBI::dbGetQuery(con, paste0("
      SELECT ID_Medico, Nombres, Apellidos, Telefono
      FROM dbo.Medico
      WHERE ID_Medico = ", id_medico_sql, "
      ORDER BY Apellidos, Nombres;"))
    especialidades <- DBI::dbGetQuery(con, paste0("
      SELECT DISTINCT E.ID_Especialidad, E.Nombre, E.Descripcion
      FROM dbo.Especialidad AS E
      INNER JOIN dbo.Cita AS C ON C.ID_Especialidad = E.ID_Especialidad
      ", filtro_medico, "
      ORDER BY E.Nombre;"))
  } else {
    pacientes <- DBI::dbGetQuery(con, "
      SELECT ID_Paciente, Nombres, Apellidos, Documento, Telefono
      FROM dbo.Paciente
      ORDER BY Apellidos, Nombres;")
    medicos <- DBI::dbGetQuery(con, "
      SELECT ID_Medico, Nombres, Apellidos, Telefono
      FROM dbo.Medico
      ORDER BY Apellidos, Nombres;")
    especialidades <- DBI::dbGetQuery(con, "
      SELECT ID_Especialidad, Nombre, Descripcion
      FROM dbo.Especialidad
      ORDER BY Nombre;")
  }

  citas_sql <- paste0("
    SELECT
      C.ID_Cita,
      CONVERT(varchar(10), C.Fecha, 23) AS Fecha,
      CONVERT(varchar(5), C.Hora, 108) AS Hora,
      C.Estado,
      C.ID_Paciente,
      C.ID_Medico,
      C.ID_Especialidad,
      P.Nombres + ' ' + P.Apellidos AS Paciente,
      M.Nombres + ' ' + M.Apellidos AS Medico,
      E.Nombre AS Especialidad
    FROM dbo.Cita AS C
    INNER JOIN dbo.Paciente AS P ON C.ID_Paciente = P.ID_Paciente
    INNER JOIN dbo.Medico AS M ON C.ID_Medico = M.ID_Medico
    INNER JOIN dbo.Especialidad AS E ON C.ID_Especialidad = E.ID_Especialidad
    ", if (es_medico) filtro_medico else "", "
    ORDER BY C.Fecha DESC, C.Hora DESC;")
  citas <- DBI::dbGetQuery(con, citas_sql)

  diagnosticos_sql <- paste0("
    SELECT
      D.ID_Diagnostico,
      D.ID_Cita,
      D.Descripcion,
      CONVERT(varchar(10), D.Fecha_Registro, 23) AS Fecha_Registro,
      P.Nombres + ' ' + P.Apellidos AS Paciente
    FROM dbo.Diagnostico AS D
    INNER JOIN dbo.Cita AS C ON D.ID_Cita = C.ID_Cita
    INNER JOIN dbo.Paciente AS P ON C.ID_Paciente = P.ID_Paciente
    ", if (es_medico) filtro_medico else "", "
    ORDER BY D.Fecha_Registro DESC;")
  diagnosticos <- DBI::dbGetQuery(con, diagnosticos_sql)

  list(pacientes = pacientes, medicos = medicos,
       especialidades = especialidades, citas = citas,
       diagnosticos = diagnosticos)
}

citar_sql <- function(con, valor) {
  as.character(DBI::dbQuoteString(con, as.character(valor)))
}

siguiente_codigo_cita <- function(citas) {
  if (is.null(citas) || nrow(citas) == 0) return("C001")
  numeros <- suppressWarnings(as.integer(sub("^C", "", citas$ID_Cita)))
  numeros <- numeros[!is.na(numeros)]
  siguiente <- if (length(numeros) == 0) 1L else max(numeros) + 1L
  paste0("C", sprintf("%03d", siguiente))
}

siguiente_codigo_paciente <- function(pacientes) {
  if (is.null(pacientes) || nrow(pacientes) == 0) return("P001")
  numeros <- suppressWarnings(as.integer(sub("^P", "", pacientes$ID_Paciente)))
  numeros <- numeros[!is.na(numeros)]
  siguiente <- if (length(numeros) == 0) 1L else max(numeros) + 1L
  paste0("P", sprintf("%03d", siguiente))
}

# 2. COMPONENTES VISUALES ------------------------------------------
nav_boton <- function(id, texto, icono, pagina, pagina_activa) {
  clase <- if (identical(pagina, pagina_activa)) "hc-nav-btn active" else "hc-nav-btn"
  shiny::actionButton(
    id,
    shiny::tagList(shiny::icon(icono), shiny::span(texto)),
    class = clase
  )
}

encabezado_pagina <- function(titulo, subtitulo) {
  shiny::tagList(
    shiny::h2(class = "hc-page-title", titulo),
    shiny::p(class = "hc-page-subtitle", subtitulo)
  )
}

panel_tarjeta <- function(titulo, subtitulo = NULL, contenido) {
  elementos <- list(shiny::div(class = "hc-card-title", titulo))
  if (!is.null(subtitulo) && nzchar(as.character(subtitulo))) {
    elementos <- c(elementos, list(shiny::div(class = "hc-card-subtitle", subtitulo)))
  }
  elementos <- c(elementos, list(contenido))
  do.call(shiny::div, c(list(class = "hc-card"), elementos))
}

kpi_tarjeta <- function(valor, etiqueta, detalle, icono, tono = "teal") {
  shiny::div(
    class = paste("hc-kpi", paste0("hc-kpi-", tono)),
    shiny::div(class = "hc-kpi-icon", shiny::icon(icono)),
    shiny::div(
      class = "hc-kpi-copy",
      shiny::div(class = "hc-kpi-label", etiqueta),
      shiny::div(class = "hc-kpi-value", valor),
      shiny::div(class = "hc-kpi-detail", detalle)
    )
  )
}

opciones_dt <- list(
  pageLength = 10,
  lengthMenu = list(c(10, 25, 50, -1), c("10", "25", "50", "Todos")),
  lengthChange = TRUE,
  searching = TRUE,
  ordering = TRUE,
  paging = TRUE,
  processing = TRUE,
  scrollX = FALSE,
  autoWidth = FALSE,
  deferRender = TRUE,
  columnDefs = list(list(className = "dt-center", targets = "_all")),
  initComplete = htmlwidgets::JS("function(settings, json) { var api = this.api(); setTimeout(function(){ api.columns.adjust().draw(false); }, 120); }"),
  language = list(
    search = "Buscar:",
    lengthMenu = "Mostrar _MENU_ registros",
    info = "Mostrando _START_ a _END_ de _TOTAL_ registros",
    infoEmpty = "No hay registros disponibles",
    infoFiltered = "(filtrado de _MAX_ registros)",
    zeroRecords = "No se encontraron resultados",
    emptyTable = "No hay informacion disponible",
    processing = "Procesando...",
    paginate = list(first = "Primero", last = "Ultimo", `next` = "Siguiente", previous = "Anterior")
  )
)

# 3. PANTALLA DE ACCESO --------------------------------------------
pantalla_login <- function() {
  shiny::tagList(
    shiny::tags$head(
      shiny::tags$title("Hospital Care | Acceso institucional"),
      shiny::tags$style(shiny::HTML("
        body { background:#F2F6F9; font-family:'Segoe UI',Arial,sans-serif; color:#243746; }
        .hc-login-wrap { min-height:96vh; display:flex; align-items:center; justify-content:center; padding:24px; }
        .hc-login-card { display:grid; grid-template-columns:1.05fr .95fr; width:100%; max-width:1120px; min-height:610px; background:#fff; border:1px solid #E2EAF0; border-radius:24px; overflow:hidden; box-shadow:0 25px 70px rgba(20,48,68,.14); }
        .hc-login-brand { position:relative; overflow:hidden; display:flex; flex-direction:column; justify-content:center; padding:55px; color:#fff; background:linear-gradient(140deg,rgba(19,48,72,.98),rgba(22,125,145,.91)); border-right:5px solid #35B6AC; }
        .hc-login-brand:after { content:''; position:absolute; width:360px; height:360px; right:-170px; bottom:-170px; border:1px solid rgba(255,255,255,.18); border-radius:50%; box-shadow:0 0 0 35px rgba(255,255,255,.035),0 0 0 75px rgba(255,255,255,.025); }
        .hc-mark { width:74px; height:74px; display:flex; align-items:center; justify-content:center; border-radius:20px; background:#35B6AC; color:#103247; font-size:25px; font-weight:800; letter-spacing:1px; margin-bottom:30px; box-shadow:0 12px 25px rgba(0,0,0,.15); }
        .hc-login-kicker { color:#8FE0D8; font-size:10px; font-weight:800; letter-spacing:2.2px; text-transform:uppercase; margin-bottom:12px; }
        .hc-login-brand h1 { color:#fff; font-size:36px; font-weight:800; letter-spacing:1px; margin:0 0 12px; }
        .hc-login-brand p { color:#D9EAF0; font-size:14px; line-height:1.8; max-width:420px; }
        .hc-login-feature { margin-top:25px; color:#EAF6F8; font-size:12px; line-height:2.2; }
        .hc-login-form { display:flex; flex-direction:column; justify-content:center; padding:54px 52px; }
        .hc-login-form h2 { color:#17324D; font-size:29px; font-weight:800; margin:0 0 7px; }
        .hc-login-form .lead { color:#7A8C99; font-size:12px; margin-bottom:25px; line-height:1.7; }
        .hc-login-form label { color:#344F61; font-size:12px; font-weight:700; }
        .hc-login-form .form-control { height:46px; border:1px solid #DCE6EC; border-radius:10px; box-shadow:none; }
        .hc-login-form .form-control:focus { border-color:#167D91; box-shadow:0 0 0 3px rgba(22,125,145,.12); }
        .hc-login-keyboard-hint { color:#82929D; font-size:10px; line-height:1.5; margin:2px 0 7px; }
        .btn-hc-login { width:100%; height:48px; border:0; border-radius:11px; background:linear-gradient(135deg,#167D91,#126879); color:#fff; font-weight:700; margin-top:8px; }
        .btn-hc-login:hover { background:#105D6C; color:#fff; }
        .hc-login-demo { margin-top:18px; padding:12px 14px; background:#F0F8F8; border:1px solid #D8ECEB; border-radius:10px; color:#55717A; font-size:11px; line-height:1.7; }
        .hc-login-footer { color:#91A1AB; font-size:10px; margin-top:22px; }
        @media(max-width:850px) { .hc-login-card { grid-template-columns:1fr; max-width:620px; } .hc-login-brand { padding:32px; min-height:260px; border-right:0; border-bottom:5px solid #35B6AC; } .hc-login-brand h1 { font-size:28px; } .hc-login-form { padding:34px; } }
        @media(max-width:520px) { .hc-login-wrap { padding:8px; } .hc-login-card { border-radius:16px; } .hc-login-brand { padding:24px; min-height:220px; } .hc-login-form { padding:25px 20px; } }
      "))
    ),
    shiny::div(
      class = "hc-login-wrap",
      shiny::div(
        class = "hc-login-card",
        shiny::div(
          class = "hc-login-brand",
          shiny::div(class = "hc-mark", "HC"),
          shiny::div(class = "hc-login-kicker", "Plataforma institucional de salud"),
          shiny::h1("HOSPITAL CARE"),
          shiny::p("Una herramienta integrada para organizar la atenci\u00f3n, administrar citas y consultar informaci\u00f3n hospitalaria."),
          shiny::div(class = "hc-login-feature",
                     shiny::div(shiny::icon("check-circle"), " Gestion organizada de pacientes"),
                     shiny::div(shiny::icon("check-circle"), " Seguimiento de citas medicas"),
                     shiny::div(shiny::icon("check-circle"), " Indicadores y reportes de atencion"))
        ),
        shiny::div(
          class = "hc-login-form",
          shiny::div(class = "hc-login-kicker", "Acceso seguro de demostraci\u00f3n"),
          shiny::h2("Bienvenido"),
          shiny::p(class = "lead", "Ingresa tus datos para acceder al sistema de gesti\u00f3n hospitalaria."),
          shiny::textInput("login_usuario", "Usuario", value = "admin", placeholder = "Ingrese su usuario"),
          shiny::passwordInput("login_clave", "Contraseña", placeholder = "Ingrese su contraseña"),
          shiny::textInput("login_servidor", "Servidor SQL Server", value = SERVIDOR_PREDETERMINADO,
                           placeholder = "Ejemplo: localhost o SERVIDOR\\INSTANCIA"),
          shiny::div(class = "hc-login-keyboard-hint", "Usa las flechas ↑ y ↓ para moverte entre campos. Presiona Enter para ingresar."),
          shiny::actionButton("login_ingresar", "Ingresar al sistema", icon = shiny::icon("sign-in"), class = "btn-hc-login"),
          shiny::uiOutput("login_mensaje"),
          shiny::div(class = "hc-login-demo",
                     shiny::strong("Acceso institucional"), shiny::br(),
                     "Utiliza la cuenta asignada por el administrador del sistema.", shiny::br(),
                     "Las claves temporales deben cambiarse en el primer ingreso.", shiny::br(),
                     "Base de datos: ", NOMBRE_BASE_DATOS),
          shiny::div(class = "hc-login-footer", "Proyecto academico | SQL Server + RStudio + Shiny")
        )
      )
    )
  )
}

# 4. ESTRUCTURA PRINCIPAL ------------------------------------------
pantalla_dashboard <- function(pagina_actual, usuario_actual) {
  shiny::tagList(
    shiny::tags$head(
      shiny::tags$title("Hospital Care | Sistema de gestion hospitalaria"),
      shiny::tags$style(shiny::HTML("
        :root { --hc-navy:#17324D; --hc-navy2:#10283D; --hc-teal:#167D91; --hc-aqua:#35B6AC; --hc-bg:#F3F7FA; --hc-line:#E3EBF0; --hc-text:#263B4A; --hc-muted:#7C8D99; }
        body { background:var(--hc-bg); color:var(--hc-text); font-family:'Segoe UI',Arial,sans-serif; font-size:13px; }
        .hc-shell { display:flex; min-height:calc(100vh - 20px); max-width:1740px; width:calc(100% - 24px); margin:10px auto; background:var(--hc-bg); border:1px solid #E4EBF0; border-radius:20px; overflow:hidden; box-shadow:0 18px 55px rgba(18,47,67,.08); }
        .hc-sidebar { width:252px; flex:0 0 252px; display:flex; flex-direction:column; padding:24px 15px 18px; color:#fff; background:linear-gradient(180deg,#17324D 0%,#122A40 100%); border-right:3px solid #35B6AC; }
        .hc-brand { display:flex; align-items:center; gap:11px; padding:3px 8px 22px; margin-bottom:17px; border-bottom:1px solid rgba(255,255,255,.13); }
        .hc-brand-mark { width:48px; height:48px; display:flex; align-items:center; justify-content:center; border-radius:14px; background:#35B6AC; color:#123047; font-size:17px; font-weight:900; letter-spacing:1px; }
        .hc-brand-name { font-size:19px; line-height:1.1; font-weight:800; letter-spacing:1.3px; color:#fff; }
        .hc-brand-caption { font-size:9px; color:#A9DAD9; letter-spacing:.8px; margin-top:5px; text-transform:uppercase; }
        .hc-menu-label { color:#83CFCB; font-size:9px; font-weight:800; letter-spacing:1.6px; padding:10px 11px 7px; text-transform:uppercase; }
        .hc-nav-btn { display:flex!important; align-items:center!important; gap:11px!important; width:100%; min-height:42px; text-align:left!important; padding:10px 12px!important; margin:3px 0!important; color:#D9E6ED!important; background:transparent!important; border:1px solid transparent!important; border-left:3px solid transparent!important; border-radius:10px!important; box-shadow:none!important; font-size:12px!important; font-weight:600!important; transition:all .18s ease; }
        .hc-nav-btn .fa { width:18px; text-align:center; color:#83C2CF; font-size:14px; }
        .hc-nav-btn:hover { color:#fff!important; background:rgba(255,255,255,.08)!important; transform:translateX(2px); }
        .hc-nav-btn.active { color:#fff!important; background:linear-gradient(90deg,rgba(53,182,172,.24),rgba(53,182,172,.08))!important; border-color:rgba(53,182,172,.18)!important; border-left-color:#35B6AC!important; }
        .hc-nav-btn.active .fa { color:#55D2C5; }
        .hc-sidebar-footer { margin-top:auto; padding:16px 10px 2px; border-top:1px solid rgba(255,255,255,.12); color:#A9BBC7; font-size:10px; line-height:1.8; }
        .hc-sidebar-footer strong { color:#7DDBD1; letter-spacing:.7px; }
        .hc-main { flex:1; min-width:0; display:flex; flex-direction:column; }
        .hc-topbar { position:sticky; top:0; z-index:10; display:flex; align-items:center; justify-content:space-between; gap:15px; min-height:78px; padding:13px 27px; background:rgba(255,255,255,.96); border-bottom:1px solid var(--hc-line); box-shadow:0 4px 15px rgba(20,48,68,.035); }
        .hc-top-title { color:var(--hc-navy); font-size:14px; font-weight:800; letter-spacing:.1px; }
        .hc-top-subtitle { color:var(--hc-muted); font-size:10px; margin-top:4px; }
        .hc-top-actions { display:flex; align-items:center; gap:9px; }
        .hc-status { display:inline-flex; align-items:center; gap:7px; padding:7px 10px; color:#23735E; background:#EAF7F2; border:1px solid #D3EDE2; border-radius:20px; font-size:10px; font-weight:700; }
        .hc-status-dot { width:7px; height:7px; border-radius:50%; background:#35A77C; }
        .hc-content { padding:26px 28px 30px; flex:1; min-width:0; }
        .hc-footer { padding:14px 20px; color:#8B9AA5; text-align:center; font-size:10px; border-top:1px solid var(--hc-line); background:#fff; }
        .hc-hero { position:relative; overflow:hidden; padding:27px 30px; margin-bottom:20px; border-radius:17px; color:#fff; background:linear-gradient(105deg,rgba(16,40,61,.98),rgba(22,125,145,.89)); border-left:5px solid #35B6AC; box-shadow:0 12px 28px rgba(16,55,76,.12); }
        .hc-hero:after { content:''; position:absolute; width:250px; height:250px; right:-85px; top:-145px; border:1px solid rgba(255,255,255,.16); border-radius:50%; box-shadow:0 0 0 28px rgba(255,255,255,.035),0 0 0 58px rgba(255,255,255,.02); }
        .hc-hero-kicker { color:#8CE0D7; font-size:9px; font-weight:800; letter-spacing:1.7px; text-transform:uppercase; margin-bottom:8px; }
        .hc-hero h2 { color:#fff; font-size:25px; font-weight:800; margin:0 0 8px; }
        .hc-hero p { color:#D9EAF0; font-size:12px; line-height:1.7; margin:0; max-width:760px; }
        .hc-page-title { color:var(--hc-navy); font-size:24px; font-weight:800; margin:2px 0 7px; }
        .hc-page-title:after { content:''; display:block; width:42px; height:4px; margin-top:10px; border-radius:4px; background:linear-gradient(90deg,#35B6AC,#167D91); }
        .hc-page-subtitle { color:var(--hc-muted); font-size:11px; line-height:1.7; margin:0 0 20px; }
        .hc-kpi-grid { display:grid; grid-template-columns:repeat(3,minmax(0,1fr)); gap:13px; margin-bottom:19px; }
        .hc-kpi { position:relative; display:flex; align-items:center; gap:13px; min-height:108px; padding:17px; overflow:hidden; background:#fff; border:1px solid var(--hc-line); border-radius:15px; box-shadow:0 5px 18px rgba(20,48,68,.04); transition:transform .18s ease,box-shadow .18s ease; }
        .hc-kpi:hover { transform:translateY(-3px); box-shadow:0 12px 25px rgba(20,48,68,.08); }
        .hc-kpi:before { content:''; position:absolute; left:0; top:0; bottom:0; width:4px; background:var(--hc-accent,#167D91); }
        .hc-kpi-icon { display:flex; align-items:center; justify-content:center; flex:0 0 43px; width:43px; height:43px; border-radius:13px; color:var(--hc-accent,#167D91); background:var(--hc-wash,#EAF5F7); font-size:17px; }
        .hc-kpi-copy { min-width:0; }
        .hc-kpi-label { color:#788B98; font-size:10px; font-weight:700; text-transform:uppercase; letter-spacing:.35px; }
        .hc-kpi-value { color:var(--hc-navy); font-size:27px; line-height:1.25; font-weight:800; }
        .hc-kpi-detail { color:#9AA8B1; font-size:9px; margin-top:2px; }
        .hc-kpi-blue { --hc-accent:#167D91; --hc-wash:#EAF5F7; }
        .hc-kpi-teal { --hc-accent:#239B91; --hc-wash:#EAF7F4; }
        .hc-kpi-violet { --hc-accent:#6479A8; --hc-wash:#EEF1F8; }
        .hc-kpi-gold { --hc-accent:#C18B32; --hc-wash:#FBF4E8; }
        .hc-grid-2 { display:grid; grid-template-columns:repeat(2,minmax(0,1fr)); gap:16px; }
        .hc-card { min-width:0; padding:19px 20px; margin-bottom:16px; background:#fff; border:1px solid var(--hc-line); border-radius:16px; box-shadow:0 5px 18px rgba(20,48,68,.035); }
        .hc-card-title { color:var(--hc-navy); font-size:14px; font-weight:800; margin-bottom:5px; }
        .hc-card-subtitle { color:#8A9AA5; font-size:10px; line-height:1.6; margin-bottom:13px; }
        .hc-form-card { max-width:900px; padding:22px; background:#fff; border:1px solid var(--hc-line); border-radius:16px; box-shadow:0 6px 20px rgba(20,48,68,.04); }
        .hc-form-card .form-control { min-height:43px; border:1px solid #DCE6EC; border-radius:10px; box-shadow:none; }
        .hc-form-card .form-control:focus { border-color:#167D91; box-shadow:0 0 0 3px rgba(22,125,145,.11); }
        label { color:#3D5869; font-size:11px; font-weight:700; }
        .form-control,.form-select { font-size:12px; }
        .btn { min-height:38px; border-radius:9px; font-size:11px; font-weight:700; padding:8px 13px; }
        .btn-primary { color:#fff!important; background:linear-gradient(135deg,#167D91,#126879)!important; border-color:#126879!important; }
        .btn-primary:hover { color:#fff!important; background:#105B69!important; }
        .btn-default,.btn-secondary { color:#365365!important; background:#F4F8FA!important; border-color:#DCE6EC!important; }
        .btn-danger { background:#C95B61!important; border-color:#C95B61!important; color:#fff!important; }
        .hc-message { padding:11px 13px; margin-top:13px; border-radius:10px; font-size:11px; line-height:1.6; }
        .hc-message-ok { color:#236A55; background:#EAF7F1; border:1px solid #D3EDE1; }
        .hc-message-error { color:#923F45; background:#FFF0F1; border:1px solid #F0D9DB; }
        .hc-message-info { color:#315F78; background:#EDF6FA; border:1px solid #D8EAF2; }
        .hc-small-note { color:#8A9AA5; font-size:10px; line-height:1.6; }
        .hc-user-chip { display:flex; align-items:center; gap:9px; padding:6px 10px; border:1px solid #E3EBF0; border-radius:12px; background:#F8FBFC; }
        .hc-user-avatar { width:34px; height:34px; display:flex; align-items:center; justify-content:center; border-radius:10px; color:#167D91; background:#E8F4F6; }
        .hc-user-name { color:#17324D; font-size:10px; font-weight:800; }
        .hc-user-role { color:#8495A0; font-size:9px; margin-top:2px; }
        .dataTables_wrapper { width:100%!important; max-width:100%!important; margin:0!important; font-size:11px; }
        .dataTables_wrapper .row { display:flex; flex-wrap:wrap; align-items:center; width:100%; margin-left:0!important; margin-right:0!important; }
        .dataTables_wrapper .row > [class*='col-'] { padding-left:0!important; padding-right:0!important; }
        .dataTables_wrapper .dataTables_scroll, .dataTables_wrapper .dataTables_scrollHead, .dataTables_wrapper .dataTables_scrollBody { width:100%!important; }
        .dataTables_wrapper .dataTables_scrollHeadInner, .dataTables_wrapper .dataTables_scrollHeadInner table, .dataTables_wrapper .dataTables_scrollBody table { width:100%!important; }
        table.dataTable { width:100%!important; max-width:100%!important; margin:0!important; table-layout:auto!important; border-collapse:separate!important; }
        table.dataTable thead th { color:#fff!important; background:#17324D!important; border-bottom:3px solid #35B6AC!important; font-size:10px; padding:12px 10px!important; text-align:center!important; vertical-align:middle!important; white-space:normal!important; }
        table.dataTable tbody td { padding:11px 10px!important; border-bottom:1px solid #EDF1F4!important; text-align:center!important; vertical-align:middle!important; white-space:normal!important; overflow-wrap:anywhere; }
        table.dataTable tbody tr:nth-child(even) td { background:#F7FAFC!important; }
        table.dataTable tbody tr:hover td { background:#EDF8F8!important; }
        .dataTables_filter input,.dataTables_length select { border:1px solid #DCE6EC!important; border-radius:8px!important; padding:6px 9px!important; }
        .dataTables_wrapper .dataTables_info { color:#82929D!important; padding-top:12px!important; }
        .dataTables_wrapper .dataTables_paginate { padding-top:7px!important; }
        .hc-top-actions .btn { min-height:35px; }
        .hc-quick-actions { display:flex; flex-wrap:wrap; gap:9px; margin:0 0 18px; }
        .hc-report-actions { display:flex; flex-wrap:wrap; align-items:end; gap:9px; }
        .hc-empty-state { display:flex; align-items:flex-start; gap:13px; padding:16px 18px; margin:0 0 17px; border:1px solid #D8EAF2; border-left:4px solid #35B6AC; border-radius:12px; background:#F0F8FA; color:#315F78; }
        .hc-empty-state > .fa { font-size:19px; color:#167D91; margin-top:2px; }
        .hc-empty-state strong { display:block; color:#17324D; font-size:12px; margin-bottom:4px; }
        .hc-empty-state p { margin:0; color:#68818F; font-size:11px; line-height:1.6; }
        .hc-patient-summary { display:grid; grid-template-columns:repeat(4,minmax(0,1fr)); gap:10px; }
        .hc-patient-field { min-width:0; padding:13px; border:1px solid #E3EBF0; border-radius:11px; background:#F8FBFC; }
        .hc-patient-field span { display:block; color:#82929D; font-size:9px; font-weight:700; text-transform:uppercase; letter-spacing:.4px; margin-bottom:5px; }
        .hc-patient-field strong { display:block; color:#17324D; font-size:12px; overflow-wrap:anywhere; }
        .hc-calendar-grid { display:grid; grid-template-columns:repeat(7,minmax(0,1fr)); gap:7px; }
        .hc-calendar-weekday { padding:8px 3px; color:#718795; text-align:center; font-size:10px; font-weight:800; text-transform:uppercase; }
        .hc-calendar-day { min-height:74px; padding:9px 7px; border:1px solid #E3EBF0; border-radius:10px; background:#FBFCFD; }
        .hc-calendar-day.has-events { border-color:#B9E1DD; background:#F0FAF8; }
        .hc-calendar-day.is-selected { outline:2px solid #167D91; outline-offset:1px; background:#EAF5F7; }
        .hc-calendar-day.is-empty { min-height:0; border:0; background:transparent; }
        .hc-calendar-number { color:#17324D; font-size:13px; font-weight:800; }
        .hc-calendar-count { display:inline-block; margin-top:9px; padding:4px 6px; border-radius:6px; color:#176B61; background:#DDF3EE; font-size:9px; font-weight:800; }
        .hc-calendar-empty { margin-top:10px; color:#A0ADB5; font-size:9px; }
        .hc-calendar-month { margin-bottom:10px; color:#17324D; font-size:13px; font-weight:800; text-transform:capitalize; }
        @media(max-width:1050px) { .hc-sidebar { width:225px; flex-basis:225px; } .hc-content { padding:21px; } .hc-kpi-grid { grid-template-columns:repeat(2,minmax(0,1fr)); } }
        @media(max-width:760px) {
          .hc-shell { display:block; width:100%; margin:0; border:0; border-radius:0; overflow:visible; }
          .hc-sidebar { position:fixed; z-index:1000; left:0; right:0; bottom:0; top:auto; display:flex; flex-direction:row; align-items:center; width:100%; height:76px; min-height:0; padding:6px 8px; overflow-x:auto; overflow-y:hidden; white-space:nowrap; border:0; border-top:2px solid #35B6AC; border-radius:15px 15px 0 0; background:rgba(18,42,64,.98); box-shadow:0 -8px 25px rgba(16,40,61,.16); }
          .hc-brand,.hc-menu-label,.hc-sidebar-footer { display:none!important; }
          .hc-nav-btn { display:flex!important; flex:0 0 82px; flex-direction:column!important; align-items:center!important; justify-content:center!important; gap:4px!important; width:82px!important; min-height:62px; margin:0 2px!important; padding:5px!important; border:1px solid transparent!important; border-top:2px solid transparent!important; border-left:0!important; border-radius:9px!important; font-size:9px!important; text-align:center!important; }
          .hc-nav-btn .fa { width:auto; font-size:15px; }
          .hc-nav-btn.active { border-top-color:#35B6AC!important; border-left:0!important; }
          .hc-main { min-height:100vh; padding-bottom:78px; }
          .hc-topbar { position:relative; flex-wrap:wrap; padding:12px 14px; }
          .hc-content { padding:16px 13px 95px; }
          .hc-hero { padding:22px; }
          .hc-hero h2 { font-size:21px; }
          .hc-grid-2 { grid-template-columns:1fr; }
          .hc-patient-summary { grid-template-columns:repeat(2,minmax(0,1fr)); }
          .hc-calendar-day { min-height:62px; padding:7px 5px; }
          .hc-calendar-count { font-size:8px; padding:3px 4px; }
          .hc-user-chip { display:none; }
        }
        @media(max-width:480px) { .hc-kpi-grid { grid-template-columns:repeat(2,minmax(0,1fr)); gap:8px; } .hc-kpi { min-height:94px; padding:11px; gap:8px; } .hc-kpi-icon { width:34px; height:34px; flex-basis:34px; font-size:14px; } .hc-kpi-value { font-size:22px; } .hc-kpi-label { font-size:9px; } .hc-top-title { font-size:12px; } .hc-top-actions { width:100%; justify-content:space-between; } .hc-card { padding:14px; } .hc-patient-summary { grid-template-columns:1fr 1fr; gap:7px; } .hc-patient-field { padding:9px; } .hc-calendar-grid { gap:3px; } .hc-calendar-weekday { font-size:8px; } .hc-calendar-day { min-height:54px; padding:5px 3px; } .hc-calendar-number { font-size:11px; } .hc-calendar-empty { font-size:8px; margin-top:7px; } }
        @media(prefers-reduced-motion:reduce) { *,*::before,*::after { transition:none!important; scroll-behavior:auto!important; } }
      "))
    ),
    shiny::div(
      class = "hc-shell",
      shiny::tags$aside(
        class = "hc-sidebar",
        shiny::div(
          class = "hc-brand",
          shiny::div(class = "hc-brand-mark", "HC"),
          shiny::div(shiny::div(class = "hc-brand-name", "HOSPITAL CARE"),
                     shiny::div(class = "hc-brand-caption", "Gesti\u00f3n hospitalaria"))
        ),
        shiny::div(class = "hc-menu-label", paste("Menú", etiqueta_rol(usuario_actual$Rol))),
        nav_boton("nav_inicio", "Panel principal", "dashboard", "inicio", pagina_actual),
        if (usuario_actual$Rol %in% c("ADMINISTRADOR", "RECEPCIONISTA", "MEDICO")) nav_boton("nav_pacientes", if (usuario_actual$Rol == "MEDICO") "Mis pacientes" else "Pacientes", "users", "pacientes", pagina_actual),
        if (usuario_actual$Rol %in% c("ADMINISTRADOR", "RECEPCIONISTA")) nav_boton("nav_registrar_paciente", "Registrar paciente", "user-plus", "registrar_paciente", pagina_actual),
        if (usuario_actual$Rol %in% c("ADMINISTRADOR", "RECEPCIONISTA")) nav_boton("nav_medicos", "Médicos", "user-md", "medicos", pagina_actual),
        if (usuario_actual$Rol %in% c("ADMINISTRADOR", "RECEPCIONISTA")) nav_boton("nav_especialidades", "Especialidades", "heartbeat", "especialidades", pagina_actual),
        if (usuario_actual$Rol %in% c("ADMINISTRADOR", "RECEPCIONISTA", "MEDICO")) nav_boton("nav_citas", if (usuario_actual$Rol == "MEDICO") "Mis citas" else "Citas médicas", "calendar", "citas", pagina_actual),
        if (usuario_actual$Rol %in% c("ADMINISTRADOR", "RECEPCIONISTA")) nav_boton("nav_registrar_cita", "Registrar cita", "plus-circle", "registrar_cita", pagina_actual),
        if (usuario_actual$Rol %in% c("ADMINISTRADOR", "MEDICO")) nav_boton("nav_diagnosticos", "Diagnósticos", "file-text", "diagnosticos", pagina_actual),
        if (usuario_actual$Rol %in% c("ADMINISTRADOR", "RECEPCIONISTA", "MEDICO")) nav_boton("nav_reportes", "Reportes", "bar-chart", "reportes", pagina_actual),
        if (usuario_actual$Rol == "ADMINISTRADOR") nav_boton("nav_usuarios", "Usuarios y permisos", "user-shield", "usuarios", pagina_actual),
        if (usuario_actual$Rol == "ADMINISTRADOR") nav_boton("nav_historial", "Historial de actividad", "history", "historial", pagina_actual),
        if (usuario_actual$Rol == "ADMINISTRADOR") nav_boton("nav_respaldos", "Copias de seguridad", "database", "respaldos", pagina_actual),
        nav_boton("nav_cambiar_clave", "Cambiar contraseña", "key", "cambiar_clave", pagina_actual),

        shiny::div(class = "hc-sidebar-footer",
                   shiny::strong("PLATAFORMA ACADEMICA"), shiny::br(),
                   "SQL Server + RStudio + Shiny", shiny::br(),
                   "Base: ", NOMBRE_BASE_DATOS)
      ),
      shiny::tags$main(
        class = "hc-main",
        shiny::tags$header(
          class = "hc-topbar",
          shiny::div(
            shiny::div(class = "hc-top-title", "Sistema Integral de Gestion Hospitalaria"),
            shiny::div(class = "hc-top-subtitle", shiny::textOutput("ultima_actualizacion", inline = TRUE))
          ),
          shiny::div(
            class = "hc-top-actions",
            shiny::div(class = "hc-user-chip",
                       shiny::div(class = "hc-user-avatar", shiny::icon("user")),
                       shiny::div(shiny::div(class = "hc-user-name", usuario_actual$NombreCompleto),
                                  shiny::div(class = "hc-user-role", etiqueta_rol(usuario_actual$Rol)))),
            shiny::uiOutput("estado_conexion"),
            shiny::actionButton("actualizar_datos", "Actualizar", icon = shiny::icon("refresh"), class = "btn-default"),
            shiny::actionButton("ir_cambiar_clave", "Contraseña", icon = shiny::icon("key"), class = "btn-default"),
            shiny::actionButton("cerrar_sesion", "Salir", icon = shiny::icon("sign-out"), class = "btn-default")
          )
        ),
        shiny::div(class = "hc-content", shiny::uiOutput("contenido_pagina")),
        shiny::div(class = "hc-footer", "HOSPITAL CARE | Sistema de gestion hospitalaria | SQL Server + RStudio + Shiny")
      )
    )
  )
}

# 5. INTERFAZ DE LA APLICACION -------------------------------------
ui <- shiny::fluidPage(
  shiny::tags$head(
    shiny::tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
    shiny::tags$script(shiny::HTML("\n      (function () {\n        function focusLoginUserIfNeeded() {\n          var userInput = document.getElementById('login_usuario');\n          if (userInput && document.activeElement === document.body) userInput.focus();\n        }\n        function startLoginFocusObserver() {\n          focusLoginUserIfNeeded();\n          if (document.body) {\n            var focusObserver = new MutationObserver(focusLoginUserIfNeeded);\n            focusObserver.observe(document.body, { childList: true, subtree: true });\n          }\n        }\n        if (document.readyState === 'loading') {\n          document.addEventListener('DOMContentLoaded', startLoginFocusObserver);\n        } else {\n          startLoginFocusObserver();\n        }\n\n        document.addEventListener('keydown', function (event) {\n          var target = event.target;\n          if (!target || !target.closest || !target.closest('.hc-login-form')) return;\n\n          var form = target.closest('.hc-login-form');\n          var ids = ['login_usuario', 'login_clave', 'login_servidor', 'login_ingresar'];\n          var controls = ids.map(function (id) { return form.querySelector('#' + id); })\n                            .filter(function (element) { return element !== null; });\n\n          if (event.key === 'ArrowDown' || event.key === 'ArrowUp') {\n            var index = controls.indexOf(target);\n            if (index !== -1 && controls.length > 0) {\n              event.preventDefault();\n              var direction = event.key === 'ArrowDown' ? 1 : -1;\n              var nextIndex = (index + direction + controls.length) % controls.length;\n              controls[nextIndex].focus();\n            }\n          }\n\n          if (event.key === 'Enter') {\n            var button = form.querySelector('#login_ingresar');\n            if (button) {\n              event.preventDefault();\n              button.click();\n            }\n          }\n        });\n      })();\n    "))
  ),
  shiny::uiOutput("interfaz")
)

# 6. SERVIDOR ------------------------------------------------------
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0 || is.na(x[1])) y else x

server <- function(input, output, session) {
  autenticado <- shiny::reactiveVal(FALSE)
  conexion <- shiny::reactiveVal(NULL)
  usuario_actual <- shiny::reactiveVal(NULL)
  usuarios_refresh <- shiny::reactiveVal(0L)
  auditoria_refresh <- shiny::reactiveVal(0L)
  respaldos_refresh <- shiny::reactiveVal(0L)
  mensaje_respaldo <- shiny::reactiveVal(NULL)
  mensaje_usuario <- shiny::reactiveVal(NULL)
  mensaje_cambio_clave <- shiny::reactiveVal(NULL)
  pagina <- shiny::reactiveVal("inicio")
  datos_cache <- shiny::reactiveVal(NULL)
  ultima_carga <- shiny::reactiveVal(NULL)
  error_login <- shiny::reactiveVal("")
  login_error_id <- shiny::reactiveVal(0L)
  mostrar_error_login <- function(mensaje) {
    nuevo_id <- shiny::isolate(login_error_id()) + 1L
    login_error_id(nuevo_id)
    error_login(as.character(mensaje))
    # El mensaje de acceso se limpia automaticamente despues de un segundo.
    later::later(function() {
      if (identical(shiny::isolate(login_error_id()), nuevo_id)) {
        error_login("")
      }
    }, delay = 1)
    invisible(TRUE)
  }
  mensaje_paciente <- shiny::reactiveVal(NULL)
  mensaje_cita <- shiny::reactiveVal(NULL)

  cerrar_conexion <- function() {
    # Esta funcion tambien se ejecuta desde onSessionEnded(), fuera de un
    # consumidor reactivo. isolate() permite leer la conexion sin intentar
    # registrar una dependencia reactiva en ese callback.
    con <- shiny::isolate(conexion())
    if (es_conexion_valida(con)) {
      try(DBI::dbDisconnect(con), silent = TRUE)
    }
    conexion(NULL)
    invisible(TRUE)
  }

  # Registra eventos sin guardar contraseñas ni datos clínicos sensibles.
  # Si el historial falla, la operación principal no se revierte ni se presenta como fallida.
  registrar_auditoria <- function(accion, modulo, descripcion, referencia = NULL,
                                  resultado = "EXITOSO", con_override = NULL,
                                  cuenta_override = NULL, usuario_forzado = NULL,
                                  rol_forzado = NULL) {
    con <- if (!is.null(con_override)) con_override else shiny::isolate(conexion())
    if (!es_conexion_valida(con)) return(FALSE)

    cuenta <- if (!is.null(cuenta_override)) cuenta_override else shiny::isolate(usuario_actual())
    id_usuario <- NA_integer_
    usuario_evento <- if (!is.null(usuario_forzado)) as.character(usuario_forzado) else if (!is.null(cuenta)) as.character(cuenta$Usuario) else "sistema"
    nombre_evento <- if (!is.null(cuenta)) as.character(cuenta$NombreCompleto) else NA_character_
    rol_evento <- if (!is.null(rol_forzado)) as.character(rol_forzado) else if (!is.null(cuenta)) as.character(cuenta$Rol) else "SISTEMA"
    if (!is.null(cuenta) && !is.null(cuenta$ID_Usuario) && length(cuenta$ID_Usuario) == 1 && !is.na(cuenta$ID_Usuario)) {
      id_usuario <- as.integer(cuenta$ID_Usuario)
    }
    referencia_sql <- if (is.null(referencia) || length(referencia) == 0 || is.na(referencia[1]) || !nzchar(as.character(referencia[1]))) NA_character_ else substr(as.character(referencia[1]), 1, 60)

    registrado <- tryCatch({
      DBI::dbExecute(con,
        "INSERT INTO dbo.AuditoriaSistema (ID_Usuario, Usuario, NombreCompleto, Rol, Accion, Modulo, Descripcion, Referencia, Resultado) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?);",
        params = list(id_usuario, substr(usuario_evento, 1, 40), nombre_evento, substr(rol_evento, 1, 20),
                      substr(as.character(accion), 1, 60), substr(as.character(modulo), 1, 50),
                      substr(as.character(descripcion), 1, 500), referencia_sql, as.character(resultado)))
      TRUE
    }, error = function(e) {
      message("Hospital Care - no se pudo guardar el evento de auditoria: ", conditionMessage(e))
      FALSE
    })
    if (isTRUE(registrado)) auditoria_refresh(shiny::isolate(auditoria_refresh()) + 1L)
    isTRUE(registrado)
  }

  tiene_permiso <- function(pagina_destino) {
    activo <- usuario_actual()
    if (is.null(activo)) return(FALSE)
    permitidas <- permisos_por_rol[[as.character(activo$Rol)]]
    !is.null(permitidas) && pagina_destino %in% permitidas
  }

  actualizar_cache <- function(mostrar_mensaje = FALSE) {
    con <- conexion()
    if (is.null(con) || !DBI::dbIsValid(con)) stop("La conexion con SQL Server no esta activa.")
    nuevos_datos <- leer_datos_hospital(con, usuario_actual())
    datos_cache(nuevos_datos)
    ultima_carga(Sys.time())
    if (isTRUE(mostrar_mensaje)) {
      shiny::showNotification("Informacion actualizada desde SQL Server.", type = "message", duration = 4)
    }
    invisible(nuevos_datos)
  }

  datos_hospital <- shiny::reactive({
    shiny::req(autenticado(), !is.null(datos_cache()))
    datos_cache()
  })

  output$interfaz <- shiny::renderUI({
    if (isTRUE(autenticado())) pantalla_dashboard(pagina(), usuario_actual()) else pantalla_login()
  })

  output$login_mensaje <- shiny::renderUI({
    msg <- error_login()
    if (!nzchar(msg)) return(NULL)
    shiny::div(class = "hc-message hc-message-error", role = "alert", msg)
  })

  shiny::observeEvent(input$login_ingresar, {
    error_login("")
    usuario <- trimws(as.character(input$login_usuario %||% ""))
    clave <- as.character(input$login_clave %||% "")
    servidor <- trimws(as.character(input$login_servidor %||% SERVIDOR_PREDETERMINADO))

    if (!nzchar(usuario) || !nzchar(clave) || !nzchar(servidor)) {
      mostrar_error_login("Completa usuario, contraseña y servidor SQL Server.")
      return()
    }

    con_nueva <- NULL
    tryCatch({
      con_nueva <- conectar_sql(servidor)
      DBI::dbGetQuery(con_nueva, "SELECT DB_NAME() AS BaseDatos;")
      tabla_auditoria_existe <- DBI::dbGetQuery(con_nueva,
        "SELECT CASE WHEN OBJECT_ID('dbo.AuditoriaSistema', 'U') IS NULL THEN 0 ELSE 1 END AS Existe;")$Existe[1]
      if (as.integer(tabla_auditoria_existe) != 1L) {
        stop("No existe dbo.AuditoriaSistema. Ejecuta primero 03_Fase3_Auditoria.sql en SSMS.")
      }
      tabla_existe <- DBI::dbGetQuery(con_nueva,
        "SELECT CASE WHEN OBJECT_ID('dbo.UsuarioSistema', 'U') IS NULL THEN 0 ELSE 1 END AS Existe;")$Existe[1]
      if (as.integer(tabla_existe) != 1L) {
        stop("No existe dbo.UsuarioSistema. Ejecuta primero el archivo 01_Fase2_Usuarios.sql en SSMS.")
      }

      cuenta <- DBI::dbGetQuery(con_nueva,
        "SELECT TOP 1 ID_Usuario, Usuario, NombreCompleto, PasswordHash, Rol, ID_Medico, Activo, DebeCambiarClave FROM dbo.UsuarioSistema WHERE Usuario = ?;",
        params = list(usuario))

      if (nrow(cuenta) != 1L || !isTRUE(as.logical(cuenta$Activo[1]))) {
        stop("Usuario o contraseña incorrectos, o cuenta inactiva.")
      }
      if (!cuenta$Rol[1] %in% ROLES_SISTEMA) stop("El perfil de usuario no está reconocido.")
      if (!isTRUE(tryCatch(sodium::password_verify(cuenta$PasswordHash[1], clave), error = function(e) FALSE))) {
        stop("Usuario o contraseña incorrectos.")
      }
      if (identical(as.character(cuenta$Rol[1]), "MEDICO") &&
          (is.na(cuenta$ID_Medico[1]) || !nzchar(as.character(cuenta$ID_Medico[1])))) {
        stop("La cuenta médica no tiene un médico vinculado. Solicita al administrador que la revise.")
      }

      DBI::dbExecute(con_nueva,
        "UPDATE dbo.UsuarioSistema SET UltimoAcceso = SYSDATETIME() WHERE ID_Usuario = ?;",
        params = list(as.integer(cuenta$ID_Usuario[1])))

      datos_iniciales <- leer_datos_hospital(con_nueva, cuenta)
      cerrar_conexion()
      conexion(con_nueva)
      cuenta_actual <- list(
        ID_Usuario = as.integer(cuenta$ID_Usuario[1]),
        Usuario = as.character(cuenta$Usuario[1]),
        NombreCompleto = as.character(cuenta$NombreCompleto[1]),
        Rol = as.character(cuenta$Rol[1]),
        ID_Medico = if (is.na(cuenta$ID_Medico[1])) NA_character_ else as.character(cuenta$ID_Medico[1]),
        DebeCambiarClave = isTRUE(as.logical(cuenta$DebeCambiarClave[1]))
      )
      usuario_actual(cuenta_actual)
      datos_cache(datos_iniciales)
      ultima_carga(Sys.time())
      autenticado(TRUE)
      pagina(if (isTRUE(as.logical(cuenta$DebeCambiarClave[1]))) "cambiar_clave" else "inicio")
      audit_ok <- registrar_auditoria("INICIO_SESION", "ACCESO", "Inicio de sesion correcto.", cuenta_actual$Usuario,
                                      con_override = con_nueva, cuenta_override = cuenta_actual)
      if (!audit_ok) shiny::showNotification("Ingreso correcto, pero no se pudo guardar el evento en auditoria.", type = "warning", duration = 7)
      shiny::showNotification(paste("Bienvenido/a", cuenta$NombreCompleto[1]), type = "message", duration = 4)
    }, error = function(e) {
      if (es_conexion_valida(con_nueva)) {
        try(registrar_auditoria("INICIO_SESION_FALLIDO", "ACCESO", paste("Intento de acceso no valido para", usuario),
                                usuario, resultado = "FALLIDO", con_override = con_nueva,
                                usuario_forzado = usuario, rol_forzado = "NO_AUTENTICADO"), silent = TRUE)
        try(DBI::dbDisconnect(con_nueva), silent = TRUE)
      }
      mostrar_error_login(conditionMessage(e))
    })
  }, ignoreInit = TRUE)

  session$onSessionEnded(function() {
    cuenta_fin <- shiny::isolate(usuario_actual())
    if (!is.null(cuenta_fin)) {
      try(registrar_auditoria("CIERRE_SESION", "ACCESO", "La sesion finalizo o se cerro el navegador.",
                              cuenta_fin$Usuario, cuenta_override = cuenta_fin), silent = TRUE)
    }
    cerrar_conexion()
  })

  shiny::observeEvent(input$cerrar_sesion, {
    if (!is.null(usuario_actual())) {
      registrar_auditoria("CIERRE_SESION", "ACCESO", "El usuario cerro su sesion.", usuario_actual()$Usuario)
    }
    cerrar_conexion()
    datos_cache(NULL)
    usuario_actual(NULL)
    autenticado(FALSE)
    pagina("inicio")
    error_login("")
  }, ignoreInit = TRUE)

  # Actualizacion automatica cada 15 segundos mientras la sesion esta activa.
  shiny::observe({
    shiny::req(autenticado())
    shiny::invalidateLater(INTERVALO_ACTUALIZACION, session)
    if (isTRUE(usuario_actual()$DebeCambiarClave) || pagina() %in% c("registrar_paciente", "registrar_cita", "usuarios", "cambiar_clave")) return()
    tryCatch(actualizar_cache(FALSE), error = function(e) {
      shiny::showNotification(paste("No se pudieron actualizar los datos:", conditionMessage(e)),
                              type = "warning", duration = 6)
    })
  })

  shiny::observeEvent(input$actualizar_datos, {
    shiny::req(autenticado())
    tryCatch(actualizar_cache(TRUE), error = function(e) {
      shiny::showNotification(paste("Error al actualizar:", conditionMessage(e)), type = "error", duration = 8)
    })
  }, ignoreInit = TRUE)

  output$estado_conexion <- shiny::renderUI({
    if (isTRUE(autenticado()) && es_conexion_valida(conexion())) {
      shiny::div(class = "hc-status", shiny::span(class = "hc-status-dot"), "SQL Server conectado")
    } else {
      shiny::div(class = "hc-status", "Sin conexion")
    }
  })

  output$ultima_actualizacion <- shiny::renderText({
    if (is.null(ultima_carga())) "Esperando datos" else paste("Ultima actualizacion:", format(ultima_carga(), "%d/%m/%Y %H:%M:%S"))
  })

  # Navegacion lateral.
  mapa_navegacion <- c(
    nav_inicio = "inicio",
    nav_pacientes = "pacientes",
    nav_registrar_paciente = "registrar_paciente",
    nav_medicos = "medicos",
    nav_especialidades = "especialidades",
    nav_citas = "citas",
    nav_registrar_cita = "registrar_cita",
    nav_diagnosticos = "diagnosticos",
    nav_reportes = "reportes",
    nav_usuarios = "usuarios",
    nav_historial = "historial",
    nav_respaldos = "respaldos",
    nav_cambiar_clave = "cambiar_clave"
  )
  registrar_observador_navegacion <- function(id_local) {
    pagina_local <- unname(mapa_navegacion[[id_local]])
    shiny::observeEvent(input[[id_local]], {
      shiny::req(autenticado())
      if (isTRUE(usuario_actual()$DebeCambiarClave) && pagina_local != "cambiar_clave") {
        shiny::showNotification("Debes cambiar tu contraseña temporal antes de continuar.", type = "warning")
        pagina("cambiar_clave")
        return()
      }
      if (!tiene_permiso(pagina_local)) {
        shiny::showNotification("Tu perfil no tiene permiso para abrir este módulo.", type = "error")
        return()
      }
      pagina(pagina_local)
    }, ignoreInit = TRUE)
  }
  invisible(lapply(names(mapa_navegacion), registrar_observador_navegacion))

  shiny::observeEvent(input$acceso_rapido_pacientes, {
    shiny::req(autenticado())
    if (tiene_permiso("pacientes")) pagina("pacientes")
  }, ignoreInit = TRUE)
  shiny::observeEvent(input$acceso_rapido_registrar_paciente, {
    shiny::req(autenticado())
    if (tiene_permiso("registrar_paciente")) pagina("registrar_paciente")
  }, ignoreInit = TRUE)
  shiny::observeEvent(input$acceso_rapido_cita, {
    shiny::req(autenticado())
    if (tiene_permiso("registrar_cita")) pagina("registrar_cita")
  }, ignoreInit = TRUE)
  shiny::observeEvent(input$ir_cambiar_clave, {
    shiny::req(autenticado())
    pagina("cambiar_clave")
  }, ignoreInit = TRUE)

  shiny::observeEvent(input$limpiar_filtros, {
    shiny::req(autenticado())
    shiny::updateSelectInput(session, "filtro_estado", selected = "Todos")
    shiny::updateSelectInput(session, "filtro_especialidad", selected = "Todas")
    shiny::updateSelectInput(session, "filtro_medico", selected = "Todos")
    shiny::updateDateRangeInput(session, "filtro_fechas", start = Sys.Date() - 30, end = Sys.Date() + 365)
  }, ignoreInit = TRUE)

  # 6.1 Indicadores principales.
  output$kpi_pacientes <- shiny::renderUI({
    d <- datos_hospital()
    kpi_tarjeta(nrow(d$pacientes), "Pacientes", "Registros en SQL Server", "users", "blue")
  })
  output$kpi_medicos <- shiny::renderUI({
    d <- datos_hospital()
    kpi_tarjeta(nrow(d$medicos), "M\u00e9dicos", "Personal registrado", "user-md", "teal")
  })
  output$kpi_citas <- shiny::renderUI({
    d <- datos_hospital()
    kpi_tarjeta(nrow(d$citas), "Citas totales", "Citas registradas", "calendar", "violet")
  })
  output$kpi_programadas <- shiny::renderUI({
    d <- datos_hospital()
    total <- sum(d$citas$Estado == "Programada", na.rm = TRUE)
    kpi_tarjeta(total, "Programadas", "Pendientes de atencion", "clock-o", "gold")
  })
  output$kpi_hoy <- shiny::renderUI({
    d <- datos_hospital()
    total <- if (nrow(d$citas) == 0) 0L else sum(as.Date(d$citas$Fecha) == Sys.Date(), na.rm = TRUE)
    kpi_tarjeta(total, "Citas de hoy", "Atenciones para la fecha actual", "calendar-check-o", "teal")
  })
  output$kpi_canceladas <- shiny::renderUI({
    d <- datos_hospital()
    total <- sum(d$citas$Estado == "Cancelada", na.rm = TRUE)
    kpi_tarjeta(total, "Canceladas", "Citas con estado cancelado", "ban", "gold")
  })

  # 6.2 Contenido dinamico por modulo.
  output$contenido_pagina <- shiny::renderUI({
    d <- datos_hospital()
    if (!tiene_permiso(pagina())) {
      return(shiny::div(class = "hc-card", "Tu perfil no tiene permiso para visualizar este módulo."))
    }
    if (isTRUE(usuario_actual()$DebeCambiarClave) && !identical(pagina(), "cambiar_clave")) {
      return(shiny::div(class = "hc-card", "Debes cambiar tu contraseña temporal para continuar."))
    }
    if (identical(pagina(), "cambiar_clave")) {
      return(shiny::tagList(
        encabezado_pagina("Cambiar contraseña", "Actualiza tu clave de acceso. La contraseña se guarda como hash en SQL Server."),
        shiny::div(class = "hc-form-card",
          shiny::passwordInput("clave_actual", "Contraseña actual", placeholder = "Ingresa tu contraseña actual"),
          shiny::passwordInput("clave_nueva", "Nueva contraseña", placeholder = "Mínimo 10 caracteres, mayúscula, minúscula y número"),
          shiny::passwordInput("clave_confirmar", "Confirmar nueva contraseña", placeholder = "Repite la nueva contraseña"),
          shiny::actionButton("guardar_nueva_clave", "Actualizar contraseña", icon = shiny::icon("key"), class = "btn-primary"),
          shiny::uiOutput("mensaje_cambio_clave")
        )
      ))
    }
    switch(
      pagina(),
      inicio = shiny::tagList(
        shiny::div(class = "hc-hero",
                   shiny::div(class = "hc-hero-kicker", "Centro de control hospitalario"),
                   shiny::h2("Bienvenido a Hospital Care"),
                   shiny::p("Administra la informacion de pacientes, personal medico y citas desde una sola plataforma conectada a SQL Server.")),
        if (nrow(d$pacientes) == 0) {
          shiny::div(class = "hc-empty-state",
            shiny::icon("info-circle"),
            shiny::div(
              shiny::tags$strong(if (usuario_actual()$Rol == "MEDICO") "Aún no tienes pacientes asociados" else "Hospital Care está listo para comenzar"),
              shiny::p(if (usuario_actual()$Rol == "MEDICO") "Cuando se programen citas vinculadas a tu cuenta, los pacientes asignados aparecerán aquí." else "No hay pacientes registrados. Puedes comenzar creando el primer registro; los datos se guardarán directamente en SQL Server.")
            )
          )
        } else if (nrow(d$citas) == 0) {
          shiny::div(class = "hc-empty-state",
            shiny::icon("calendar"),
            shiny::div(
              shiny::tags$strong("Todavía no hay citas programadas"),
              shiny::p("Los pacientes y el personal médico están disponibles. Cuando registres la primera cita, el calendario y los indicadores mostrarán la actividad.")
            )
          )
        },
        if (usuario_actual()$Rol %in% c("ADMINISTRADOR", "RECEPCIONISTA")) {
          shiny::div(class = "hc-quick-actions",
            shiny::actionButton("acceso_rapido_pacientes", "Ver pacientes", icon = shiny::icon("users"), class = "btn-default"),
            shiny::actionButton("acceso_rapido_registrar_paciente", if (nrow(d$pacientes) == 0) "Registrar primer paciente" else "Registrar paciente", icon = shiny::icon("user-plus"), class = "btn-default"),
            if (nrow(d$pacientes) > 0) shiny::actionButton("acceso_rapido_cita", "Programar cita", icon = shiny::icon("calendar-plus-o"), class = "btn-primary")
          )
        } else {
          shiny::div(class = "hc-message hc-message-info", "Vista personalizada de tus citas y pacientes asignados.")
        },
        shiny::div(class = "hc-kpi-grid",
                   shiny::uiOutput("kpi_pacientes"), shiny::uiOutput("kpi_medicos"),
                   shiny::uiOutput("kpi_citas"), shiny::uiOutput("kpi_programadas"),
                   shiny::uiOutput("kpi_hoy"), shiny::uiOutput("kpi_canceladas")),
        shiny::div(class = "hc-grid-2",
                   panel_tarjeta("Citas por especialidad", "Distribucion de las citas registradas.", shiny::plotOutput("grafico_especialidad", height = "260px")),
                   panel_tarjeta("Estado de las citas", "Resumen de citas programadas, atendidas y canceladas.", shiny::plotOutput("grafico_estado", height = "260px"))),
        panel_tarjeta("Ultimas citas registradas", "Informacion consultada directamente desde la base de datos.", DT::DTOutput("tabla_inicio"))
      ),
      pacientes = shiny::tagList(
        encabezado_pagina("Gesti\u00f3n de pacientes", "Consulta el directorio y selecciona un registro para revisar su ficha integral."),
        panel_tarjeta("Directorio de pacientes", "Selecciona una fila para consultar los datos y la actividad relacionada.", DT::DTOutput("tabla_pacientes")),
        panel_tarjeta("Ficha integral del paciente", "Datos generales del paciente seleccionado.", shiny::uiOutput("ficha_paciente")),
        shiny::div(class = "hc-grid-2",
          panel_tarjeta("Citas relacionadas", "Agenda vinculada al paciente seleccionado.", DT::DTOutput("ficha_citas")),
          panel_tarjeta("Diagnósticos relacionados", "Diagnósticos asociados a sus citas.", DT::DTOutput("ficha_diagnosticos"))
        )
      ),
      registrar_paciente = shiny::tagList(
        encabezado_pagina("Registrar paciente", "Agrega un nuevo paciente y guarda sus datos directamente en SQL Server."),
        shiny::div(class = "hc-form-card",
                   shiny::div(class = "hc-card-title", "Formulario de nuevo paciente"),
                   shiny::p(class = "hc-card-subtitle", "Completa los campos requeridos. El documento debe contener ocho digitos."),
                   shiny::textInput("paciente_id", "Codigo de paciente", value = siguiente_codigo_paciente(d$pacientes)),
                   shiny::fluidRow(
                     shiny::column(6, shiny::textInput("paciente_nombres", "Nombres", placeholder = "Nombres del paciente")),
                     shiny::column(6, shiny::textInput("paciente_apellidos", "Apellidos", placeholder = "Apellidos del paciente"))
                   ),
                   shiny::fluidRow(
                     shiny::column(6, shiny::textInput("paciente_documento", "Documento de identidad", placeholder = "8 digitos")),
                     shiny::column(6, shiny::textInput("paciente_telefono", "Telefono", placeholder = "Numero de contacto"))
                   ),
                   shiny::actionButton("guardar_paciente", "Guardar paciente en SQL Server", icon = shiny::icon("save"), class = "btn-primary"),
                   shiny::uiOutput("mensaje_paciente")
        )
      ),
      medicos = shiny::tagList(
        encabezado_pagina("Gesti\u00f3n de m\u00e9dicos", "Consulta el personal medico registrado."),
        panel_tarjeta("Directorio medico", "Listado de medicos disponibles para la programacion de citas.", DT::DTOutput("tabla_medicos"))
      ),
      especialidades = shiny::tagList(
        encabezado_pagina("Especialidades", "Areas de atencion disponibles en el sistema hospitalario."),
        panel_tarjeta("Cat\u00e1logo de especialidades", "Informacion almacenada en SQL Server.", DT::DTOutput("tabla_especialidades"))
      ),
      citas = shiny::tagList(
        encabezado_pagina("Citas m\u00e9dicas", "Consulta y filtra la agenda de atencion hospitalaria."),
        shiny::fluidRow(
          shiny::column(3, shiny::selectInput("filtro_estado", "Estado de la cita", choices = c("Todos", "Programada", "Atendida", "Cancelada"), selected = "Todos")),
          shiny::column(3, shiny::selectInput("filtro_especialidad", "Especialidad", choices = c("Todas", as.character(d$especialidades$Nombre)), selected = "Todas")),
          shiny::column(3, shiny::selectInput("filtro_medico", "Medico", choices = c("Todos", unique(as.character(d$citas$Medico))), selected = "Todos")),
          shiny::column(3, shiny::dateRangeInput("filtro_fechas", "Rango de fechas", start = Sys.Date() - 30, end = Sys.Date() + 365, format = "yyyy-mm-dd"))
        ),
        panel_tarjeta("Agenda médica mensual", "Cada día muestra la cantidad de citas registradas en SQL Server.", shiny::tagList(
          shiny::fluidRow(
            shiny::column(6, shiny::dateInput("agenda_mes", "Mes de referencia", value = Sys.Date(), format = "yyyy-mm-dd")),
            shiny::column(6, shiny::dateInput("agenda_dia", "Consultar citas del día", value = Sys.Date(), format = "yyyy-mm-dd"))
          ),
          shiny::uiOutput("agenda_calendario"),
          shiny::div(class = "hc-small-note", "Selecciona una fecha en 'Consultar citas del día' para ver las atenciones programadas para ese día.")
        )),
        panel_tarjeta("Detalle de citas del día", "Listado de pacientes, médicos, especialidades y estados para la fecha seleccionada.", DT::DTOutput("tabla_agenda_dia")),
        shiny::div(class = "hc-quick-actions",
                   shiny::actionButton("limpiar_filtros", "Limpiar filtros", icon = shiny::icon("eraser"), class = "btn-default"),
                   if (usuario_actual()$Rol %in% c("ADMINISTRADOR", "RECEPCIONISTA")) shiny::actionButton("cancelar_cita", "Cancelar cita seleccionada", icon = shiny::icon("ban"), class = "btn-danger"),
                   if (usuario_actual()$Rol %in% c("ADMINISTRADOR", "MEDICO")) shiny::actionButton("marcar_atendida", "Marcar como atendida", icon = shiny::icon("check-circle"), class = "btn-primary")),
        shiny::div(class = "hc-small-note", "Selecciona primero una fila de la agenda para cambiar el estado de la cita."),
        panel_tarjeta("Agenda de citas", "Busca, ordena y filtra por paciente, medico, especialidad, estado o fecha.", DT::DTOutput("tabla_citas"))
      ),
      registrar_cita = {
        opciones_pacientes <- character(0)
        opciones_medicos <- character(0)
        opciones_especialidades <- character(0)

        if (nrow(d$pacientes) > 0) {
          etiquetas <- paste(d$pacientes$Nombres, d$pacientes$Apellidos,
                             "(", d$pacientes$ID_Paciente, ")")
          opciones_pacientes <- stats::setNames(d$pacientes$ID_Paciente, etiquetas)
        }
        if (nrow(d$medicos) > 0) {
          etiquetas <- paste(d$medicos$Nombres, d$medicos$Apellidos,
                             "(", d$medicos$ID_Medico, ")")
          opciones_medicos <- stats::setNames(d$medicos$ID_Medico, etiquetas)
        }
        if (nrow(d$especialidades) > 0) {
          etiquetas <- paste(d$especialidades$Nombre,
                             "(", d$especialidades$ID_Especialidad, ")")
          opciones_especialidades <- stats::setNames(d$especialidades$ID_Especialidad, etiquetas)
        }

        shiny::tagList(
          encabezado_pagina("Registrar una nueva cita", "Programa una atencion y guarda el registro directamente en SQL Server."),
          shiny::div(class = "hc-form-card",
                     shiny::div(class = "hc-card-title", "Formulario de programacion"),
                     shiny::p(class = "hc-card-subtitle", "Los campos se cargan desde las tablas de pacientes, medicos y especialidades."),
                     shiny::textInput("cita_id", "Codigo de cita", value = siguiente_codigo_cita(d$citas)),
                     shiny::selectInput("cita_paciente", "Paciente", choices = opciones_pacientes),
                     shiny::selectInput("cita_medico", "Medico", choices = opciones_medicos),
                     shiny::selectInput("cita_especialidad", "Especialidad", choices = opciones_especialidades),
                     shiny::fluidRow(
                       shiny::column(6, shiny::dateInput("cita_fecha", "Fecha de atencion", value = Sys.Date(), format = "yyyy-mm-dd", min = Sys.Date())),
                       shiny::column(6, shiny::textInput("cita_hora", "Hora (HH:MM)", value = "09:00", placeholder = "Ejemplo: 09:30"))
                     ),
                     shiny::actionButton("guardar_cita", "Guardar cita en SQL Server", icon = shiny::icon("calendar-plus-o"), class = "btn-primary"),
                     shiny::uiOutput("mensaje_cita"),
                     shiny::div(class = "hc-small-note", "Validaciones: codigo unico, paciente existente, medico disponible y hora en formato de 24 horas.")
          )
        )
      },
      diagnosticos = shiny::tagList(
        encabezado_pagina("Diagn\u00f3sticos", "Consulta los diagnosticos registrados y su relacion con las citas."),
        panel_tarjeta("Registro de diagnosticos", "Los diagnosticos se consultan desde dbo.Diagnostico.", DT::DTOutput("tabla_diagnosticos"))
      ),
      usuarios = shiny::tagList(
        encabezado_pagina("Usuarios y permisos", "Administra las cuentas que pueden ingresar a Hospital Care."),
        panel_tarjeta("Registrar nuevo usuario", "Las cuentas nuevas deberán cambiar su contraseña temporal en el primer ingreso.",
          shiny::tagList(
            shiny::fluidRow(
              shiny::column(6, shiny::textInput("nuevo_usuario", "Nombre de usuario", placeholder = "Ejemplo: recepcion01")),
              shiny::column(6, shiny::textInput("nuevo_nombre_completo", "Nombre completo", placeholder = "Nombre y apellidos"))
            ),
            shiny::fluidRow(
              shiny::column(6, shiny::selectInput("nuevo_rol", "Perfil de acceso", choices = c("Recepcionista" = "RECEPCIONISTA", "Médico" = "MEDICO", "Administrador" = "ADMINISTRADOR"))),
              shiny::column(6, shiny::selectInput("nuevo_medico_id", "Vincular con médico (solo perfil médico)", choices = c("No aplica" = "", stats::setNames(d$medicos$ID_Medico, paste(d$medicos$Nombres, d$medicos$Apellidos, "(", d$medicos$ID_Medico, ")")))))
            ),
            shiny::fluidRow(
              shiny::column(6, shiny::passwordInput("nueva_clave_usuario", "Contraseña temporal", placeholder = "Mínimo 10 caracteres")),
              shiny::column(6, shiny::passwordInput("confirmar_clave_usuario", "Confirmar contraseña", placeholder = "Repite la contraseña"))
            ),
            shiny::actionButton("crear_usuario", "Crear cuenta", icon = shiny::icon("user-plus"), class = "btn-primary"),
            shiny::uiOutput("mensaje_usuario")
          )
        ),
        panel_tarjeta("Directorio de usuarios", "No se muestran contraseñas ni hashes.", DT::DTOutput("tabla_usuarios"))
      ),
      historial = shiny::tagList(
        encabezado_pagina("Historial y auditoría", "Consulta las operaciones registradas por los usuarios de Hospital Care."),
        shiny::fluidRow(
          shiny::column(4, shiny::textInput("auditoria_usuario", "Buscar por usuario", placeholder = "Escribe un usuario")),
          shiny::column(4, shiny::selectInput("auditoria_accion", "Tipo de operación", choices = c("Todas" = "TODAS", "Inicio de sesión" = "INICIO_SESION", "Acceso fallido" = "INICIO_SESION_FALLIDO", "Cierre de sesión" = "CIERRE_SESION", "Registro de paciente" = "REGISTRO_PACIENTE", "Registro de cita" = "REGISTRO_CITA", "Cancelación de cita" = "CANCELACION_CITA", "Cita atendida" = "CITA_ATENDIDA", "Creación de usuario" = "CREACION_USUARIO", "Cambio de contraseña" = "CAMBIO_CONTRASENA"))),
          shiny::column(4, shiny::dateRangeInput("auditoria_fechas", "Periodo", start = Sys.Date() - 30, end = Sys.Date(), format = "yyyy-mm-dd"))
        ),
        shiny::div(class = "hc-quick-actions",
                   shiny::actionButton("actualizar_auditoria", "Actualizar historial", icon = shiny::icon("refresh"), class = "btn-default"),
                   shiny::downloadButton("descargar_auditoria", "Exportar CSV", icon = shiny::icon("download"), class = "btn-primary")),
        panel_tarjeta("Registro de actividad", "Se muestran hasta 1,000 eventos recientes. Las contraseñas nunca se almacenan en el historial.", DT::DTOutput("tabla_auditoria"))
      ),
      respaldos = shiny::tagList(
        encabezado_pagina("Copias de seguridad y recuperación", "Protege la base de datos hospitalaria mediante respaldos completos de SQL Server."),
        shiny::div(class = "hc-message hc-message-info",
          shiny::icon("info-circle"),
          "El respaldo .bak se crea en una carpeta del equipo servidor de SQL Server. La carpeta debe existir y la cuenta del servicio SQL Server debe tener permiso de escritura."
        ),
        panel_tarjeta("Crear respaldo completo", "SQL Server ejecutará el procedimiento almacenado, comprobará el respaldo y validará su integridad con RESTORE VERIFYONLY.",
          shiny::tagList(
            shiny::textInput("directorio_respaldo", "Carpeta de destino en el servidor SQL", value = DIRECTORIO_RESPALDOS_SQL,
                             placeholder = "Ejemplo: C:\\SQLBackups"),
            shiny::div(class = "hc-small-note", "Usa una ruta local absoluta del servidor SQL (por ejemplo C:\\SQLBackups). La carpeta debe existir y tener permisos para la cuenta del servicio SQL Server."),
            shiny::actionButton("crear_respaldo", "Crear y verificar respaldo", icon = shiny::icon("database"), class = "btn-primary"),
            shiny::uiOutput("mensaje_respaldo")
          )
        ),
        panel_tarjeta("Respaldos registrados", "Selecciona un respaldo para verificarlo nuevamente o descargar un script SQL de restauración.",
          shiny::tagList(
            shiny::div(class = "hc-quick-actions",
              shiny::actionButton("actualizar_respaldos", "Actualizar lista", icon = shiny::icon("refresh"), class = "btn-default"),
              shiny::actionButton("verificar_respaldo", "Verificar seleccionado", icon = shiny::icon("check-circle"), class = "btn-default"),
              shiny::downloadButton("descargar_script_restauracion", "Descargar script de recuperación", icon = shiny::icon("file-code-o"), class = "btn-primary")
            ),
            DT::DTOutput("tabla_respaldos")
          )
        ),
        shiny::div(class = "hc-message hc-message-error",
          shiny::strong("Precaución: "),
          "la restauración reemplaza la base de datos actual por el contenido del respaldo. Antes de ejecutar el script descargado, detén Hospital Care y confirma que tienes un respaldo reciente. La restauración se ejecuta manualmente desde SSMS; no se realiza automáticamente desde la aplicación."
        )
      ),
      reportes = shiny::tagList(
        encabezado_pagina("Reportes y estad\u00edsticas", "Analiza la actividad de citas por medico, especialidad y estado."),
        shiny::fluidRow(
          shiny::column(6, shiny::dateRangeInput("filtro_reporte", "Periodo del reporte", start = Sys.Date() - 30, end = Sys.Date() + 365, format = "yyyy-mm-dd")),
          shiny::column(6, shiny::div(class = "hc-report-actions",
                                     shiny::downloadButton("descargar_reporte", "Descargar CSV", icon = shiny::icon("file-excel-o"), class = "btn-primary"),
                                     shiny::downloadButton("descargar_reporte_pdf", "Descargar PDF", icon = shiny::icon("file-pdf-o"), class = "btn-default")))
        ),
        shiny::div(class = "hc-grid-2",
                   panel_tarjeta("Citas por medico", "Cantidad de citas asignadas a cada profesional.", shiny::plotOutput("grafico_medico", height = "270px")),
                   panel_tarjeta("Citas por especialidad", "Distribucion de atenciones por area.", shiny::plotOutput("grafico_reporte_especialidad", height = "270px")))
      ),
      shiny::div(class = "hc-card", "Selecciona una opcion del menu principal.")
    )
  })

  # 6.3 FILTROS Y TABLAS -------------------------------------------
  citas_filtradas <- shiny::reactive({
    d <- datos_hospital()$citas
    if (!is.null(input$filtro_estado) && input$filtro_estado != "Todos") {
      d <- d[d$Estado == input$filtro_estado, , drop = FALSE]
    }
    if (!is.null(input$filtro_especialidad) && input$filtro_especialidad != "Todas") {
      d <- d[d$Especialidad == input$filtro_especialidad, , drop = FALSE]
    }
    if (!is.null(input$filtro_medico) && input$filtro_medico != "Todos") {
      d <- d[d$Medico == input$filtro_medico, , drop = FALSE]
    }
    if (identical(pagina(), "reportes")) {
      rango <- input$filtro_reporte
    } else {
      rango <- input$filtro_fechas
    }
    if (!is.null(rango) && length(rango) == 2 && all(!is.na(rango)) && nrow(d) > 0) {
      fechas <- as.Date(d$Fecha)
      d <- d[fechas >= as.Date(rango[1]) & fechas <= as.Date(rango[2]), , drop = FALSE]
    }
    d
  })

  paciente_seleccionado <- shiny::reactive({
    d <- datos_hospital()$pacientes
    fila <- input$tabla_pacientes_rows_selected
    if (nrow(d) == 0 || length(fila) != 1 || is.na(fila) || fila < 1 || fila > nrow(d)) return(NULL)
    d[fila, , drop = FALSE]
  })

  output$tabla_inicio <- DT::renderDT({
    d <- datos_hospital()$citas
    if (nrow(d) == 0) {
      d <- data.frame(Mensaje = "Todavía no hay citas registradas.", check.names = FALSE)
    } else {
      columnas <- c("ID_Cita", "Fecha", "Hora", "Paciente", "Medico", "Especialidad", "Estado")
      d <- utils::head(d[, columnas, drop = FALSE], 8)
    }
    DT::datatable(d, rownames = FALSE, width = "100%", options = opciones_dt)
  })
  output$tabla_pacientes <- DT::renderDT({
    d <- datos_hospital()$pacientes
    if (nrow(d) == 0) {
      d <- data.frame(Mensaje = "No hay pacientes registrados. Utiliza 'Registrar paciente' para comenzar.", check.names = FALSE)
      DT::datatable(d, rownames = FALSE, width = "100%", options = opciones_dt)
    } else {
      DT::datatable(d, rownames = FALSE, filter = "top", selection = "single", width = "100%", options = opciones_dt)
    }
  })

  output$ficha_paciente <- shiny::renderUI({
    p <- paciente_seleccionado()
    if (is.null(p)) {
      return(shiny::div(class = "hc-empty-state",
        shiny::icon("user"),
        shiny::div(
          shiny::tags$strong("Selecciona un paciente del directorio"),
          shiny::p("Aquí aparecerán sus datos generales, citas y diagnósticos relacionados.")
        )
      ))
    }
    valor <- function(x) {
      if (is.null(x) || length(x) == 0 || is.na(x[1]) || !nzchar(trimws(as.character(x[1])))) "No registrado" else as.character(x[1])
    }
    shiny::div(class = "hc-patient-summary",
      shiny::div(class = "hc-patient-field", shiny::tags$span("Código de paciente"), shiny::tags$strong(valor(p$ID_Paciente))),
      shiny::div(class = "hc-patient-field", shiny::tags$span("Nombres y apellidos"), shiny::tags$strong(paste(valor(p$Nombres), valor(p$Apellidos)))),
      shiny::div(class = "hc-patient-field", shiny::tags$span("Documento"), shiny::tags$strong(valor(p$Documento))),
      shiny::div(class = "hc-patient-field", shiny::tags$span("Teléfono"), shiny::tags$strong(valor(p$Telefono)))
    )
  })

  output$ficha_citas <- DT::renderDT({
    p <- paciente_seleccionado()
    if (is.null(p)) {
      return(DT::datatable(data.frame(Mensaje = "Selecciona un paciente para consultar sus citas."), rownames = FALSE, options = opciones_dt))
    }
    d <- datos_hospital()$citas
    d <- d[as.character(d$ID_Paciente) == as.character(p$ID_Paciente[1]), , drop = FALSE]
    if (nrow(d) == 0) {
      d <- data.frame(Mensaje = "Este paciente todavía no tiene citas registradas.", check.names = FALSE)
    } else {
      d <- d[, c("ID_Cita", "Fecha", "Hora", "Medico", "Especialidad", "Estado"), drop = FALSE]
    }
    DT::datatable(d, rownames = FALSE, width = "100%", options = opciones_dt)
  })

  output$ficha_diagnosticos <- DT::renderDT({
    p <- paciente_seleccionado()
    if (is.null(p)) {
      return(DT::datatable(data.frame(Mensaje = "Selecciona un paciente para consultar sus diagnósticos."), rownames = FALSE, options = opciones_dt))
    }
    citas_paciente <- datos_hospital()$citas
    citas_paciente <- citas_paciente$ID_Cita[as.character(citas_paciente$ID_Paciente) == as.character(p$ID_Paciente[1])]
    d <- datos_hospital()$diagnosticos
    d <- d[as.character(d$ID_Cita) %in% as.character(citas_paciente), , drop = FALSE]
    if (nrow(d) == 0) {
      d <- data.frame(Mensaje = "No hay diagnósticos registrados para las citas de este paciente.", check.names = FALSE)
    } else {
      d <- d[, c("ID_Diagnostico", "ID_Cita", "Fecha_Registro", "Descripcion"), drop = FALSE]
    }
    DT::datatable(d, rownames = FALSE, width = "100%", options = opciones_dt)
  })
  output$tabla_medicos <- DT::renderDT({
    DT::datatable(datos_hospital()$medicos, rownames = FALSE, filter = "top", width = "100%", options = opciones_dt)
  })
  output$tabla_especialidades <- DT::renderDT({
    DT::datatable(datos_hospital()$especialidades, rownames = FALSE, filter = "top", width = "100%", options = opciones_dt)
  })
  output$agenda_calendario <- shiny::renderUI({
    d <- datos_hospital()$citas
    referencia <- input$agenda_mes
    if (is.null(referencia) || length(referencia) == 0 || is.na(referencia[1])) referencia <- Sys.Date()
    referencia <- as.Date(referencia)
    primer_dia <- as.Date(format(referencia, "%Y-%m-01"))
    siguiente_mes <- seq(primer_dia, by = "month", length.out = 2)[2]
    ultimo_dia <- siguiente_mes - 1
    dias_mes <- seq(primer_dia, ultimo_dia, by = "day")
    desplazamiento <- as.POSIXlt(primer_dia)$wday
    nombres_dias <- c("Dom", "Lun", "Mar", "Mié", "Jue", "Vie", "Sáb")
    nombres_meses <- c("enero", "febrero", "marzo", "abril", "mayo", "junio", "julio", "agosto", "septiembre", "octubre", "noviembre", "diciembre")
    encabezados <- lapply(nombres_dias, function(nombre) shiny::div(class = "hc-calendar-weekday", nombre))
    espacios <- if (desplazamiento > 0) lapply(seq_len(desplazamiento), function(i) shiny::div(class = "hc-calendar-day is-empty")) else list()
    celdas <- lapply(dias_mes, function(dia) {
      cantidad <- if (nrow(d) == 0) 0L else sum(as.Date(d$Fecha) == dia, na.rm = TRUE)
      dia_seleccionado <- input$agenda_dia
      seleccionado <- !is.null(dia_seleccionado) && length(dia_seleccionado) > 0 && !is.na(dia_seleccionado[1]) && as.Date(dia_seleccionado) == dia
      clase <- paste("hc-calendar-day", if (cantidad > 0) "has-events" else "", if (seleccionado) "is-selected" else "")
      etiqueta <- if (cantidad == 1) "1 cita" else paste(cantidad, "citas")
      shiny::div(class = clase,
        shiny::div(class = "hc-calendar-number", format(dia, "%d")),
        if (cantidad > 0) shiny::div(class = "hc-calendar-count", etiqueta) else shiny::div(class = "hc-calendar-empty", "Sin citas")
      )
    })
    mes_numero <- as.integer(format(primer_dia, "%m"))
    shiny::tagList(
      shiny::div(class = "hc-calendar-month", paste(nombres_meses[mes_numero], format(primer_dia, "%Y"))),
      shiny::tags$div(class = "hc-calendar-grid", do.call(shiny::tagList, c(encabezados, espacios, celdas)))
    )
  })

  output$tabla_agenda_dia <- DT::renderDT({
    d <- datos_hospital()$citas
    fecha <- input$agenda_dia
    if (is.null(fecha) || length(fecha) == 0 || is.na(fecha[1])) fecha <- Sys.Date()
    fecha <- as.Date(fecha)
    d <- d[as.Date(d$Fecha) == fecha, , drop = FALSE]
    if (nrow(d) == 0) {
      d <- data.frame(Mensaje = paste("No hay citas registradas para", format(fecha, "%d/%m/%Y")), check.names = FALSE)
    } else {
      d <- d[, c("ID_Cita", "Hora", "Paciente", "Medico", "Especialidad", "Estado"), drop = FALSE]
    }
    DT::datatable(d, rownames = FALSE, width = "100%", options = opciones_dt)
  })

  output$tabla_citas <- DT::renderDT({
    d <- citas_filtradas()
    columnas <- c("ID_Cita", "Fecha", "Hora", "Paciente", "Medico", "Especialidad", "Estado")
    if (nrow(d) == 0) {
      d <- data.frame(Mensaje = "No hay citas que coincidan con los filtros seleccionados.", check.names = FALSE)
      return(DT::datatable(d, rownames = FALSE, width = "100%", options = opciones_dt))
    }
    tabla <- DT::datatable(d[, columnas, drop = FALSE], rownames = FALSE, filter = "top", selection = "single", width = "100%", options = opciones_dt)
    tabla <- DT::formatStyle(tabla, "Estado", target = "row",
                             backgroundColor = DT::styleEqual(
                               c("Programada", "Atendida", "Cancelada"),
                               c("#FFF8E8", "#EAF7F1", "#FFF0F1")
                             ))
    tabla
  })

  cambiar_estado_cita <- function(nuevo_estado, roles_permitidos, accion_auditoria, descripcion) {
    cuenta <- usuario_actual()
    if (is.null(cuenta) || !cuenta$Rol %in% roles_permitidos) {
      shiny::showNotification("Tu perfil no tiene permiso para cambiar el estado de una cita.", type = "error")
      return(invisible(FALSE))
    }
    seleccion <- input$tabla_citas_rows_selected
    d <- citas_filtradas()
    if (length(seleccion) != 1 || is.na(seleccion) || seleccion < 1 || seleccion > nrow(d)) {
      shiny::showNotification("Selecciona una cita de la tabla antes de continuar.", type = "warning")
      return(invisible(FALSE))
    }
    cita <- d[seleccion, , drop = FALSE]
    if (!identical(as.character(cita$Estado[1]), "Programada")) {
      shiny::showNotification("Solo se pueden cambiar citas que estén en estado Programada.", type = "warning")
      return(invisible(FALSE))
    }
    con <- conexion()
    id_cita <- as.character(cita$ID_Cita[1])
    if (identical(cuenta$Rol, "MEDICO")) {
      filas <- DBI::dbExecute(con,
        "UPDATE dbo.Cita SET Estado = ? WHERE ID_Cita = ? AND Estado = 'Programada' AND ID_Medico = ?;",
        params = list(nuevo_estado, id_cita, as.character(cuenta$ID_Medico)))
    } else {
      filas <- DBI::dbExecute(con,
        "UPDATE dbo.Cita SET Estado = ? WHERE ID_Cita = ? AND Estado = 'Programada';",
        params = list(nuevo_estado, id_cita))
    }
    if (is.numeric(filas) && length(filas) == 1L && !is.na(filas) && filas < 1L) {
      shiny::showNotification("La cita ya fue modificada o no está disponible para este usuario.", type = "warning")
      actualizar_cache(FALSE)
      return(invisible(FALSE))
    }
    audit_ok <- registrar_auditoria(accion_auditoria, "CITAS", paste(descripcion, id_cita), id_cita)
    actualizar_cache(FALSE)
    if (!audit_ok) shiny::showNotification("El estado se actualizó, pero no se pudo guardar el evento en auditoría.", type = "warning", duration = 7)
    shiny::showNotification(paste("La cita", id_cita, "ahora figura como", nuevo_estado), type = "message", duration = 5)
    invisible(TRUE)
  }

  shiny::observeEvent(input$cancelar_cita, {
    shiny::req(autenticado())
    cambiar_estado_cita("Cancelada", c("ADMINISTRADOR", "RECEPCIONISTA"), "CANCELACION_CITA", "Se cancelo la cita")
  }, ignoreInit = TRUE)

  shiny::observeEvent(input$marcar_atendida, {
    shiny::req(autenticado())
    cambiar_estado_cita("Atendida", c("ADMINISTRADOR", "MEDICO"), "CITA_ATENDIDA", "Se marco como atendida la cita")
  }, ignoreInit = TRUE)

  output$tabla_diagnosticos <- DT::renderDT({
    DT::datatable(datos_hospital()$diagnosticos, rownames = FALSE, filter = "top", width = "100%", options = opciones_dt)
  })

  output$mensaje_usuario <- shiny::renderUI({
    m <- mensaje_usuario()
    if (is.null(m)) return(NULL)
    clase <- if (isTRUE(m$ok)) "hc-message hc-message-ok" else "hc-message hc-message-error"
    shiny::div(class = clase, m$texto)
  })

  output$tabla_usuarios <- DT::renderDT({
    shiny::req(autenticado(), identical(usuario_actual()$Rol, "ADMINISTRADOR"))
    usuarios_refresh()
    tabla <- DBI::dbGetQuery(conexion(), "
      SELECT ID_Usuario, Usuario, NombreCompleto, Rol,
             COALESCE(ID_Medico, '-') AS ID_Medico,
             CASE WHEN Activo = 1 THEN 'Activo' ELSE 'Inactivo' END AS Estado,
             CONVERT(varchar(16), FechaCreacion, 120) AS FechaCreacion,
             COALESCE(CONVERT(varchar(16), UltimoAcceso, 120), 'Sin ingreso') AS UltimoAcceso
      FROM dbo.UsuarioSistema ORDER BY FechaCreacion DESC;")
    DT::datatable(tabla, rownames = FALSE, filter = "top", width = "100%", options = opciones_dt)
  })

  auditoria_filtrada <- shiny::reactive({
    shiny::req(autenticado(), identical(usuario_actual()$Rol, "ADMINISTRADOR"))
    auditoria_refresh()
    con <- conexion()
    query <- paste(
      "SELECT TOP (1000)",
      "CONVERT(varchar(19), FechaHora, 120) AS FechaHora,",
      "Usuario, NombreCompleto, Rol, Accion, Modulo, Descripcion, Referencia, Resultado",
      "FROM dbo.AuditoriaSistema WHERE 1 = 1"
    )
    parametros <- list()
    accion <- as.character(input$auditoria_accion %||% "TODAS")
    if (!identical(accion, "TODAS")) {
      query <- paste(query, "AND Accion = ?")
      parametros <- c(parametros, list(accion))
    }
    usuario_busqueda <- trimws(as.character(input$auditoria_usuario %||% ""))
    if (nzchar(usuario_busqueda)) {
      query <- paste(query, "AND Usuario LIKE ?")
      parametros <- c(parametros, list(paste0("%", usuario_busqueda, "%")))
    }
    rango <- input$auditoria_fechas
    if (!is.null(rango) && length(rango) == 2 && all(!is.na(rango))) {
      query <- paste(query, "AND FechaHora >= CONVERT(datetime2(0), ?, 120) AND FechaHora < DATEADD(day, 1, CONVERT(date, ?, 23))")
      parametros <- c(parametros, list(paste0(format(as.Date(rango[1]), "%Y-%m-%d"), " 00:00:00"), format(as.Date(rango[2]), "%Y-%m-%d")))
    }
    query <- paste(query, "ORDER BY FechaHora DESC;")
    DBI::dbGetQuery(con, query, params = parametros)
  })

  output$tabla_auditoria <- DT::renderDT({
    shiny::req(autenticado(), identical(usuario_actual()$Rol, "ADMINISTRADOR"))
    tabla <- auditoria_filtrada()
    DT::datatable(tabla, rownames = FALSE, filter = "top", width = "100%", options = opciones_dt)
  })

  shiny::observeEvent(input$actualizar_auditoria, {
    shiny::req(autenticado(), identical(usuario_actual()$Rol, "ADMINISTRADOR"))
    auditoria_refresh(auditoria_refresh() + 1L)
    shiny::showNotification("Historial actualizado desde SQL Server.", type = "message", duration = 4)
  }, ignoreInit = TRUE)

  output$descargar_auditoria <- shiny::downloadHandler(
    filename = function() paste0("Hospital_Care_Auditoria_", format(Sys.Date(), "%Y%m%d"), ".csv"),
    content = function(file) {
      shiny::req(autenticado(), identical(usuario_actual()$Rol, "ADMINISTRADOR"))
      utils::write.csv(auditoria_filtrada(), file, row.names = FALSE, fileEncoding = "UTF-8")
    },
    contentType = "text/csv"
  )

  output$mensaje_respaldo <- shiny::renderUI({
    shiny::req(autenticado(), identical(usuario_actual()$Rol, "ADMINISTRADOR"))
    m <- mensaje_respaldo()
    if (is.null(m)) return(NULL)
    clase <- if (isTRUE(m$ok)) "hc-message hc-message-ok" else "hc-message hc-message-error"
    shiny::div(class = clase, m$texto)
  })

  respaldos_actuales <- shiny::reactive({
    shiny::req(autenticado(), identical(usuario_actual()$Rol, "ADMINISTRADOR"))
    respaldos_refresh()
    DBI::dbGetQuery(conexion(), paste(
      "SELECT TOP (200) ID_Respaldo, NombreArchivo, RutaArchivo, BaseDatos, TipoRespaldo,",
      "Estado, TamanoBytes, CONVERT(varchar(19), FechaInicio, 120) AS FechaInicio,",
      "CONVERT(varchar(19), FechaFin, 120) AS FechaFin, Usuario, Detalle",
      "FROM dbo.RespaldoSistema ORDER BY FechaInicio DESC, ID_Respaldo DESC;"
    ))
  })

  output$tabla_respaldos <- DT::renderDT({
    shiny::req(autenticado(), identical(usuario_actual()$Rol, "ADMINISTRADOR"))
    d <- respaldos_actuales()
    if (nrow(d) == 0) {
      d <- data.frame(Mensaje = "Todavía no hay respaldos registrados.", check.names = FALSE)
    } else {
      d$TamanoMB <- ifelse(is.na(d$TamanoBytes), "No disponible", paste0(round(as.numeric(d$TamanoBytes) / 1024^2, 2), " MB"))
      d <- d[, c("ID_Respaldo", "NombreArchivo", "Estado", "TamanoMB", "FechaInicio", "FechaFin", "Usuario", "RutaArchivo", "Detalle"), drop = FALSE]
    }
    DT::datatable(d, rownames = FALSE, selection = "single", width = "100%", options = opciones_dt)
  })

  obtener_respaldo_seleccionado <- function() {
    d <- respaldos_actuales()
    idx <- input$tabla_respaldos_rows_selected
    if (nrow(d) == 0 || length(idx) != 1 || is.na(idx) || idx < 1 || idx > nrow(d)) {
      stop("Selecciona una fila de la tabla de respaldos.")
    }
    d[idx, , drop = FALSE]
  }

  shiny::observeEvent(input$crear_respaldo, {
    shiny::req(autenticado(), identical(usuario_actual()$Rol, "ADMINISTRADOR"))
    mensaje_respaldo(NULL)
    con <- conexion()
    shiny::req(es_conexion_valida(con))

    carpeta <- trimws(as.character(input$directorio_respaldo %||% ""))
    if (!nzchar(carpeta) || grepl("[\r\n]", carpeta) || grepl("(^|[/\\\\])\\.\\.($|[/\\\\])", carpeta)) {
      mensaje_respaldo(list(ok = FALSE, texto = "Escribe una ruta válida. No se permiten saltos de línea ni segmentos '..'."))
      return()
    }
    es_ruta_windows <- grepl("^[A-Za-z]:[/\\\\]", carpeta)
    if (!es_ruta_windows) {
      mensaje_respaldo(list(ok = FALSE, texto = "La ruta debe ser una ruta local absoluta del servidor SQL, por ejemplo C:\\SQLBackups."))
      return()
    }

    carpeta <- sub("[/\\\\]+$", "", carpeta)
    sello <- format(Sys.time(), "%Y%m%d_%H%M%S")
    nombre_archivo <- paste0("HospitalCare_FULL_", sello, ".bak")
    ruta_archivo <- paste0(carpeta, "\\", nombre_archivo)
    cuenta <- usuario_actual()

    tryCatch({
      fila_nueva <- DBI::dbGetQuery(con,
        paste(
          "INSERT INTO dbo.RespaldoSistema",
          "(NombreArchivo, RutaArchivo, BaseDatos, TipoRespaldo, Usuario, NombreCompleto, Estado, FechaInicio)",
          "OUTPUT INSERTED.ID_Respaldo AS ID_Respaldo",
          "VALUES (?, ?, ?, 'FULL', ?, ?, 'EN_PROCESO', SYSDATETIME());"
        ),
        params = list(nombre_archivo, ruta_archivo, NOMBRE_BASE_DATOS,
                      as.character(cuenta$Usuario), as.character(cuenta$NombreCompleto))
      )
      id_respaldo <- as.numeric(fila_nueva$ID_Respaldo[1])

      # Ejecuta un procedimiento ODBC-friendly que no devuelve conjuntos
      # de resultados. dbExecute permite que SQL Server complete BACKUP y
      # RESTORE sin que dbGetQuery cierre prematuramente el primer resultado.
      ruta_sql <- as.character(DBI::dbQuoteString(con, ruta_archivo))
      DBI::dbExecute(
        con,
        paste0("EXEC dbo.usp_HC_CrearRespaldoApp @RutaArchivo = ", ruta_sql, ";"),
        immediate = TRUE
      )

      # El procedimiento dbo.usp_HC_CrearRespaldoApp solo termina sin error
      # despues de completar BACKUP DATABASE, comprobar el respaldo en msdb
      # y ejecutar RESTORE VERIFYONLY. No repetimos desde ODBC una segunda
      # consulta de coincidencia exacta de ruta, que puede devolver falsos
      # negativos por diferencias de representacion del nombre del dispositivo.
      # Si dbExecute llega aqui sin error, el procedimiento ya valido el archivo.
      tamano_bytes <- NA_real_

      DBI::dbExecute(
        con,
        "UPDATE dbo.RespaldoSistema SET Estado = 'VERIFICADO', TamanoBytes = ?, FechaFin = SYSDATETIME(), Detalle = ? WHERE ID_Respaldo = ?;",
        params = list(tamano_bytes, "Respaldo creado por procedimiento almacenado y verificado con RESTORE VERIFYONLY.", id_respaldo)
      )
      registrar_auditoria("RESPALDO_CREADO", "RESPALDOS", paste("Respaldo completo verificado:", nombre_archivo), nombre_archivo)
      respaldos_refresh(shiny::isolate(respaldos_refresh()) + 1L)
      mensaje_respaldo(list(ok = TRUE, texto = paste("Respaldo creado y verificado correctamente:", ruta_archivo)))
      shiny::showNotification("Respaldo SQL Server creado y verificado.", type = "message", duration = 7)
    }, error = function(e) {
      detalle_error <- substr(conditionMessage(e), 1, 950)
      try(DBI::dbExecute(con,
        "UPDATE dbo.RespaldoSistema SET Estado = 'ERROR', FechaFin = SYSDATETIME(), Detalle = ? WHERE NombreArchivo = ? AND Estado = 'EN_PROCESO';",
        params = list(detalle_error, nombre_archivo)
      ), silent = TRUE)
      try(registrar_auditoria("RESPALDO_FALLIDO", "RESPALDOS", paste("No se pudo crear/verificar el respaldo:", detalle_error), nombre_archivo), silent = TRUE)
      respaldos_refresh(shiny::isolate(respaldos_refresh()) + 1L)
      mensaje_respaldo(list(ok = FALSE, texto = paste("No se pudo completar la creacion y verificacion del respaldo. Detalle:", detalle_error)))
    })
  }, ignoreInit = TRUE)

  shiny::observeEvent(input$actualizar_respaldos, {
    shiny::req(autenticado(), identical(usuario_actual()$Rol, "ADMINISTRADOR"))
    respaldos_refresh(shiny::isolate(respaldos_refresh()) + 1L)
    shiny::showNotification("Lista de respaldos actualizada.", type = "message", duration = 4)
  }, ignoreInit = TRUE)

  shiny::observeEvent(input$verificar_respaldo, {
    shiny::req(autenticado(), identical(usuario_actual()$Rol, "ADMINISTRADOR"))
    mensaje_respaldo(NULL)
    con <- conexion()
    seleccionado <- NULL
    tryCatch({
      seleccionado <- obtener_respaldo_seleccionado()
      ruta_sql <- as.character(DBI::dbQuoteString(con, as.character(seleccionado$RutaArchivo[1])))
      DBI::dbExecute(con, paste0("RESTORE VERIFYONLY FROM DISK = ", ruta_sql, " WITH CHECKSUM;"))
      DBI::dbExecute(con,
        "UPDATE dbo.RespaldoSistema SET Estado = 'VERIFICADO', FechaFin = SYSDATETIME(), Detalle = ? WHERE ID_Respaldo = ?;",
        params = list("Verificación manual completada correctamente.", as.numeric(seleccionado$ID_Respaldo[1]))
      )
      registrar_auditoria("VERIFICACION_RESPALDO", "RESPALDOS", paste("Se verifico el respaldo:", seleccionado$NombreArchivo[1]), seleccionado$NombreArchivo[1])
      respaldos_refresh(shiny::isolate(respaldos_refresh()) + 1L)
      mensaje_respaldo(list(ok = TRUE, texto = paste("El respaldo superó RESTORE VERIFYONLY:", seleccionado$NombreArchivo[1])))
    }, error = function(e) {
      if (!is.null(seleccionado)) {
        try(DBI::dbExecute(con,
          "UPDATE dbo.RespaldoSistema SET Estado = 'ERROR', FechaFin = SYSDATETIME(), Detalle = ? WHERE ID_Respaldo = ?;",
          params = list(substr(conditionMessage(e), 1, 950), as.numeric(seleccionado$ID_Respaldo[1]))
        ), silent = TRUE)
        respaldos_refresh(shiny::isolate(respaldos_refresh()) + 1L)
      }
      mensaje_respaldo(list(ok = FALSE, texto = paste("No se pudo verificar el respaldo:", conditionMessage(e))))
    })
  }, ignoreInit = TRUE)

  output$descargar_script_restauracion <- shiny::downloadHandler(
    filename = function() paste0("HospitalCare_Restaurar_", format(Sys.Date(), "%Y%m%d"), ".sql"),
    content = function(file) {
      shiny::req(autenticado(), identical(usuario_actual()$Rol, "ADMINISTRADOR"))
      seleccionado <- obtener_respaldo_seleccionado()
      if (!identical(as.character(seleccionado$Estado[1]), "VERIFICADO")) {
        stop("Solo puedes generar el script para un respaldo con estado VERIFICADO.")
      }
      ruta <- as.character(seleccionado$RutaArchivo[1])
      ruta_literal <- paste0("N'", gsub("'", "''", ruta, fixed = TRUE), "'")
      db_identificador <- paste0("[", NOMBRE_BASE_DATOS, "]")
      lineas <- c(
        "/* HOSPITAL CARE 2.0 - SCRIPT DE RESTAURACION MANUAL */",
        "/* IMPORTANTE: detén Hospital Care antes de ejecutar este script. */",
        "/* Este proceso reemplaza la base actual por el contenido del respaldo seleccionado. */",
        "USE [master];",
        "SET NOCOUNT ON;",
        paste0("DECLARE @Archivo nvarchar(500) = ", ruta_literal, ";"),
        "BEGIN TRY",
        paste0("    ALTER DATABASE ", db_identificador, " SET SINGLE_USER WITH ROLLBACK IMMEDIATE;"),
        paste0("    RESTORE DATABASE ", db_identificador, " FROM DISK = @Archivo WITH REPLACE, CHECKSUM, STATS = 5;"),
        paste0("    ALTER DATABASE ", db_identificador, " SET MULTI_USER;"),
        "    PRINT 'Restauración completada correctamente.';",
        "END TRY",
        "BEGIN CATCH",
        "    BEGIN TRY",
        paste0("        ALTER DATABASE ", db_identificador, " SET MULTI_USER;"),
        "    END TRY",
        "    BEGIN CATCH",
        "    END CATCH;",
        "    DECLARE @Mensaje nvarchar(4000) = ERROR_MESSAGE();",
        "    RAISERROR(@Mensaje, 16, 1);",
        "END CATCH;",
        ""
      )
      writeLines(lineas, file, useBytes = TRUE)
      registrar_auditoria("SCRIPT_RESTAURACION_DESCARGADO", "RESPALDOS", paste("Se genero script de restauracion para:", seleccionado$NombreArchivo[1]), seleccionado$NombreArchivo[1])
    },
    contentType = "application/sql"
  )

  shiny::observeEvent(input$crear_usuario, {
    mensaje_usuario(NULL)

    # Mostrar siempre el motivo si la sesion, el perfil o la conexion no son validos.
    tryCatch({
      if (!isTRUE(autenticado())) {
        stop("La sesion no esta autenticada. Cierra sesion e ingresa nuevamente.")
      }

      cuenta_admin <- usuario_actual()
      if (is.null(cuenta_admin) ||
          !identical(trimws(as.character(cuenta_admin$Rol)), "ADMINISTRADOR")) {
        stop("Solo el administrador puede crear nuevas cuentas.")
      }

      con <- conexion()
      if (!es_conexion_valida(con)) {
        stop("No hay una conexion activa con SQL Server. Presiona Actualizar o vuelve a ingresar.")
      }

      usuario_nuevo <- tolower(trimws(as.character(input$nuevo_usuario %||% "")))
      nombre_nuevo <- trimws(as.character(input$nuevo_nombre_completo %||% ""))
      rol_nuevo <- as.character(input$nuevo_rol %||% "")
      medico_nuevo <- trimws(as.character(input$nuevo_medico_id %||% ""))
      clave_nueva <- as.character(input$nueva_clave_usuario %||% "")
      confirmar_nueva <- as.character(input$confirmar_clave_usuario %||% "")

      if (!nzchar(usuario_nuevo) || !nzchar(nombre_nuevo) ||
          !nzchar(rol_nuevo) || !nzchar(clave_nueva)) {
        stop("Completa usuario, nombre, perfil y contraseña temporal.")
      }
      if (!grepl("^[a-z0-9._-]{4,40}$", usuario_nuevo)) {
        stop("El usuario debe tener entre 4 y 40 caracteres: letras, numeros, punto, guion o guion bajo.")
      }
      if (nchar(nombre_nuevo, type = "chars") > 120) {
        stop("El nombre completo no puede superar los 120 caracteres.")
      }
      if (!rol_nuevo %in% ROLES_SISTEMA) {
        stop("Selecciona un perfil valido.")
      }
      if (nchar(clave_nueva, type = "chars") < 10 ||
          !grepl("[A-Z]", clave_nueva) ||
          !grepl("[a-z]", clave_nueva) ||
          !grepl("[0-9]", clave_nueva)) {
        stop("La contrasena debe tener al menos 10 caracteres, una mayuscula, una minuscula y un numero.")
      }
      if (!identical(clave_nueva, confirmar_nueva)) {
        stop("Las contrasenas no coinciden.")
      }

      # Evitar duplicados antes del INSERT para mostrar un mensaje comprensible.
      usuario_existente <- DBI::dbGetQuery(
        con,
        "SELECT COUNT(*) AS Total FROM dbo.UsuarioSistema WHERE Usuario = ?;",
        params = list(usuario_nuevo)
      )$Total[1]
      if (as.numeric(usuario_existente) > 0) {
        stop("Ese nombre de usuario ya existe. Escribe uno diferente.")
      }

      hash <- as.character(sodium::password_store(clave_nueva))

      # Para recepcionista y administrador se envia NULL literal a ID_Medico.
      # Para medico se exige un registro existente y no vinculado a otra cuenta activa.
      if (identical(rol_nuevo, "MEDICO")) {
        if (!nzchar(medico_nuevo)) {
          stop("Para el perfil medico debes seleccionar un medico de la lista.")
        }

        medico_existe <- DBI::dbGetQuery(
          con,
          "SELECT COUNT(*) AS Total FROM dbo.Medico WHERE ID_Medico = ?;",
          params = list(medico_nuevo)
        )$Total[1]
        if (as.numeric(medico_existe) != 1) {
          stop("El medico seleccionado no existe en dbo.Medico. Actualiza la lista y vuelve a intentarlo.")
        }

        medico_ocupado <- DBI::dbGetQuery(
          con,
          "SELECT COUNT(*) AS Total FROM dbo.UsuarioSistema WHERE ID_Medico = ? AND Activo = 1;",
          params = list(medico_nuevo)
        )$Total[1]
        if (as.numeric(medico_ocupado) > 0) {
          stop("Ese medico ya tiene una cuenta de acceso activa.")
        }

        DBI::dbExecute(
          con,
          "INSERT INTO dbo.UsuarioSistema (Usuario, NombreCompleto, PasswordHash, Rol, ID_Medico, Activo, DebeCambiarClave) VALUES (?, ?, ?, ?, ?, 1, 1);",
          params = list(usuario_nuevo, nombre_nuevo, hash, rol_nuevo, medico_nuevo)
        )
      } else {
        DBI::dbExecute(
          con,
          "INSERT INTO dbo.UsuarioSistema (Usuario, NombreCompleto, PasswordHash, Rol, ID_Medico, Activo, DebeCambiarClave) VALUES (?, ?, ?, ?, NULL, 1, 1);",
          params = list(usuario_nuevo, nombre_nuevo, hash, rol_nuevo)
        )
      }

      registrar_auditoria(
        "CREACION_USUARIO", "USUARIOS",
        paste("Se creo la cuenta", usuario_nuevo, "con perfil", etiqueta_rol(rol_nuevo)),
        usuario_nuevo
      )
      usuarios_refresh(usuarios_refresh() + 1L)
      mensaje_usuario(list(
        ok = TRUE,
        texto = paste0("Cuenta '", usuario_nuevo,
                       "' creada correctamente. El usuario debera cambiar su contrasena al ingresar por primera vez.")
      ))
      shiny::showNotification("Nueva cuenta registrada correctamente en SQL Server.",
                              type = "message", duration = 6)
      shiny::updateTextInput(session, "nuevo_usuario", value = "")
      shiny::updateTextInput(session, "nuevo_nombre_completo", value = "")
      shiny::updateTextInput(session, "nueva_clave_usuario", value = "")
      shiny::updateTextInput(session, "confirmar_clave_usuario", value = "")

    }, error = function(e) {
      detalle <- conditionMessage(e)
      mensaje_usuario(list(ok = FALSE, texto = paste("No se pudo crear la cuenta:", detalle)))
      shiny::showNotification(paste("No se pudo crear la cuenta:", detalle),
                              type = "error", duration = 8)
      message("Hospital Care - error al crear usuario: ", detalle)
    })
  }, ignoreInit = TRUE)

  output$mensaje_cambio_clave <- shiny::renderUI({
    m <- mensaje_cambio_clave()
    if (is.null(m)) return(NULL)
    clase <- if (isTRUE(m$ok)) "hc-message hc-message-ok" else "hc-message hc-message-error"
    shiny::div(class = clase, m$texto)
  })

  shiny::observeEvent(input$guardar_nueva_clave, {
    mensaje_cambio_clave(NULL)
    shiny::req(autenticado(), usuario_actual())
    con <- conexion()
    actual <- as.character(input$clave_actual %||% "")
    nueva <- as.character(input$clave_nueva %||% "")
    confirmar <- as.character(input$clave_confirmar %||% "")
    cuenta <- usuario_actual()
    hash_actual <- DBI::dbGetQuery(con,
      "SELECT PasswordHash FROM dbo.UsuarioSistema WHERE ID_Usuario = ?;",
      params = list(cuenta$ID_Usuario))
    if (nrow(hash_actual) != 1 || !isTRUE(tryCatch(sodium::password_verify(hash_actual$PasswordHash[1], actual), error = function(e) FALSE))) {
      mensaje_cambio_clave(list(ok = FALSE, texto = "La contraseña actual no es correcta."))
      return()
    }
    if (nchar(nueva, type = "chars") < 10 || !grepl("[A-Z]", nueva) || !grepl("[a-z]", nueva) || !grepl("[0-9]", nueva)) {
      mensaje_cambio_clave(list(ok = FALSE, texto = "Usa al menos 10 caracteres, con mayúscula, minúscula y número."))
      return()
    }
    if (!identical(nueva, confirmar)) {
      mensaje_cambio_clave(list(ok = FALSE, texto = "La confirmación no coincide."))
      return()
    }
    hash_nuevo <- as.character(sodium::password_store(nueva))
    DBI::dbExecute(con,
      "UPDATE dbo.UsuarioSistema SET PasswordHash = ?, DebeCambiarClave = 0 WHERE ID_Usuario = ?;",
      params = list(hash_nuevo, cuenta$ID_Usuario))
    registrar_auditoria("CAMBIO_CONTRASENA", "SEGURIDAD", "El usuario actualizo su contrasena.", cuenta$Usuario)
    cuenta$DebeCambiarClave <- FALSE
    usuario_actual(cuenta)
    mensaje_cambio_clave(list(ok = TRUE, texto = "Contraseña actualizada correctamente."))
    pagina("inicio")
    shiny::showNotification("Tu contraseña fue actualizada.", type = "message", duration = 5)
  }, ignoreInit = TRUE)

  # 6.4 GRAFICOS ----------------------------------------------------
  output$grafico_especialidad <- shiny::renderPlot({
    d <- datos_hospital()$citas
    if (nrow(d) == 0) { plot.new(); text(.5, .5, "No hay citas registradas"); return(invisible(NULL)) }
    resumen <- as.data.frame(table(d$Especialidad), stringsAsFactors = FALSE)
    names(resumen) <- c("Especialidad", "Total")
    ggplot2::ggplot(resumen, ggplot2::aes(x = reorder(Especialidad, Total), y = Total)) +
      ggplot2::geom_col(fill = "#167D91", width = .65) + ggplot2::coord_flip() +
      ggplot2::labs(x = NULL, y = "Cantidad de citas") +
      ggplot2::theme_minimal(base_size = 11) +
      ggplot2::theme(panel.grid.minor = ggplot2::element_blank(),
                     panel.grid.major.y = ggplot2::element_blank(),
                     axis.text = ggplot2::element_text(color = "#425B6B"))
  })
  output$grafico_estado <- shiny::renderPlot({
    d <- datos_hospital()$citas
    if (nrow(d) == 0) { plot.new(); text(.5, .5, "No hay citas registradas"); return(invisible(NULL)) }
    resumen <- as.data.frame(table(factor(d$Estado, levels = c("Programada", "Atendida", "Cancelada"))), stringsAsFactors = FALSE)
    names(resumen) <- c("Estado", "Total")
    ggplot2::ggplot(resumen, ggplot2::aes(x = Estado, y = Total, fill = Estado)) +
      ggplot2::geom_col(width = .62, show.legend = FALSE) +
      ggplot2::scale_fill_manual(values = c("Programada" = "#D5A044", "Atendida" = "#35A77C", "Cancelada" = "#C95B61")) +
      ggplot2::labs(x = NULL, y = "Cantidad") +
      ggplot2::theme_minimal(base_size = 11) +
      ggplot2::theme(panel.grid.minor = ggplot2::element_blank(),
                     panel.grid.major.x = ggplot2::element_blank())
  })
  output$grafico_medico <- shiny::renderPlot({
    d <- citas_filtradas()
    if (nrow(d) == 0) { plot.new(); text(.5, .5, "No hay citas para este periodo"); return(invisible(NULL)) }
    resumen <- as.data.frame(table(d$Medico), stringsAsFactors = FALSE)
    names(resumen) <- c("Medico", "Total")
    ggplot2::ggplot(resumen, ggplot2::aes(x = reorder(Medico, Total), y = Total)) +
      ggplot2::geom_col(fill = "#167D91", width = .65) + ggplot2::coord_flip() +
      ggplot2::labs(x = NULL, y = "Cantidad de citas") +
      ggplot2::theme_minimal(base_size = 11) +
      ggplot2::theme(panel.grid.minor = ggplot2::element_blank(), panel.grid.major.y = ggplot2::element_blank())
  })
  output$grafico_reporte_especialidad <- shiny::renderPlot({
    d <- citas_filtradas()
    if (nrow(d) == 0) { plot.new(); text(.5, .5, "No hay citas para este periodo"); return(invisible(NULL)) }
    resumen <- as.data.frame(table(d$Especialidad), stringsAsFactors = FALSE)
    names(resumen) <- c("Especialidad", "Total")
    ggplot2::ggplot(resumen, ggplot2::aes(x = reorder(Especialidad, Total), y = Total)) +
      ggplot2::geom_col(fill = "#35B6AC", width = .65) + ggplot2::coord_flip() +
      ggplot2::labs(x = NULL, y = "Cantidad de citas") +
      ggplot2::theme_minimal(base_size = 11) +
      ggplot2::theme(panel.grid.minor = ggplot2::element_blank(), panel.grid.major.y = ggplot2::element_blank())
  })

  # 6.5 REGISTRAR PACIENTE -----------------------------------------
  output$mensaje_paciente <- shiny::renderUI({
    m <- mensaje_paciente()
    if (is.null(m)) return(NULL)
    clase <- if (isTRUE(m$ok)) "hc-message hc-message-ok" else "hc-message hc-message-error"
    shiny::div(class = clase, m$texto)
  })

  shiny::observeEvent(input$guardar_paciente, {
    shiny::req(autenticado(), usuario_actual()$Rol %in% c("ADMINISTRADOR", "RECEPCIONISTA"))
    mensaje_paciente(NULL)
    con <- conexion()
    shiny::req(es_conexion_valida(con))
    id_entrada <- input$paciente_id
    if (is.null(id_entrada) || length(id_entrada) == 0 || is.na(id_entrada[1])) id_entrada <- ""
    nombres_entrada <- input$paciente_nombres
    if (is.null(nombres_entrada) || length(nombres_entrada) == 0 || is.na(nombres_entrada[1])) nombres_entrada <- ""
    apellidos_entrada <- input$paciente_apellidos
    if (is.null(apellidos_entrada) || length(apellidos_entrada) == 0 || is.na(apellidos_entrada[1])) apellidos_entrada <- ""
    documento_entrada <- input$paciente_documento
    if (is.null(documento_entrada) || length(documento_entrada) == 0 || is.na(documento_entrada[1])) documento_entrada <- ""
    telefono_entrada <- input$paciente_telefono
    if (is.null(telefono_entrada) || length(telefono_entrada) == 0 || is.na(telefono_entrada[1])) telefono_entrada <- ""

    id <- toupper(trimws(as.character(id_entrada)))
    nombres <- trimws(as.character(nombres_entrada))
    apellidos <- trimws(as.character(apellidos_entrada))
    documento <- trimws(as.character(documento_entrada))
    telefono <- trimws(as.character(telefono_entrada))

    if (!nzchar(id) || !nzchar(nombres) || !nzchar(apellidos) || !nzchar(documento)) {
      mensaje_paciente(list(ok = FALSE, texto = "Completa el codigo, nombres, apellidos y documento."))
      return()
    }
    if (!grepl("^[0-9]{8}$", documento)) {
      mensaje_paciente(list(ok = FALSE, texto = "El documento debe contener exactamente ocho digitos."))
      return()
    }

    tryCatch({
      q_id <- citar_sql(con, id)
      q_nombres <- citar_sql(con, nombres)
      q_apellidos <- citar_sql(con, apellidos)
      q_documento <- citar_sql(con, documento)
      q_telefono <- "NULL"
      if (nzchar(telefono)) {
        q_telefono <- citar_sql(con, telefono)
      }
      existe <- DBI::dbGetQuery(con, paste0(
        "SELECT COUNT(*) AS Total FROM dbo.Paciente WHERE ID_Paciente = ", q_id,
        " OR Documento = ", q_documento
      ))$Total[1]
      if (existe > 0) {
        mensaje_paciente(list(ok = FALSE, texto = "El codigo o documento ya se encuentra registrado."))
        return()
      }
      sql <- paste0(
        "INSERT INTO dbo.Paciente (ID_Paciente, Nombres, Apellidos, Documento, Telefono) VALUES (",
        q_id, ", ", q_nombres, ", ", q_apellidos, ", ", q_documento, ", ", q_telefono, ");"
      )
      DBI::dbExecute(con, sql)
      registrar_auditoria("REGISTRO_PACIENTE", "PACIENTES", paste("Se registro el paciente con codigo", id), id)
      actualizar_cache(FALSE)
      mensaje_paciente(list(ok = TRUE, texto = "Paciente registrado correctamente en SQL Server."))
      shiny::showNotification("Nuevo paciente guardado.", type = "message", duration = 4)
      shiny::updateTextInput(session, "paciente_id", value = siguiente_codigo_paciente(datos_cache()$pacientes))
      shiny::updateTextInput(session, "paciente_nombres", value = "")
      shiny::updateTextInput(session, "paciente_apellidos", value = "")
      shiny::updateTextInput(session, "paciente_documento", value = "")
      shiny::updateTextInput(session, "paciente_telefono", value = "")
    }, error = function(e) {
      mensaje_paciente(list(ok = FALSE, texto = paste("No se pudo registrar el paciente:", conditionMessage(e))))
    })
  }, ignoreInit = TRUE)

  # 6.6 REGISTRAR CITA ---------------------------------------------
  output$mensaje_cita <- shiny::renderUI({
    m <- mensaje_cita()
    if (is.null(m)) return(NULL)
    clase <- if (isTRUE(m$ok)) "hc-message hc-message-ok" else "hc-message hc-message-error"
    shiny::div(class = clase, m$texto)
  })

  shiny::observeEvent(input$guardar_cita, {
    shiny::req(autenticado(), usuario_actual()$Rol %in% c("ADMINISTRADOR", "RECEPCIONISTA"))
    mensaje_cita(NULL)
    con <- conexion()
    shiny::req(es_conexion_valida(con))

    # Leer y normalizar el codigo sin anidar if() dentro de otra funcion.
    id_entrada <- input$cita_id
    if (is.null(id_entrada) || length(id_entrada) == 0 || is.na(id_entrada[1])) id_entrada <- ""
    id <- toupper(trimws(as.character(id_entrada)))

    paciente_entrada <- input$cita_paciente
    medico_entrada <- input$cita_medico
    especialidad_entrada <- input$cita_especialidad
    fecha <- input$cita_fecha
    hora_entrada <- input$cita_hora

    if (is.null(paciente_entrada) || length(paciente_entrada) == 0 || is.na(paciente_entrada[1])) paciente_entrada <- ""
    if (is.null(medico_entrada) || length(medico_entrada) == 0 || is.na(medico_entrada[1])) medico_entrada <- ""
    if (is.null(especialidad_entrada) || length(especialidad_entrada) == 0 || is.na(especialidad_entrada[1])) especialidad_entrada <- ""
    if (is.null(hora_entrada) || length(hora_entrada) == 0 || is.na(hora_entrada[1])) hora_entrada <- ""

    id_paciente <- as.character(paciente_entrada)
    id_medico <- as.character(medico_entrada)
    id_especialidad <- as.character(especialidad_entrada)
    hora <- trimws(as.character(hora_entrada))

    if (!nzchar(id) || is.null(id_paciente) || !nzchar(id_paciente) ||
        is.null(id_medico) || !nzchar(id_medico) ||
        is.null(id_especialidad) || !nzchar(id_especialidad)) {
      mensaje_cita(list(ok = FALSE, texto = "Completa el codigo y selecciona paciente, medico y especialidad."))
      return()
    }
    if (is.null(fecha) || is.na(as.Date(fecha))) {
      mensaje_cita(list(ok = FALSE, texto = "Selecciona una fecha valida."))
      return()
    }
    if (as.Date(fecha) < Sys.Date()) {
      mensaje_cita(list(ok = FALSE, texto = "La fecha de la cita no puede ser anterior al dia actual."))
      return()
    }
    if (!grepl("^([01][0-9]|2[0-3]):[0-5][0-9]$", hora)) {
      mensaje_cita(list(ok = FALSE, texto = "La hora debe tener formato de 24 horas HH:MM. Ejemplo: 09:30."))
      return()
    }

    tryCatch({
      q_id <- citar_sql(con, id)
      q_paciente <- citar_sql(con, id_paciente)
      q_medico <- citar_sql(con, id_medico)
      q_especialidad <- citar_sql(con, id_especialidad)
      fecha_txt <- format(as.Date(fecha), "%Y-%m-%d")
      hora_txt <- paste0(hora, ":00")
      q_fecha <- citar_sql(con, fecha_txt)
      q_hora <- citar_sql(con, hora_txt)
      fecha_sql <- paste0("CONVERT(date, ", q_fecha, ", 23)")
      hora_sql <- paste0("CONVERT(time(0), ", q_hora, ", 108)")

      existe_id <- DBI::dbGetQuery(con, paste0(
        "SELECT COUNT(*) AS Total FROM dbo.Cita WHERE ID_Cita = ", q_id
      ))$Total[1]
      if (existe_id > 0) {
        mensaje_cita(list(ok = FALSE, texto = "El codigo de cita ya existe. Utiliza otro codigo."))
        return()
      }

      ocupado_medico <- DBI::dbGetQuery(con, paste0(
        "SELECT COUNT(*) AS Total FROM dbo.Cita WHERE ID_Medico = ", q_medico,
        " AND Fecha = ", fecha_sql,
        " AND Hora = ", hora_sql,
        " AND Estado <> 'Cancelada'"
      ))$Total[1]
      if (ocupado_medico > 0) {
        mensaje_cita(list(ok = FALSE, texto = "El medico ya tiene una cita en ese horario. Selecciona otra hora."))
        return()
      }

      ocupado_paciente <- DBI::dbGetQuery(con, paste0(
        "SELECT COUNT(*) AS Total FROM dbo.Cita WHERE ID_Paciente = ", q_paciente,
        " AND Fecha = ", fecha_sql,
        " AND Hora = ", hora_sql,
        " AND Estado <> 'Cancelada'"
      ))$Total[1]
      if (ocupado_paciente > 0) {
        mensaje_cita(list(ok = FALSE, texto = "El paciente ya tiene una cita en ese horario."))
        return()
      }

      sql_insert <- paste0(
        "INSERT INTO dbo.Cita (ID_Cita, Fecha, Hora, Estado, ID_Paciente, ID_Medico, ID_Especialidad) VALUES (",
        q_id, ", ", fecha_sql, ", ", hora_sql, ", 'Programada', ",
        q_paciente, ", ", q_medico, ", ", q_especialidad, ");"
      )
      DBI::dbExecute(con, sql_insert)
      registrar_auditoria("REGISTRO_CITA", "CITAS", paste("Se programo la cita", id), id)
      actualizar_cache(FALSE)
      mensaje_cita(list(ok = TRUE, texto = "Cita registrada correctamente en SQL Server."))
      shiny::showNotification("La nueva cita se guardo correctamente.", type = "message", duration = 5)
      shiny::updateTextInput(session, "cita_id", value = siguiente_codigo_cita(datos_cache()$citas))
      shiny::updateTextInput(session, "cita_hora", value = "09:00")
      pagina("citas")
    }, error = function(e) {
      mensaje_cita(list(ok = FALSE, texto = paste("No se pudo registrar la cita:", conditionMessage(e))))
    })
  }, ignoreInit = TRUE)

  # 6.7 EXPORTACION DE REPORTES ------------------------------------
  output$descargar_reporte <- shiny::downloadHandler(
    filename = function() {
      nombre_archivo <- paste0(
        "Hospital_Care_Citas_",
        format(Sys.Date(), "%Y%m%d"),
        ".csv"
      )
      nombre_archivo
    },
    content = function(file) {
      datos <- citas_filtradas()
      utils::write.csv(
        datos,
        file,
        row.names = FALSE,
        fileEncoding = "UTF-8"
      )
    },
    contentType = "text/csv"
  )

  output$descargar_reporte_pdf <- shiny::downloadHandler(
    filename = function() {
      paste0("Hospital_Care_Reporte_Citas_", format(Sys.Date(), "%Y%m%d"), ".pdf")
    },
    content = function(file) {
      datos <- citas_filtradas()
      columnas <- c("ID_Cita", "Fecha", "Hora", "Paciente", "Medico", "Especialidad", "Estado")
      columnas <- columnas[columnas %in% names(datos)]
      datos <- datos[, columnas, drop = FALSE]
      if (nrow(datos) == 0) datos <- data.frame(Mensaje = "No hay citas para los filtros seleccionados.", check.names = FALSE)
      columnas <- names(datos)

      grDevices::pdf(file, width = 11.7, height = 8.3, onefile = TRUE)
      on.exit(grDevices::dev.off(), add = TRUE)
      filas_por_pagina <- 20L
      grupos <- split(seq_len(nrow(datos)), ceiling(seq_len(nrow(datos)) / filas_por_pagina))
      if (length(grupos) == 0) grupos <- list(integer(0))

      for (pagina_pdf in seq_along(grupos)) {
        graphics::plot.new()
        graphics::plot.window(xlim = c(0, 1), ylim = c(0, 1))
        graphics::rect(0.03, 0.88, 0.97, 0.98, col = "#17324D", border = NA)
        graphics::text(0.06, 0.93, "HOSPITAL CARE", adj = 0, col = "white", cex = 1.2, font = 2)
        graphics::text(0.04, 0.82, "Reporte de citas medicas", adj = 0, col = "#17324D", cex = 1.15, font = 2)
        graphics::text(0.04, 0.775, paste("Generado:", format(Sys.time(), "%d/%m/%Y %H:%M")), adj = 0, col = "#667784", cex = 0.75)
        graphics::text(0.96, 0.775, paste("Registros:", nrow(datos)), adj = 1, col = "#667784", cex = 0.75)

        posiciones <- if (ncol(datos) == 1) 0.05 else seq(0.05, 0.90, length.out = ncol(datos))
        for (j in seq_along(columnas)) {
          graphics::text(posiciones[j], 0.715, columnas[j], adj = 0, col = "#17324D", cex = 0.62, font = 2)
        }
        filas <- grupos[[pagina_pdf]]
        if (length(filas) == 0) {
          graphics::text(0.05, 0.66, "No hay registros para mostrar.", adj = 0, col = "#667784", cex = 0.8)
        } else {
          for (k in seq_along(filas)) {
            y <- 0.68 - k * 0.029
            if (k %% 2 == 0) graphics::rect(0.035, y - 0.012, 0.965, y + 0.014, col = "#F1F6F8", border = NA)
            for (j in seq_len(ncol(datos))) {
              valor <- as.character(datos[[j]][filas[k]])
              if (is.na(valor)) valor <- ""
              valor <- substr(valor, 1, 30)
              graphics::text(posiciones[j], y, valor, adj = 0, col = "#344B5A", cex = 0.58)
            }
          }
        }
        graphics::segments(0.04, 0.075, 0.96, 0.075, col = "#DCE6EC")
        graphics::text(0.04, 0.045, "Documento generado desde Hospital Care - Prototipo academico", adj = 0, col = "#82929D", cex = 0.65)
        graphics::text(0.96, 0.045, paste("Pagina", pagina_pdf, "de", length(grupos)), adj = 1, col = "#82929D", cex = 0.65)
      }
    },
    contentType = "application/pdf"
  )
}

# 7. INICIAR APLICACION --------------------------------------------
shiny::shinyApp(ui = ui, server = server)
