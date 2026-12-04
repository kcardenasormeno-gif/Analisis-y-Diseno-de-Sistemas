# ============================================================
# # Actividad 6 - Campus Atención
# Sistema de recepcion y gestion de consultas universitarias
# Prototipo academico desarrollado con R + Shiny
#
# IMPORTANTE:
# - Aplicacion de un solo archivo: app.R
# - Los datos se guardan en memoria durante la sesion.
# - El acceso por roles es demostrativo, no es autenticacion real.
# - No requiere base de datos.
# ============================================================

# Instalar una sola vez si es necesario:
# install.packages("shiny")

library(shiny)

# ------------------------------------------------------------
# 1. INTERFAZ PRINCIPAL
# ------------------------------------------------------------

ui <- fluidPage(
  tags$head(
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
    tags$title("Campus Atencion | Portal universitario"),
    tags$style(HTML("
      :root {
        --ink: #17233d;
        --muted: #74809a;
        --navy: #17213f;
        --navy-2: #222e55;
        --violet: #7667e8;
        --violet-soft: #efedff;
        --teal: #20b8a6;
        --teal-soft: #e4f8f5;
        --coral: #ff876f;
        --gold: #f2b85b;
        --surface: #ffffff;
        --canvas: #f4f6fb;
        --line: #e7eaf2;
        --shadow: 0 18px 50px rgba(26, 39, 75, .08);
      }

      * { box-sizing: border-box; }

      body {
        background: var(--canvas);
        color: var(--ink);
        font-family: Inter, 'Segoe UI', Arial, sans-serif;
        font-size: 14px;
      }

      .container-fluid {
        padding-left: 0;
        padding-right: 0;
      }

      .app-shell {
        max-width: 1440px;
        margin: 0 auto;
        padding: 22px 34px 30px;
      }

      .brand-lockup {
        display: flex;
        align-items: center;
        gap: 11px;
        min-width: 205px;
      }

      .brand-mark {
        width: 43px;
        height: 43px;
        display: inline-flex;
        justify-content: center;
        align-items: center;
        border-radius: 14px;
        color: white;
        font-size: 19px;
        background: linear-gradient(135deg, var(--violet), #4e9ee8);
        box-shadow: 0 8px 18px rgba(118, 103, 232, .25);
      }

      .brand-name {
        color: var(--ink);
        font-weight: 850;
        font-size: 15px;
        letter-spacing: .7px;
        line-height: 1.15;
      }

      .brand-caption {
        color: var(--muted);
        font-size: 10px;
        letter-spacing: 1.3px;
        text-transform: uppercase;
        margin-top: 4px;
      }

      .landing-wrap {
        min-height: 100vh;
        padding: 26px 5.5% 48px;
        overflow: hidden;
        background:
          radial-gradient(circle at 88% 15%, rgba(118,103,232,.12), transparent 24%),
          radial-gradient(circle at 5% 80%, rgba(32,184,166,.10), transparent 22%),
          #f7f8fc;
      }

      .landing-top {
        display: flex;
        align-items: center;
        justify-content: space-between;
        max-width: 1250px;
        margin: 0 auto 35px;
      }

      .prototype-pill {
        color: #6558c8;
        background: #efedff;
        border: 1px solid #dfdcff;
        border-radius: 30px;
        padding: 8px 13px;
        font-size: 10px;
        font-weight: 800;
        letter-spacing: 1px;
      }

      .landing-hero {
        max-width: 1250px;
        margin: 0 auto 28px;
        min-height: 335px;
        border-radius: 30px;
        padding: 52px 58px;
        display: flex;
        align-items: center;
        justify-content: space-between;
        gap: 30px;
        color: white;
        position: relative;
        overflow: hidden;
        background: linear-gradient(116deg, #17213f 0%, #29345f 57%, #554c9f 100%);
        box-shadow: 0 25px 60px rgba(30, 39, 83, .18);
      }

      .landing-hero:before {
        content: '';
        position: absolute;
        width: 430px;
        height: 430px;
        border: 1px solid rgba(255,255,255,.12);
        border-radius: 50%;
        right: 2%;
        top: -175px;
        box-shadow: 0 0 0 42px rgba(255,255,255,.025),
                    0 0 0 88px rgba(255,255,255,.02);
      }

      .hero-copy {
        max-width: 650px;
        position: relative;
        z-index: 2;
      }

      .hero-eyebrow {
        display: inline-block;
        color: #b8f1e9;
        font-size: 10px;
        font-weight: 800;
        letter-spacing: 2px;
        margin-bottom: 18px;
      }

      .hero-title {
        font-size: clamp(34px, 4.4vw, 58px);
        line-height: 1.05;
        font-weight: 850;
        letter-spacing: -1.8px;
        margin: 0 0 17px;
        color: #fff;
      }

      .hero-title span { color: #8ee5d8; }

      .hero-description {
        color: #d9def0;
        font-size: 15px;
        line-height: 1.8;
        max-width: 560px;
        margin-bottom: 23px;
      }

      .hero-points {
        display: flex;
        gap: 18px;
        flex-wrap: wrap;
        color: #e8eafb;
        font-size: 11px;
        font-weight: 600;
      }

      .hero-points span { white-space: nowrap; }
      .hero-points i { color: #8ee5d8; margin-right: 6px; }

      .hero-art {
        width: 260px;
        min-width: 220px;
        height: 235px;
        position: relative;
        z-index: 1;
      }

      .orbit {
        position: absolute;
        width: 210px;
        height: 210px;
        border: 1px solid rgba(255,255,255,.18);
        border-radius: 50%;
        top: 10px;
        left: 18px;
      }

      .orbit:before, .orbit:after {
        content: '';
        position: absolute;
        border: 1px solid rgba(255,255,255,.14);
        border-radius: 50%;
      }

      .orbit:before { inset: 22px; }
      .orbit:after { inset: 48px; }

      .orbit-core {
        position: absolute;
        width: 112px;
        height: 112px;
        top: 59px;
        left: 67px;
        border-radius: 32px;
        background: linear-gradient(145deg, #8ee5d8, #7667e8);
        box-shadow: 0 18px 45px rgba(0,0,0,.22);
        display: flex;
        align-items: center;
        justify-content: center;
        font-size: 43px;
        color: #fff;
        transform: rotate(-8deg);
      }

      .float-chip {
        position: absolute;
        background: rgba(255,255,255,.13);
        border: 1px solid rgba(255,255,255,.18);
        backdrop-filter: blur(10px);
        border-radius: 13px;
        padding: 10px 13px;
        color: white;
        font-size: 11px;
        font-weight: 700;
        box-shadow: 0 10px 22px rgba(0,0,0,.12);
      }

      .float-chip.one { top: 20px; right: -2px; }
      .float-chip.two { bottom: 14px; left: -8px; }

      .role-intro {
        max-width: 1250px;
        margin: 0 auto 17px;
        display: flex;
        align-items: end;
        justify-content: space-between;
        gap: 20px;
      }

      .section-kicker {
        color: var(--violet);
        font-size: 10px;
        font-weight: 850;
        letter-spacing: 1.8px;
        text-transform: uppercase;
        margin-bottom: 7px;
      }

      .role-intro h2 {
        color: var(--ink);
        font-size: 24px;
        font-weight: 800;
        margin: 0;
      }

      .role-intro p {
        color: var(--muted);
        margin: 0 0 3px;
      }

      .role-grid {
        max-width: 1250px;
        margin: 0 auto;
        display: grid;
        grid-template-columns: repeat(2, minmax(0, 1fr));
        gap: 20px;
      }

      .role-card {
        background: white;
        border: 1px solid var(--line);
        border-radius: 22px;
        padding: 27px 29px 25px;
        box-shadow: var(--shadow);
        display: flex;
        gap: 20px;
        align-items: flex-start;
        transition: transform .2s ease, box-shadow .2s ease;
      }

      .role-card:hover {
        transform: translateY(-4px);
        box-shadow: 0 24px 55px rgba(26,39,75,.12);
      }

      .role-icon {
        width: 58px;
        height: 58px;
        border-radius: 18px;
        display: flex;
        align-items: center;
        justify-content: center;
        font-size: 23px;
        flex: 0 0 58px;
      }

      .role-icon.student { background: var(--teal-soft); color: #139b8d; }
      .role-icon.admin { background: var(--violet-soft); color: #6b5ce0; }

      .role-card h3 {
        margin: 2px 0 8px;
        font-size: 19px;
        font-weight: 800;
        color: var(--ink);
      }

      .role-card p {
        color: var(--muted);
        line-height: 1.65;
        margin-bottom: 17px;
      }

      .role-card .btn {
        border-radius: 11px;
        padding: 10px 16px;
        font-size: 12px;
        font-weight: 800;
      }

      .btn-student {
        background: #159f91;
        color: white;
        border: 1px solid #159f91;
      }

      .btn-student:hover { background: #108477; color: white; }

      .btn-admin {
        background: #6d5de2;
        color: white;
        border: 1px solid #6d5de2;
      }

      .btn-admin:hover { background: #594acb; color: white; }

      .landing-foot {
        max-width: 1250px;
        margin: 24px auto 0;
        color: #98a1b4;
        font-size: 11px;
        display: flex;
        justify-content: space-between;
        flex-wrap: wrap;
        gap: 10px;
      }

      .access-wrap {
        min-height: 100vh;
        display: flex;
        align-items: center;
        justify-content: center;
        padding: 25px;
        background:
          radial-gradient(circle at 15% 20%, rgba(32,184,166,.12), transparent 25%),
          radial-gradient(circle at 85% 80%, rgba(118,103,232,.13), transparent 28%),
          var(--canvas);
      }

      .access-card {
        width: 100%;
        max-width: 470px;
        padding: 36px;
        background: white;
        border: 1px solid var(--line);
        border-radius: 24px;
        box-shadow: var(--shadow);
      }

      .access-card h2 {
        color: var(--ink);
        font-weight: 850;
        margin: 21px 0 8px;
      }

      .access-card p {
        color: var(--muted);
        line-height: 1.65;
        margin-bottom: 22px;
      }

      .topbar {
        background: white;
        border: 1px solid var(--line);
        box-shadow: 0 7px 25px rgba(26,39,75,.045);
        border-radius: 18px;
        padding: 13px 17px;
        display: flex;
        align-items: center;
        justify-content: space-between;
        gap: 15px;
        margin-bottom: 28px;
      }

      .topbar-right {
        display: flex;
        align-items: center;
        justify-content: flex-end;
        gap: 7px;
        flex-wrap: wrap;
      }

      .nav-action {
        background: transparent;
        border: 0;
        color: #75809a;
        border-radius: 10px;
        padding: 9px 11px;
        font-size: 11px;
        font-weight: 750;
        box-shadow: none;
      }

      .nav-action:hover, .nav-action:focus {
        background: #f1f0ff;
        color: #6558cc;
        outline: none;
      }

      .role-chip {
        border-radius: 30px;
        padding: 8px 12px;
        background: #f0efff;
        color: #6558cc;
        font-size: 10px;
        font-weight: 850;
        white-space: nowrap;
      }

      .role-chip.student {
        background: #e4f8f5;
        color: #118e82;
      }

      .logout-action {
        background: #fff2ef;
        color: #d76d5a;
        border: 0;
        border-radius: 10px;
        font-size: 11px;
        font-weight: 800;
        padding: 9px 12px;
      }

      .page-heading-row {
        display: flex;
        align-items: end;
        justify-content: space-between;
        gap: 15px;
        margin: 0 2px 22px;
      }

      .page-kicker {
        color: var(--violet);
        font-size: 10px;
        font-weight: 850;
        letter-spacing: 1.6px;
        text-transform: uppercase;
        margin-bottom: 7px;
      }

      .page-title {
        color: var(--ink);
        font-size: 27px;
        font-weight: 850;
        letter-spacing: -.6px;
        margin: 0 0 6px;
      }

      .page-subtitle {
        color: var(--muted);
        margin: 0;
        line-height: 1.6;
      }

      .surface-card {
        background: white;
        border: 1px solid var(--line);
        border-radius: 17px;
        padding: 22px;
        box-shadow: 0 8px 25px rgba(26,39,75,.045);
        margin-bottom: 19px;
      }

      .surface-card h4 {
        color: var(--ink);
        font-weight: 800;
        margin: 0 0 16px;
      }

      .metric-card {
        background: white;
        border: 1px solid var(--line);
        border-radius: 17px;
        padding: 19px;
        min-height: 120px;
        box-shadow: 0 8px 25px rgba(26,39,75,.045);
        margin-bottom: 17px;
        position: relative;
        overflow: hidden;
      }

      .metric-card:after {
        content: '';
        position: absolute;
        width: 75px;
        height: 75px;
        border-radius: 50%;
        right: -23px;
        top: -24px;
        background: var(--metric-soft, #efedff);
      }

      .metric-label {
        color: var(--muted);
        font-size: 10px;
        font-weight: 850;
        letter-spacing: 1px;
        text-transform: uppercase;
        margin-bottom: 13px;
        position: relative;
        z-index: 1;
      }

      .metric-number {
        color: var(--ink);
        font-size: 30px;
        line-height: 1;
        font-weight: 850;
        position: relative;
        z-index: 1;
      }

      .metric-note {
        color: #9aa3b5;
        font-size: 10px;
        margin-top: 9px;
      }

      .metric-violet { border-top: 3px solid var(--violet); --metric-soft: #efedff; }
      .metric-teal { border-top: 3px solid var(--teal); --metric-soft: #e4f8f5; }
      .metric-gold { border-top: 3px solid var(--gold); --metric-soft: #fff5e5; }
      .metric-coral { border-top: 3px solid var(--coral); --metric-soft: #fff0ed; }

      .btn-primary {
        background: #6d5de2;
        border-color: #6d5de2;
        border-radius: 10px;
        font-weight: 750;
        padding: 9px 15px;
      }

      .btn-primary:hover, .btn-primary:focus {
        background: #594acb;
        border-color: #594acb;
      }

      .btn-success {
        background: #159f91;
        border-color: #159f91;
        border-radius: 10px;
        font-weight: 750;
      }

      .btn-default {
        border-radius: 10px;
        font-weight: 700;
        border-color: #dfe3ed;
        color: #5f6b83;
      }

      .form-control {
        border: 1px solid #dfe4ef;
        border-radius: 10px;
        box-shadow: none;
        min-height: 41px;
      }

      .form-control:focus {
        border-color: #9589f0;
        box-shadow: 0 0 0 3px rgba(118,103,232,.10);
      }

      label {
        color: #45516b;
        font-size: 12px;
        font-weight: 750;
        margin-bottom: 7px;
      }

      .status-hint {
        border-radius: 12px;
        background: #f6f7fb;
        padding: 14px 16px;
        color: #64708a;
        font-size: 12px;
        line-height: 1.65;
      }

      .empty-state {
        text-align: center;
        padding: 36px 20px;
        color: #8791a7;
      }

      .empty-state .empty-icon {
        width: 54px;
        height: 54px;
        margin: 0 auto 13px;
        display: flex;
        align-items: center;
        justify-content: center;
        border-radius: 17px;
        background: #f0efff;
        color: #7667e8;
        font-size: 21px;
      }

      .empty-state strong {
        display: block;
        color: #3c4963;
        margin-bottom: 6px;
      }

      .success-message {
        margin-top: 16px;
        border: 1px solid #c7eee5;
        border-left: 4px solid #20b8a6;
        border-radius: 11px;
        padding: 13px 15px;
        color: #147d72;
        background: #effbf8;
        font-weight: 700;
      }

      .notification-card {
        background: white;
        border: 1px solid var(--line);
        border-left: 4px solid var(--teal);
        border-radius: 13px;
        padding: 16px 18px;
        margin-bottom: 12px;
        box-shadow: 0 5px 18px rgba(26,39,75,.035);
      }

      .notification-date {
        color: #9aa3b5;
        font-size: 10px;
        margin-top: 6px;
      }

      .help-item {
        border-bottom: 1px solid var(--line);
        padding: 15px 0;
      }

      .help-item:last-child { border-bottom: 0; }
      .help-item strong { color: var(--ink); display: block; margin-bottom: 6px; }
      .help-item p { color: var(--muted); margin: 0; line-height: 1.65; }

      .footer-line {
        color: #a0a8b8;
        font-size: 10px;
        text-align: center;
        padding: 18px 0 0;
      }

      .table {
        margin-bottom: 0;
        font-size: 12px;
      }

      .table > thead > tr > th {
        color: #77829a;
        font-size: 10px;
        text-transform: uppercase;
        letter-spacing: .7px;
        border-bottom: 1px solid #e8ebf2;
      }

      .table > tbody > tr > td {
        vertical-align: middle;
        color: #4e5b74;
        border-top: 1px solid #f0f2f7;
      }

      .shiny-notification {
        border-radius: 12px;
        box-shadow: 0 12px 35px rgba(20,30,60,.15);
      }

      @media (max-width: 900px) {
        .landing-hero { padding: 38px 30px; }
        .hero-art { display: none; }
        .topbar { align-items: flex-start; flex-direction: column; }
        .topbar-right { justify-content: flex-start; }
      }

      @media (max-width: 650px) {
        .landing-wrap { padding: 20px 15px 35px; }
        .landing-top { margin-bottom: 20px; }
        .prototype-pill { display: none; }
        .landing-hero { border-radius: 21px; padding: 32px 23px; min-height: auto; }
        .hero-title { font-size: 36px; }
        .role-intro { display: block; }
        .role-intro p { margin-top: 8px; }
        .role-grid { grid-template-columns: 1fr; }
        .role-card { padding: 21px; }
        .app-shell { padding: 14px 13px 25px; }
        .page-title { font-size: 23px; }
        .page-heading-row { align-items: flex-start; flex-direction: column; }
        .access-card { padding: 26px 22px; }
      }
    "))
  ),
  uiOutput("app_ui")
)

# ------------------------------------------------------------
# 2. SERVIDOR
# ------------------------------------------------------------

server <- function(input, output, session) {
  
  # Base de datos temporal en memoria: inicia completamente vacia.
  solicitudes <- reactiveVal(data.frame(
    Codigo = character(0),
    Estudiante = character(0),
    Tipo = character(0),
    Asunto = character(0),
    Descripcion = character(0),
    Fecha = character(0),
    Estado = character(0),
    Respuesta = character(0),
    stringsAsFactors = FALSE
  ))
  
  avisos <- reactiveVal(data.frame(
    Estudiante = character(0),
    Mensaje = character(0),
    Fecha = character(0),
    stringsAsFactors = FALSE
  ))
  
  rol_actual <- reactiveVal(NULL)
  pagina_actual <- reactiveVal("inicio")
  estudiante_actual <- reactiveVal("")
  confirmacion_registro <- reactiveVal(NULL)
  
  # ----------------------------------------------------------
  # FUNCIONES AUXILIARES DE PRESENTACION
  # ----------------------------------------------------------
  
  marca <- function() {
    div(
      class = "brand-lockup",
      div(class = "brand-mark", icon("graduation-cap")),
      div(
        div(class = "brand-name", "CAMPUS ATENCION"),
        div(class = "brand-caption", "Servicios universitarios")
      )
    )
  }
  
  encabezado_pagina <- function(kicker, titulo, subtitulo) {
    div(
      class = "page-heading-row",
      div(
        div(class = "page-kicker", kicker),
        h1(class = "page-title", titulo),
        p(class = "page-subtitle", subtitulo)
      )
    )
  }
  
  tarjeta_metrica <- function(etiqueta, salida, estilo, nota = "Actualizacion en tiempo real") {
    div(
      class = paste("metric-card", estilo),
      div(class = "metric-label", etiqueta),
      div(class = "metric-number", salida),
      div(class = "metric-note", nota)
    )
  }
  
  boton_navegacion <- function(id, texto, icono, activo = FALSE) {
    actionButton(
      inputId = id,
      label = tagList(icon(icono), " ", texto),
      class = if (activo) "nav-action active" else "nav-action"
    )
  }
  
  shell <- function(tipo, contenido) {
    es_estudiante <- identical(tipo, "Estudiante")
    
    if (es_estudiante) {
      navegacion <- tagList(
        boton_navegacion("nav_student_home", "Resumen", "house"),
        boton_navegacion("nav_student_new", "Nueva consulta", "plus-circle"),
        boton_navegacion("nav_student_tracking", "Mis consultas", "list-check"),
        boton_navegacion("nav_student_alerts", "Avisos", "bell"),
        boton_navegacion("nav_student_help", "Ayuda", "circle-question")
      )
      chip <- div(class = "role-chip student", icon("user-graduate"), " ESTUDIANTE")
    } else {
      navegacion <- tagList(
        boton_navegacion("nav_admin_home", "Dashboard", "chart-pie"),
        boton_navegacion("nav_admin_inbox", "Bandeja", "inbox"),
        boton_navegacion("nav_admin_help", "Ayuda", "circle-question")
      )
      chip <- div(class = "role-chip", icon("user-shield"), " ADMINISTRADOR")
    }
    
    tagList(
      div(
        class = "app-shell",
        div(
          class = "topbar",
          marca(),
          div(class = "topbar-right", navegacion, chip,
              actionButton(
                if (es_estudiante) "exit_student" else "exit_admin",
                label = tagList(icon("sign-out-alt"), " Salir"),
                class = "logout-action"
              ))
        ),
        contenido,
        div(class = "footer-line",
            "CAMPUS ATENCION · Prototipo academico · Datos temporales de demostracion")
      )
    )
  }
  
  # ----------------------------------------------------------
  # PANTALLA DE INICIO: SELECCION DE ROL
  # ----------------------------------------------------------
  
  output$app_ui <- renderUI({
    
    rol <- rol_actual()
    pagina <- pagina_actual()
    
    if (is.null(rol) && pagina == "inicio") {
      return(
        div(
          class = "landing-wrap",
          div(
            class = "landing-top",
            marca(),
            div(class = "prototype-pill", "PROTOTIPO INTERACTIVO · 2026")
          ),
          div(
            class = "landing-hero",
            div(
              class = "hero-copy",
              div(class = "hero-eyebrow", "ATENCION UNIVERSITARIA · EN UN SOLO LUGAR"),
              h1(class = "hero-title",
                 "Tus consultas, ",
                 tags$span("conectadas."),
                 br(),
                 "Tu universidad, ",
                 tags$span("más cerca.")
              ),
              p(
                class = "hero-description",
                "Una plataforma para registrar consultas, recibir orientacion y hacer seguimiento de cada solicitud de manera sencilla, clara y organizada."
              ),
              div(
                class = "hero-points",
                span(icon("check-circle"), " Registro sencillo"),
                span(icon("check-circle"), " Seguimiento claro"),
                span(icon("check-circle"), " Atencion organizada")
              )
            ),
            div(
              class = "hero-art",
              div(class = "orbit"),
              div(class = "orbit-core", icon("comments")),
              div(class = "float-chip one", icon("bell"), " Atencion activa"),
              div(class = "float-chip two", icon("chart-line"), " Seguimiento")
            )
          ),
          div(
            class = "role-intro",
            div(
              div(class = "section-kicker", "ACCESO A LA PLATAFORMA"),
              h2("¿Como deseas ingresar?")
            ),
            p("Selecciona el espacio segun tu funcion.")
          ),
          div(
            class = "role-grid",
            div(
              class = "role-card",
              div(class = "role-icon student", icon("user-graduate")),
              div(
                h3("Portal del estudiante"),
                p("Registra tus consultas, revisa su estado y recibe notificaciones sobre la atencion de tus solicitudes."),
                actionButton(
                  "choose_student",
                  tagList("Ingresar como estudiante ", icon("arrow-right")),
                  class = "btn btn-student"
                )
              )
            ),
            div(
              class = "role-card",
              div(class = "role-icon admin", icon("user-shield")),
              div(
                h3("Panel del administrador"),
                p("Centraliza las consultas recibidas, revisa cada caso y actualiza el estado de atencion."),
                actionButton(
                  "choose_admin",
                  tagList("Ingresar como administrador ", icon("arrow-right")),
                  class = "btn btn-admin"
                )
              )
            )
          ),
          div(
            class = "landing-foot",
            span("Campus Atencion · Sistema de recepcion de consultas"),
            span("Proyecto academico desarrollado con RStudio + Shiny")
          )
        )
      )
    }
    
    # --------------------------------------------------------
    # ACCESO DEL ESTUDIANTE
    # --------------------------------------------------------
    
    if (is.null(rol) && pagina == "acceso_estudiante") {
      return(
        div(
          class = "access-wrap",
          div(
            class = "access-card",
            marca(),
            div(class = "page-kicker", style = "margin-top:28px;", "PORTAL DEL ESTUDIANTE"),
            h2("Bienvenido/a"),
            p("Ingresa tu nombre para acceder al portal y asociar tus consultas a tu perfil de demostracion."),
            textInput(
              "nombre_acceso",
              "Nombre completo",
              placeholder = "Ejemplo: Andrea Ramirez"
            ),
            actionButton(
              "enter_student",
              tagList(icon("sign-in-alt"), " Continuar al portal"),
              class = "btn btn-success btn-block"
            ),
            br(), br(),
            actionButton(
              "back_home_student",
              tagList(icon("arrow-left"), " Volver al inicio"),
              class = "btn btn-default btn-block"
            ),
            div(class = "footer-line",
                "Acceso demostrativo: no se solicita contrasena.")
          )
        )
      )
    }
    
    # --------------------------------------------------------
    # PORTAL DEL ESTUDIANTE
    # --------------------------------------------------------
    
    if (identical(rol, "student")) {
      
      if (pagina == "student_home") {
        df <- solicitudes()
        propios <- df[df$Estudiante == estudiante_actual(), , drop = FALSE]
        
        contenido <- tagList(
          encabezado_pagina(
            "ESPACIO DEL ESTUDIANTE",
            paste("Hola,", estudiante_actual()),
            "Este es tu espacio personal para registrar consultas y revisar su avance."
          ),
          fluidRow(
            column(3, tarjeta_metrica("MIS CONSULTAS", textOutput("student_total", inline = TRUE), "metric-violet")),
            column(3, tarjeta_metrica("RECIBIDAS", textOutput("student_received", inline = TRUE), "metric-teal")),
            column(3, tarjeta_metrica("EN REVISION", textOutput("student_review", inline = TRUE), "metric-gold")),
            column(3, tarjeta_metrica("ATENDIDAS", textOutput("student_done", inline = TRUE), "metric-coral"))
          ),
          fluidRow(
            column(
              7,
              div(
                class = "surface-card",
                h4("Actividad de tus consultas"),
                plotOutput("student_chart", height = "245px")
              )
            ),
            column(
              5,
              div(
                class = "surface-card",
                h4("Acceso rapido"),
                p("¿Necesitas realizar una consulta a tu universidad?"),
                actionButton(
                  "quick_new_query",
                  tagList(icon("plus-circle"), " Registrar nueva consulta"),
                  class = "btn btn-success btn-block"
                ),
                br(),
                actionButton(
                  "quick_tracking",
                  tagList(icon("tasks"), " Consultar mis solicitudes"),
                  class = "btn btn-default btn-block"
                ),
                br(), br(),
                div(class = "status-hint",
                    icon("info-circle"),
                    " Tus solicitudes se mostraran aqui despues de registrarlas.")
              )
            )
          ),
          div(
            class = "surface-card",
            h4("Tus solicitudes recientes"),
            tableOutput("student_recent_table")
          )
        )
        
        return(shell("Estudiante", contenido))
      }
      
      if (pagina == "student_new") {
        contenido <- tagList(
          encabezado_pagina(
            "CENTRO DE ATENCION",
            "Nueva consulta",
            "Describe tu necesidad. El equipo administrativo recibira tu solicitud para revisarla."
          ),
          fluidRow(
            column(
              8,
              div(
                class = "surface-card",
                h4("Datos de la consulta"),
                textInput("student_request_name", "Nombre del estudiante", value = estudiante_actual()),
                selectInput(
                  "student_request_type",
                  "Tipo de atencion",
                  choices = c(
                    "Matricula y cursos",
                    "Acceso al aula virtual",
                    "Tramites administrativos",
                    "Pagos y documentos",
                    "Orientacion academica",
                    "Otros"
                  )
                ),
                textInput("student_request_subject", "Asunto", placeholder = "Ejemplo: Problema con mi matricula"),
                textAreaInput(
                  "student_request_description",
                  "Descripcion de la consulta",
                  placeholder = "Explica con claridad que necesitas o cual es el problema...",
                  rows = 5
                ),
                div(class = "status-hint",
                    icon("lock"),
                    " La informacion se utilizara unicamente para gestionar esta solicitud dentro del prototipo."),
                br(),
                fluidRow(
                  column(
                    6,
                    actionButton(
                      "student_clear_form",
                      tagList(icon("eraser"), " Limpiar"),
                      class = "btn btn-default btn-block"
                    )
                  ),
                  column(
                    6,
                    actionButton(
                      "student_submit_request",
                      tagList(icon("paper-plane"), " Enviar consulta"),
                      class = "btn btn-success btn-block"
                    )
                  )
                ),
                uiOutput("student_confirmation")
              )
            ),
            column(
              4,
              div(
                class = "surface-card",
                h4("¿Que sucede despues?"),
                div(class = "help-item",
                    strong("01 · Registro"),
                    p("El sistema recibe tu consulta y genera un codigo unico.")),
                div(class = "help-item",
                    strong("02 · Revision"),
                    p("El administrador revisa el contenido y actualiza el estado.")),
                div(class = "help-item",
                    strong("03 · Respuesta"),
                    p("Podras consultar el estado y la respuesta desde tu portal."))
              )
            )
          )
        )
        
        return(shell("Estudiante", contenido))
      }
      
      if (pagina == "student_tracking") {
        contenido <- tagList(
          encabezado_pagina(
            "SEGUIMIENTO PERSONAL",
            "Mis consultas",
            "Consulta las solicitudes que registraste y revisa su estado actual."
          ),
          div(
            class = "surface-card",
            fluidRow(
              column(
                8,
                textInput("student_search", "Buscar por codigo o asunto",
                          placeholder = "Ejemplo: SOL-0001 o matricula")
              ),
              column(
                4,
                selectInput(
                  "student_filter_status",
                  "Estado",
                  choices = c("Todos", "Recibida", "En revision", "Atendida")
                )
              )
            ),
            uiOutput("student_tracking_content")
          )
        )
        
        return(shell("Estudiante", contenido))
      }
      
      if (pagina == "student_alerts") {
        contenido <- tagList(
          encabezado_pagina(
            "CENTRO DE AVISOS",
            "Notificaciones",
            "Aqui aparecen las confirmaciones y actualizaciones de tus consultas."
          ),
          uiOutput("student_notifications")
        )
        
        return(shell("Estudiante", contenido))
      }
      
      if (pagina == "student_help") {
        contenido <- tagList(
          encabezado_pagina(
            "SOPORTE",
            "Centro de ayuda",
            "Respuestas rapidas para utilizar correctamente el portal."
          ),
          div(
            class = "surface-card",
            div(class = "help-item",
                strong("¿Como registro una consulta?"),
                p("Ingresa a Nueva consulta, completa el tipo de atencion, asunto y descripcion. Luego selecciona Enviar consulta.")),
            div(class = "help-item",
                strong("¿Como consulto el estado de mi solicitud?"),
                p("Ingresa a Mis consultas. Encontraras tus solicitudes y podras filtrarlas por estado o buscarlas por codigo y asunto.")),
            div(class = "help-item",
                strong("¿Que significa Recibida?"),
                p("Tu consulta fue registrada correctamente y esta pendiente de revision administrativa.")),
            div(class = "help-item",
                strong("¿Que significa En revision?"),
                p("El personal responsable esta revisando tu solicitud.")),
            div(class = "help-item",
                strong("¿Que significa Atendida?"),
                p("La solicitud ya fue gestionada. Si el administrador registro una respuesta, podras verla en el seguimiento.")),
            div(class = "help-item",
                strong("¿Mis datos se guardan permanentemente?"),
                p("No. Este es un prototipo academico sin base de datos. Los registros permanecen mientras la aplicacion esta abierta."))
          )
        )
        
        return(shell("Estudiante", contenido))
      }
    }
    
    # --------------------------------------------------------
    # PANEL DEL ADMINISTRADOR
    # --------------------------------------------------------
    
    if (identical(rol, "admin")) {
      
      if (pagina == "admin_home") {
        contenido <- tagList(
          encabezado_pagina(
            "CENTRO DE CONTROL",
            "Panel administrativo",
            "Supervisa el volumen de consultas y el estado de atencion en un solo lugar."
          ),
          fluidRow(
            column(3, tarjeta_metrica("TOTAL DE CONSULTAS", textOutput("admin_total", inline = TRUE), "metric-violet")),
            column(3, tarjeta_metrica("RECIBIDAS", textOutput("admin_received", inline = TRUE), "metric-teal")),
            column(3, tarjeta_metrica("EN REVISION", textOutput("admin_review", inline = TRUE), "metric-gold")),
            column(3, tarjeta_metrica("ATENDIDAS", textOutput("admin_done", inline = TRUE), "metric-coral"))
          ),
          fluidRow(
            column(
              7,
              div(
                class = "surface-card",
                h4("Distribucion de consultas por estado"),
                plotOutput("admin_chart", height = "275px")
              )
            ),
            column(
              5,
              div(
                class = "surface-card",
                h4("Gestion rapida"),
                p("Accede a la bandeja para revisar las solicitudes pendientes y actualizar su estado."),
                actionButton(
                  "admin_go_inbox",
                  tagList(icon("inbox"), " Abrir bandeja de consultas"),
                  class = "btn btn-primary btn-block"
                ),
                br(), br(),
                div(class = "status-hint",
                    icon("lightbulb"),
                    " Recomendacion: revisa primero las consultas que se encuentran en estado Recibida.")
              )
            )
          ),
          div(
            class = "surface-card",
            h4("Ultimas consultas recibidas"),
            tableOutput("admin_recent_table")
          )
        )
        
        return(shell("Administrador", contenido))
      }
      
      if (pagina == "admin_inbox") {
        contenido <- tagList(
          encabezado_pagina(
            "GESTION DE SOLICITUDES",
            "Bandeja de consultas",
            "Revisa las solicitudes de los estudiantes y registra el resultado de la atencion."
          ),
          div(
            class = "surface-card",
            h4("Consultas registradas"),
            fluidRow(
              column(
                4,
                selectInput(
                  "admin_filter_status",
                  "Filtrar por estado",
                  choices = c("Todos", "Recibida", "En revision", "Atendida")
                )
              ),
              column(
                8,
                textInput(
                  "admin_search",
                  "Buscar consulta",
                  placeholder = "Codigo, estudiante, tipo o asunto"
                )
              )
            ),
            tableOutput("admin_all_table")
          ),
          fluidRow(
            column(
              6,
              div(
                class = "surface-card",
                h4("Detalle de la consulta"),
                uiOutput("admin_request_detail")
              )
            ),
            column(
              6,
              div(
                class = "surface-card",
                h4("Actualizar atencion"),
                uiOutput("admin_request_selector"),
                selectInput(
                  "admin_new_status",
                  "Nuevo estado",
                  choices = c("Recibida", "En revision", "Atendida")
                ),
                textAreaInput(
                  "admin_response",
                  "Respuesta o comentario para el estudiante",
                  placeholder = "Escribe una respuesta o indicacion...",
                  rows = 4
                ),
                actionButton(
                  "admin_save_update",
                  tagList(icon("save"), " Guardar actualizacion"),
                  class = "btn btn-primary btn-block"
                ),
                uiOutput("admin_update_message")
              )
            )
          )
        )
        
        return(shell("Administrador", contenido))
      }
      
      if (pagina == "admin_help") {
        contenido <- tagList(
          encabezado_pagina(
            "SOPORTE ADMINISTRATIVO",
            "Guia del administrador",
            "Pasos para gestionar las consultas recibidas en Campus Atencion."
          ),
          div(
            class = "surface-card",
            div(class = "help-item",
                strong("1. Revisar la bandeja"),
                p("Ingresa a Bandeja para visualizar las consultas registradas por los estudiantes.")),
            div(class = "help-item",
                strong("2. Seleccionar una consulta"),
                p("Elige el codigo de la solicitud para revisar el nombre del estudiante, el tipo, el asunto y la descripcion.")),
            div(class = "help-item",
                strong("3. Actualizar el estado"),
                p("Selecciona Recibida, En revision o Atendida segun el avance real de la gestion.")),
            div(class = "help-item",
                strong("4. Registrar una respuesta"),
                p("Puedes escribir una respuesta o comentario. El estudiante recibira una notificacion dentro del prototipo.")),
            div(class = "help-item",
                strong("Nota sobre este prototipo"),
                p("Los roles son demostrativos y los datos se conservan en memoria durante la sesion. No existe autenticacion ni persistencia real."))
          )
        )
        
        return(shell("Administrador", contenido))
      }
    }
    
    # Pantalla de respaldo.
    div(class = "access-wrap", h3("No se encontro la pantalla solicitada."))
  })
  
  # ----------------------------------------------------------
  # NAVEGACION Y SELECCION DE ROLES
  # ----------------------------------------------------------
  
  observeEvent(input$choose_student, {
    rol_actual(NULL)
    pagina_actual("acceso_estudiante")
  })
  
  observeEvent(input$choose_admin, {
    rol_actual("admin")
    pagina_actual("admin_home")
  })
  
  observeEvent(input$back_home_student, {
    rol_actual(NULL)
    pagina_actual("inicio")
  })
  
  observeEvent(input$enter_student, {
    nombre <- trimws(input$nombre_acceso)
    
    if (is.null(nombre) || nombre == "") {
      showNotification("Escribe tu nombre para continuar.", type = "error")
      return()
    }
    
    estudiante_actual(nombre)
    rol_actual("student")
    pagina_actual("student_home")
    showNotification(paste("Bienvenido/a,", nombre), type = "message")
  })
  
  observeEvent(input$exit_student, {
    rol_actual(NULL)
    estudiante_actual("")
    pagina_actual("inicio")
  })
  
  observeEvent(input$exit_admin, {
    rol_actual(NULL)
    pagina_actual("inicio")
  })
  
  # Navegacion del estudiante.
  observeEvent(input$nav_student_home, { pagina_actual("student_home") })
  observeEvent(input$nav_student_new, {
    confirmacion_registro(NULL)
    pagina_actual("student_new")
  })
  observeEvent(input$nav_student_tracking, { pagina_actual("student_tracking") })
  observeEvent(input$nav_student_alerts, { pagina_actual("student_alerts") })
  observeEvent(input$nav_student_help, { pagina_actual("student_help") })
  observeEvent(input$quick_new_query, {
    confirmacion_registro(NULL)
    pagina_actual("student_new")
  })
  observeEvent(input$quick_tracking, { pagina_actual("student_tracking") })
  
  # Navegacion del administrador.
  observeEvent(input$nav_admin_home, { pagina_actual("admin_home") })
  observeEvent(input$nav_admin_inbox, { pagina_actual("admin_inbox") })
  observeEvent(input$nav_admin_help, { pagina_actual("admin_help") })
  observeEvent(input$admin_go_inbox, { pagina_actual("admin_inbox") })
  
  # ----------------------------------------------------------
  # INDICADORES DEL ESTUDIANTE
  # ----------------------------------------------------------
  
  solicitudes_estudiante <- reactive({
    df <- solicitudes()
    df[df$Estudiante == estudiante_actual(), , drop = FALSE]
  })
  
  output$student_total <- renderText({
    nrow(solicitudes_estudiante())
  })
  
  output$student_received <- renderText({
    sum(solicitudes_estudiante()$Estado == "Recibida")
  })
  
  output$student_review <- renderText({
    sum(solicitudes_estudiante()$Estado == "En revision")
  })
  
  output$student_done <- renderText({
    sum(solicitudes_estudiante()$Estado == "Atendida")
  })
  
  output$student_chart <- renderPlot({
    df <- solicitudes_estudiante()
    estados <- c("Recibida", "En revision", "Atendida")
    cantidades <- as.numeric(table(factor(df$Estado, levels = estados)))
    
    barplot(
      cantidades,
      names.arg = estados,
      col = c("#20b8a6", "#f2b85b", "#7667e8"),
      border = NA,
      ylim = c(0, max(1, max(cantidades) + 1)),
      ylab = "Cantidad",
      main = "Estado de mis consultas",
      las = 1
    )
  })
  
  output$student_recent_table <- renderTable({
    df <- solicitudes_estudiante()
    if (nrow(df) == 0) {
      return(data.frame(Mensaje = "Aun no has registrado consultas."))
    }
    df <- head(df[order(df$Codigo, decreasing = TRUE),
                  c("Codigo", "Asunto", "Fecha", "Estado"), drop = FALSE], 5)
    df
  }, striped = TRUE, bordered = FALSE, hover = TRUE, rownames = FALSE)
  
  # ----------------------------------------------------------
  # REGISTRO DE CONSULTAS DEL ESTUDIANTE
  # ----------------------------------------------------------
  
  observeEvent(input$student_submit_request, {
    
    nombre <- trimws(input$student_request_name)
    tipo <- input$student_request_type
    asunto <- trimws(input$student_request_subject)
    descripcion <- trimws(input$student_request_description)
    
    if (is.null(nombre) || nombre == "" ||
        is.null(tipo) || tipo == "" ||
        is.null(asunto) || asunto == "" ||
        is.null(descripcion) || descripcion == "") {
      showNotification(
        "Completa todos los campos obligatorios antes de enviar.",
        type = "error",
        duration = 5
      )
      return()
    }
    
    df <- solicitudes()
    nuevo_codigo <- sprintf("SOL-%04d", nrow(df) + 1)
    fecha_actual <- format(Sys.time(), "%d/%m/%Y %H:%M")
    
    nueva <- data.frame(
      Codigo = nuevo_codigo,
      Estudiante = nombre,
      Tipo = tipo,
      Asunto = asunto,
      Descripcion = descripcion,
      Fecha = fecha_actual,
      Estado = "Recibida",
      Respuesta = "",
      stringsAsFactors = FALSE
    )
    
    solicitudes(rbind(df, nueva))
    estudiante_actual(nombre)
    
    nuevo_aviso <- data.frame(
      Estudiante = nombre,
      Mensaje = paste("Tu consulta", nuevo_codigo, "fue recibida correctamente."),
      Fecha = fecha_actual,
      stringsAsFactors = FALSE
    )
    avisos(rbind(avisos(), nuevo_aviso))
    
    confirmacion_registro(
      paste("¡Consulta registrada! Tu codigo de seguimiento es", nuevo_codigo)
    )
    
    showNotification(
      paste("Consulta", nuevo_codigo, "registrada correctamente."),
      type = "message",
      duration = 5
    )
    
    updateTextInput(session, "student_request_subject", value = "")
    updateTextAreaInput(session, "student_request_description", value = "")
    pagina_actual("student_tracking")
  })
  
  output$student_confirmation <- renderUI({
    mensaje <- confirmacion_registro()
    if (is.null(mensaje)) return(NULL)
    div(class = "success-message", icon("check-circle"), " ", mensaje)
  })
  
  observeEvent(input$student_clear_form, {
    updateTextInput(session, "student_request_name", value = estudiante_actual())
    updateSelectInput(session, "student_request_type", selected = "Matricula y cursos")
    updateTextInput(session, "student_request_subject", value = "")
    updateTextAreaInput(session, "student_request_description", value = "")
    confirmacion_registro(NULL)
    showNotification("Formulario limpiado.", type = "message")
  })
  
  # ----------------------------------------------------------
  # SEGUIMIENTO Y FILTROS DEL ESTUDIANTE
  # ----------------------------------------------------------
  
  output$student_tracking_content <- renderUI({
    df <- solicitudes_estudiante()
    
    if (nrow(df) == 0) {
      return(
        div(
          class = "empty-state",
          div(class = "empty-icon", icon("clipboard-list")),
          strong("Todavia no tienes consultas registradas"),
          "Cuando envies tu primera consulta, aparecera en esta seccion."
        )
      )
    }
    
    termino <- trimws(input$student_search)
    estado <- input$student_filter_status
    
    if (!is.null(estado) && estado != "Todos") {
      df <- df[df$Estado == estado, , drop = FALSE]
    }
    
    if (!is.null(termino) && nzchar(termino)) {
      coincide <- grepl(
        termino,
        paste(df$Codigo, df$Asunto),
        ignore.case = TRUE
      )
      df <- df[coincide, , drop = FALSE]
    }
    
    if (nrow(df) == 0) {
      return(div(class = "empty-state",
                 strong("No se encontraron resultados"),
                 "Prueba con otro termino o cambia el filtro de estado."))
    }
    
    tagList(
      tableOutput("student_tracking_table"),
      br(),
      uiOutput("student_response_list")
    )
  })
  
  output$student_tracking_table <- renderTable({
    df <- solicitudes_estudiante()
    termino <- trimws(input$student_search)
    estado <- input$student_filter_status
    
    if (!is.null(estado) && estado != "Todos") {
      df <- df[df$Estado == estado, , drop = FALSE]
    }
    
    if (!is.null(termino) && nzchar(termino)) {
      coincide <- grepl(termino, paste(df$Codigo, df$Asunto), ignore.case = TRUE)
      df <- df[coincide, , drop = FALSE]
    }
    
    df[, c("Codigo", "Tipo", "Asunto", "Fecha", "Estado"), drop = FALSE]
  }, striped = TRUE, bordered = FALSE, hover = TRUE, rownames = FALSE)
  
  output$student_response_list <- renderUI({
    df <- solicitudes_estudiante()
    if (nrow(df) == 0) return(NULL)
    
    tagList(
      lapply(seq_len(nrow(df)), function(i) {
        if (nzchar(df$Respuesta[i])) {
          div(
            class = "notification-card",
            strong(paste("Respuesta para", df$Codigo[i])),
            p(df$Respuesta[i]),
            div(class = "notification-date", paste("Estado:", df$Estado[i]))
          )
        }
      })
    )
  })
  
  # ----------------------------------------------------------
  # NOTIFICACIONES DEL ESTUDIANTE
  # ----------------------------------------------------------
  
  output$student_notifications <- renderUI({
    df <- avisos()
    df <- df[df$Estudiante == estudiante_actual(), , drop = FALSE]
    
    if (nrow(df) == 0) {
      return(
        div(
          class = "surface-card empty-state",
          div(class = "empty-icon", icon("bell")),
          strong("No tienes notificaciones nuevas"),
          "Cuando registres una consulta o el administrador actualice su estado, recibiras un aviso aqui."
        )
      )
    }
    
    df <- df[order(seq_len(nrow(df)), decreasing = TRUE), , drop = FALSE]
    
    tagList(
      lapply(seq_len(nrow(df)), function(i) {
        div(
          class = "notification-card",
          icon("bell"),
          " ",
          strong(df$Mensaje[i]),
          div(class = "notification-date", df$Fecha[i])
        )
      })
    )
  })
  
  # ----------------------------------------------------------
  # INDICADORES DEL ADMINISTRADOR
  # ----------------------------------------------------------
  
  output$admin_total <- renderText({
    nrow(solicitudes())
  })
  
  output$admin_received <- renderText({
    sum(solicitudes()$Estado == "Recibida")
  })
  
  output$admin_review <- renderText({
    sum(solicitudes()$Estado == "En revision")
  })
  
  output$admin_done <- renderText({
    sum(solicitudes()$Estado == "Atendida")
  })
  
  output$admin_chart <- renderPlot({
    df <- solicitudes()
    estados <- c("Recibida", "En revision", "Atendida")
    cantidades <- as.numeric(table(factor(df$Estado, levels = estados)))
    
    barplot(
      cantidades,
      names.arg = estados,
      col = c("#20b8a6", "#f2b85b", "#7667e8"),
      border = NA,
      ylim = c(0, max(1, max(cantidades) + 1)),
      ylab = "Cantidad de consultas",
      main = "Consultas segun estado",
      las = 1
    )
  })
  
  output$admin_recent_table <- renderTable({
    df <- solicitudes()
    if (nrow(df) == 0) {
      return(data.frame(Mensaje = "Aun no se han recibido consultas."))
    }
    df <- head(df[order(df$Codigo, decreasing = TRUE),
                  c("Codigo", "Estudiante", "Asunto", "Estado"), drop = FALSE], 5)
    df
  }, striped = TRUE, bordered = FALSE, hover = TRUE, rownames = FALSE)
  
  # ----------------------------------------------------------
  # BANDEJA GENERAL DEL ADMINISTRADOR
  # ----------------------------------------------------------
  
  solicitudes_admin_filtradas <- reactive({
    df <- solicitudes()
    estado <- input$admin_filter_status
    termino <- trimws(input$admin_search)
    
    if (!is.null(estado) && estado != "Todos") {
      df <- df[df$Estado == estado, , drop = FALSE]
    }
    
    if (!is.null(termino) && nzchar(termino)) {
      coincide <- grepl(
        termino,
        paste(df$Codigo, df$Estudiante, df$Tipo, df$Asunto),
        ignore.case = TRUE
      )
      df <- df[coincide, , drop = FALSE]
    }
    
    df
  })
  
  output$admin_all_table <- renderTable({
    df <- solicitudes_admin_filtradas()
    
    if (nrow(df) == 0) {
      return(data.frame(Mensaje = "No hay consultas que coincidan con el filtro."))
    }
    
    df[, c("Codigo", "Estudiante", "Tipo", "Asunto", "Fecha", "Estado"), drop = FALSE]
  }, striped = TRUE, bordered = FALSE, hover = TRUE, rownames = FALSE)
  
  output$admin_request_selector <- renderUI({
    df <- solicitudes()
    if (nrow(df) == 0) {
      return(
        div(class = "status-hint",
            icon("info-circle"),
            " Aun no existen solicitudes. Cuando un estudiante registre una consulta, podras seleccionarla aqui.")
      )
    }
    
    opciones <- setNames(df$Codigo, paste(df$Codigo, "·", df$Estudiante, "·", df$Asunto))
    codigo_actual <- input$admin_selected_code
    if (is.null(codigo_actual) || !codigo_actual %in% df$Codigo) {
      codigo_actual <- tail(df$Codigo, 1)
    }
    selectInput(
      "admin_selected_code",
      "Seleccionar solicitud para gestionar",
      choices = opciones,
      selected = codigo_actual
    )
  })
  
  output$admin_request_detail <- renderUI({
    df <- solicitudes()
    codigo <- input$admin_selected_code
    
    if (nrow(df) == 0 || is.null(codigo) || codigo == "") {
      return(
        div(class = "empty-state",
            div(class = "empty-icon", icon("folder-open")),
            strong("No hay una consulta seleccionada"),
            "Las solicitudes recibidas apareceran en este espacio.")
      )
    }
    
    fila <- df[df$Codigo == codigo, , drop = FALSE]
    if (nrow(fila) == 0) return(NULL)
    
    tagList(
      p(tags$strong("Codigo: "), fila$Codigo[1]),
      p(tags$strong("Estudiante: "), fila$Estudiante[1]),
      p(tags$strong("Tipo: "), fila$Tipo[1]),
      p(tags$strong("Asunto: "), fila$Asunto[1]),
      p(tags$strong("Fecha: "), fila$Fecha[1]),
      p(tags$strong("Estado actual: "), fila$Estado[1]),
      hr(),
      tags$strong("Descripcion"),
      p(fila$Descripcion[1]),
      if (nzchar(fila$Respuesta[1])) {
        tagList(hr(), tags$strong("Ultima respuesta"), p(fila$Respuesta[1]))
      }
    )
  })
  
  # ----------------------------------------------------------
  # ACTUALIZAR ESTADO Y NOTIFICAR AL ESTUDIANTE
  # ----------------------------------------------------------
  
  salida_actualizacion <- reactiveVal(NULL)
  
  output$admin_update_message <- renderUI({
    mensaje <- salida_actualizacion()
    if (is.null(mensaje)) return(NULL)
    div(class = "success-message", icon("check-circle"), " ", mensaje)
  })
  
  observeEvent(input$admin_save_update, {
    df <- solicitudes()
    codigo <- input$admin_selected_code
    
    if (nrow(df) == 0 || is.null(codigo) || codigo == "") {
      showNotification("No hay una consulta seleccionada para actualizar.", type = "error")
      return()
    }
    
    indice <- which(df$Codigo == codigo)
    
    if (length(indice) == 0) {
      showNotification("No se encontro la consulta seleccionada.", type = "error")
      return()
    }
    
    nuevo_estado <- input$admin_new_status
    respuesta <- trimws(input$admin_response)
    
    if (is.null(nuevo_estado) || nuevo_estado == "") {
      showNotification("Selecciona el nuevo estado de la consulta.", type = "error")
      return()
    }
    
    df$Estado[indice] <- nuevo_estado
    df$Respuesta[indice] <- respuesta
    solicitudes(df)
    
    mensaje <- paste(
      "El estado de", codigo, "se actualizo a", nuevo_estado, "."
    )
    
    nuevo_aviso <- data.frame(
      Estudiante = df$Estudiante[indice],
      Mensaje = paste("Tu consulta", codigo, "ahora se encuentra:", nuevo_estado,
                      if (nzchar(respuesta)) paste("| Respuesta:", respuesta) else ""),
      Fecha = format(Sys.time(), "%d/%m/%Y %H:%M"),
      stringsAsFactors = FALSE
    )
    
    avisos(rbind(avisos(), nuevo_aviso))
    salida_actualizacion(mensaje)
    
    showNotification("Actualizacion guardada y notificacion enviada al estudiante.",
                     type = "message", duration = 5)
    updateTextAreaInput(session, "admin_response", value = "")
  })
}

# ------------------------------------------------------------
# 3. INICIAR APLICACION
# ------------------------------------------------------------

shinyApp(ui = ui, server = server)
