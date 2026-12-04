# ============================================================
# COMERCIOTECH | SISTEMA DE GESTION COMERCIAL
# Prototipo desarrollado en RStudio y Shiny
# Datos simulados para demostracion academica
# ============================================================

# 1. INSTALACION Y CARGA DE PAQUETES
paquetes <- c(
  "shiny", "shinydashboard", "dplyr", "ggplot2",
  "DT", "lubridate", "jsonlite", "scales"
)

faltantes <- paquetes[
  !paquetes %in% rownames(installed.packages())
]

if (length(faltantes) > 0) {
  install.packages(faltantes, repos = "https://cloud.r-project.org")
}

# jsonlite se utiliza con jsonlite::write_json(), sin adjuntarlo
# para evitar conflictos de nombres con funciones de Shiny.
paquetes_cargar <- setdiff(paquetes, "jsonlite")
invisible(lapply(paquetes_cargar, library, character.only = TRUE))


# 2. GENERACION DE DATOS SIMULADOS
set.seed(123)

categorias <- c(
  "Electronicos", "Ropa", "Alimentos", "Muebles", "Deportes"
)

regiones <- c("Norte", "Sur", "Centro", "Este", "Oeste")
vendedores <- paste0("V-", 1001:1020)

# Catalogo simulado de productos por categoria
productos_por_categoria <- list(
  Electronicos = c("Laptop", "Smartphone", "Audifonos", "Teclado", "Mouse"),
  Ropa = c("Camiseta", "Pantalon", "Zapatillas", "Casaca", "Gorra"),
  Alimentos = c("Arroz", "Aceite", "Leche", "Fideos", "Azucar"),
  Muebles = c("Silla", "Mesa", "Escritorio", "Estante", "Sofa"),
  Deportes = c("Pelota", "Mancuernas", "Bicicleta", "Colchoneta", "Raqueta")
)

categoria_generada <- sample(
  categorias,
  5000,
  replace = TRUE,
  prob = c(0.30, 0.25, 0.20, 0.15, 0.10)
)

producto_generado <- vapply(
  categoria_generada,
  function(cat) sample(productos_por_categoria[[cat]], 1),
  character(1)
)

ventas <- data.frame(
  id_transaccion = 1:5000,
  fecha = sample(
    seq(as.Date("2024-01-01"), as.Date("2024-12-31"), by = "day"),
    5000,
    replace = TRUE
  ),
  region = sample(regiones, 5000, replace = TRUE),
  vendedor = sample(vendedores, 5000, replace = TRUE),
  categoria = categoria_generada,
  producto = producto_generado,
  monto = round(rlnorm(5000, meanlog = 5, sdlog = 0.8), 2),
  unidades = sample(1:15, 5000, replace = TRUE)
) %>%
  mutate(
    mes = month(fecha, label = TRUE, abbr = FALSE),
    trimestre = quarter(fecha),
    año = year(fecha),
    ticket_promedio = monto / unidades
  )


# 3. INTERFAZ DE USUARIO (UI)
ui <- dashboardPage(
  skin = "blue",

  dashboardHeader(
    title = "COMERCIOTECH",
    titleWidth = 280
  ),

  dashboardSidebar(
    width = 280,

    sidebarMenu(
      id = "menu_principal",
      menuItem(
        "Resumen comercial",
        tabName = "dashboard",
        icon = icon("chart-line")
      ),
      menuItem(
        "Analisis comercial",
        tabName = "analisis",
        icon = icon("chart-bar")
      ),
      menuItem(
        "Transacciones",
        tabName = "detalle",
        icon = icon("table")
      ),
      menuItem(
        "Exportar reportes",
        tabName = "exportar",
        icon = icon("download")
      )
    ),

    div(
      class = "sidebar-filters",
      h4("FILTROS DE CONSULTA"),
      p("Personaliza el periodo y los datos que deseas analizar."),

      dateRangeInput(
        inputId = "rango_fechas",
        label = "Periodo:",
        start = "2024-01-01",
        end = "2024-12-31",
        min = "2024-01-01",
        max = "2024-12-31",
        format = "dd/mm/yyyy",
        language = "es",
        separator = " hasta "
      ),

      selectInput(
        inputId = "region_sel",
        label = "Region:",
        choices = c("Todas las regiones", regiones),
        selected = "Todas las regiones"
      ),

      checkboxGroupInput(
        inputId = "categoria_sel",
        label = "Categorias:",
        choices = categorias,
        selected = categorias
      ),

      actionButton(
        inputId = "actualizar",
        label = "Aplicar filtros",
        icon = icon("filter"),
        class = "btn-primary btn-block"
      ),

      br(),
      div(
        class = "sidebar-note",
        icon("database"),
        strong(" Datos de demostracion"),
        p("Este prototipo utiliza 5.000 transacciones simuladas.")
      )
    )
  ),

  dashboardBody(
    tags$head(
      tags$style(HTML("
        /* PALETA Y ESTILO GENERAL */
        body, .content-wrapper, .right-side {
          background: #f3f6fa !important;
          color: #243247;
          font-family: 'Segoe UI', Arial, sans-serif;
        }

        .skin-blue .main-header .logo {
          background: #14263d !important;
          color: #ffffff !important;
          font-weight: 700;
          letter-spacing: 1px;
        }

        .skin-blue .main-header .navbar {
          background: #14263d !important;
        }

        .skin-blue .main-sidebar {
          background: #1b2e46 !important;
        }

        .skin-blue .sidebar-menu > li > a {
          color: #dbe5ef !important;
          padding: 13px 10px;
        }

        .skin-blue .sidebar-menu > li.active > a,
        .skin-blue .sidebar-menu > li:hover > a {
          color: #ffffff !important;
          background: #29435f !important;
          border-left: 4px solid #25b6a4;
        }

        .content {
          padding: 22px 24px;
        }

        .page-heading {
          display: flex;
          justify-content: space-between;
          align-items: center;
          flex-wrap: wrap;
          margin: 4px 0 18px 0;
        }

        .page-heading h2 {
          margin: 0;
          color: #172b45;
          font-size: 26px;
          font-weight: 700;
        }

        .page-heading p {
          margin: 6px 0 0 0;
          color: #718096;
          font-size: 13px;
        }

        .demo-label {
          display: inline-block;
          background: #e7f5f3;
          color: #167f73;
          border: 1px solid #c8e9e4;
          border-radius: 20px;
          padding: 8px 13px;
          font-size: 12px;
          font-weight: 600;
        }

        .status-banner {
          background: #ffffff;
          border: 1px solid #e3eaf2;
          border-left: 4px solid #25a99a;
          border-radius: 8px;
          padding: 12px 16px;
          margin-bottom: 17px;
          color: #40516a;
          box-shadow: 0 2px 8px rgba(25, 45, 70, 0.04);
        }

        .status-warning {
          border-left-color: #e0a23b;
        }

        .small-box {
          border-radius: 11px !important;
          box-shadow: 0 4px 14px rgba(24, 43, 66, 0.08);
          overflow: hidden;
          min-height: 116px;
        }

        .small-box h3 {
          font-size: 27px !important;
          font-weight: 700;
        }

        .small-box p {
          font-size: 13px;
          font-weight: 500;
        }

        .small-box .icon-large {
          top: 14px;
          right: 14px;
        }

        .box {
          border: 1px solid #e5ebf2 !important;
          border-top: 0 !important;
          border-radius: 11px !important;
          box-shadow: 0 4px 14px rgba(24, 43, 66, 0.06);
          overflow: hidden;
        }

        .box.box-solid > .box-header {
          background: #ffffff !important;
          color: #20334c !important;
          border-bottom: 1px solid #e8edf3;
          padding: 14px 16px;
        }

        .box.box-solid.box-primary > .box-header,
        .box.box-solid.box-info > .box-header,
        .box.box-solid.box-success > .box-header,
        .box.box-solid.box-warning > .box-header {
          background: #ffffff !important;
          color: #20334c !important;
        }

        .box-title {
          font-weight: 700 !important;
          font-size: 15px !important;
        }

        .box-body {
          padding: 17px;
          background: #ffffff;
        }

        .sidebar-filters {
          padding: 15px 15px 20px 15px;
          color: #e7edf5;
        }

        .sidebar-filters h4 {
          color: #ffffff;
          font-size: 13px;
          font-weight: 700;
          letter-spacing: 1px;
          margin: 7px 0 8px 0;
        }

        .sidebar-filters p {
          color: #b9c8d8;
          font-size: 12px;
          line-height: 1.5;
        }

        .sidebar-filters label {
          color: #e7edf5;
          font-weight: 600;
          font-size: 12px;
        }

        .sidebar-filters .form-control {
          border-radius: 6px;
          border: 1px solid #d7e0ea;
          box-shadow: none;
        }

        .sidebar-filters .btn {
          border-radius: 7px;
          font-weight: 600;
          padding: 10px;
          margin-top: 8px;
        }

        .sidebar-note {
          background: rgba(255,255,255,0.07);
          border: 1px solid rgba(255,255,255,0.12);
          border-radius: 8px;
          padding: 11px;
          margin-top: 15px;
          color: #dce7f2;
          font-size: 12px;
        }

        .sidebar-note p {
          margin: 5px 0 0 0;
        }

        .insight-card {
          background: #ffffff;
          border: 1px solid #e3eaf2;
          border-left: 4px solid #25a99a;
          border-radius: 9px;
          padding: 13px 16px;
          margin-bottom: 17px;
          color: #40516a;
        }

        .insight-card strong {
          color: #1d344e;
        }

        .export-card {
          background: #f7f9fc;
          border: 1px solid #e5ebf2;
          border-radius: 9px;
          padding: 16px;
          margin-bottom: 14px;
        }

        .btn-success {
          background: #168b7e;
          border-color: #168b7e;
        }

        .btn-success:hover {
          background: #117468;
          border-color: #117468;
        }

        table.dataTable thead th {
          background: #edf2f7;
          color: #263b53;
          border-bottom: 1px solid #dce5ee !important;
        }

        .dataTables_wrapper .dataTables_filter input,
        .dataTables_wrapper .dataTables_length select {
          border: 1px solid #d7e0ea;
          border-radius: 5px;
          padding: 5px;
        }

        @media (max-width: 767px) {
          .content { padding: 12px; }
          .page-heading h2 { font-size: 21px; }
        }
      "))
    ),

    fluidRow(
      column(
        width = 12,
        div(
          class = "page-heading",
          div(
            h2("Panel de analisis comercial"),
            p("Analiza tendencias mensuales, regiones, productos y rendimiento comercial.")
          ),
          div(
            class = "demo-label",
            icon("database"),
            " PROTOTIPO CON DATOS SIMULADOS"
          )
        )
      )
    ),

    fluidRow(
      column(width = 12, uiOutput("estado_ui"))
    ),

    tabItems(
      # PESTAÑA 1: RESUMEN COMERCIAL
      tabItem(
        tabName = "dashboard",

        fluidRow(
          valueBoxOutput("kpi_ventas_totales", width = 3),
          valueBoxOutput("kpi_transacciones", width = 3),
          valueBoxOutput("kpi_ticket_promedio", width = 3),
          valueBoxOutput("kpi_unidades", width = 3)
        ),

        fluidRow(
          column(width = 12, uiOutput("insight_categoria"))
        ),

        fluidRow(
          box(
            title = "Evolucion de ventas",
            status = "primary",
            solidHeader = TRUE,
            width = 8,
            plotOutput("grafico_tendencia", height = "330px")
          ),
          box(
            title = "Participacion por categoria",
            status = "info",
            solidHeader = TRUE,
            width = 4,
            plotOutput("grafico_torta", height = "330px")
          )
        ),

        fluidRow(
          box(
            title = "Top 10 vendedores",
            status = "success",
            solidHeader = TRUE,
            width = 12,
            plotOutput("grafico_vendedores", height = "330px")
          )
        )
      ),

      # PESTAÑA 2: ANALISIS COMERCIAL
      tabItem(
        tabName = "analisis",
        fluidRow(
          box(
            title = "Comparacion mensual de ventas",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            p(
              "Compara cada mes con el mes anterior dentro del periodo filtrado. La primera columna funciona como referencia.",
              style = "color:#718096; margin-bottom:12px;"
            ),
            plotOutput("grafico_comparacion_mensual", height = "320px")
          )
        ),
        fluidRow(
          box(
            title = "Ventas por region",
            status = "info",
            solidHeader = TRUE,
            width = 6,
            plotOutput("grafico_regiones", height = "330px")
          ),
          box(
            title = "Productos mas vendidos",
            status = "success",
            solidHeader = TRUE,
            width = 6,
            plotOutput("grafico_productos", height = "330px")
          )
        ),
        fluidRow(
          box(
            title = "Rendimiento de productos",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            DT::DTOutput("tabla_productos")
          )
        )
      ),

      # PESTAÑA 3: TRANSACCIONES
      tabItem(
        tabName = "detalle",
        fluidRow(
          box(
            title = "Detalle de transacciones",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            p(
              "Consulta, busca, ordena y descarga los registros incluidos en los filtros.",
              style = "color:#718096; margin-bottom:15px;"
            ),
            DT::DTOutput("tabla_detalle")
          )
        )
      ),

      # PESTAÑA 3: EXPORTACION
      tabItem(
        tabName = "exportar",
        fluidRow(
          box(
            title = "Centro de reportes",
            status = "primary",
            solidHeader = TRUE,
            width = 8,

            div(
              class = "export-card",
              h4("Descargar informacion filtrada"),
              p(
                "Selecciona el formato en el que deseas guardar los resultados.",
                style = "color:#718096;"
              ),

              radioButtons(
                inputId = "formato_export",
                label = "Formato del archivo:",
                choices = c(
                  "CSV - Para Excel" = "csv",
                  "JSON - Integracion de datos" = "json",
                  "PDF - Resumen ejecutivo" = "pdf"
                ),
                selected = "csv",
                inline = FALSE
              ),

              downloadButton(
                outputId = "btn_exportar",
                label = "Descargar reporte",
                class = "btn-success"
              )
            )
          ),

          box(
            title = "Informacion del reporte",
            status = "info",
            solidHeader = TRUE,
            width = 4,
            uiOutput("resumen_exportacion")
          )
        )
      )
    ),

    tags$div(
      style = "text-align:center; color:#8a98a9; font-size:11px; padding:15px;",
      "COMERCIOTECH | Prototipo academico de gestion comercial"
    )
  )
)


# 4. LOGICA DEL SERVIDOR (SERVER)
server <- function(input, output, session) {

  # FILTRADO DE DATOS AL PRESIONAR EL BOTON
  datos_filtrados <- eventReactive(input$actualizar, {

    req(input$rango_fechas)

    datos <- ventas %>%
      filter(
        fecha >= input$rango_fechas[1],
        fecha <= input$rango_fechas[2],
        categoria %in% input$categoria_sel
      )

    if (!is.null(input$region_sel) &&
        input$region_sel != "Todas las regiones") {
      datos <- datos %>%
        filter(region == input$region_sel)
    }

    datos

  }, ignoreNULL = FALSE)


  # FORMATO DE MONEDA
  formato_monto <- function(x) {
    paste0(
      "$",
      formatC(
        x,
        format = "f",
        digits = 2,
        big.mark = ",",
        decimal.mark = "."
      )
    )
  }


  # MENSAJE DE ESTADO
  output$estado_ui <- renderUI({

    d <- datos_filtrados()

    if (nrow(d) == 0) {
      div(
        class = "status-banner status-warning",
        icon("exclamation-circle"),
        " No se encontraron transacciones. Revisa los filtros seleccionados."
      )
    } else {
      div(
        class = "status-banner",
        icon("check-circle"),
        paste0(
          " Consulta lista: ",
          format(nrow(d), big.mark = ","),
          " transacciones encontradas. Ultima actualizacion: ",
          format(Sys.time(), "%d/%m/%Y %H:%M")
        )
      )
    }
  })


  # KPI 1: VENTAS TOTALES
  output$kpi_ventas_totales <- renderValueBox({

    d <- datos_filtrados()
    total <- sum(d$monto, na.rm = TRUE)

    valueBox(
      value = formato_monto(total),
      subtitle = "Ventas totales",
      icon = icon("dollar-sign"),
      color = "green"
    )
  })


  # KPI 2: TRANSACCIONES
  output$kpi_transacciones <- renderValueBox({

    d <- datos_filtrados()

    valueBox(
      value = format(nrow(d), big.mark = ","),
      subtitle = "Transacciones realizadas",
      icon = icon("exchange-alt"),
      color = "aqua"
    )
  })


  # KPI 3: TICKET PROMEDIO POR TRANSACCION
  output$kpi_ticket_promedio <- renderValueBox({

    d <- datos_filtrados()

    promedio <- if (nrow(d) > 0) {
      mean(d$monto, na.rm = TRUE)
    } else {
      0
    }

    valueBox(
      value = formato_monto(promedio),
      subtitle = "Ticket promedio por transaccion",
      icon = icon("receipt"),
      color = "purple"
    )
  })


  # KPI 4: UNIDADES VENDIDAS
  output$kpi_unidades <- renderValueBox({

    d <- datos_filtrados()

    valueBox(
      value = format(sum(d$unidades, na.rm = TRUE), big.mark = ","),
      subtitle = "Unidades vendidas",
      icon = icon("boxes"),
      color = "yellow"
    )
  })


  # INSIGHT: CATEGORIA CON MAYORES VENTAS
  output$insight_categoria <- renderUI({

    d <- datos_filtrados()

    if (nrow(d) == 0) {
      return(
        div(
          class = "insight-card",
          "No hay informacion suficiente para identificar la categoria lider."
        )
      )
    }

    top <- d %>%
      group_by(categoria) %>%
      summarise(total = sum(monto), .groups = "drop") %>%
      arrange(desc(total)) %>%
      slice(1)

    div(
      class = "insight-card",
      icon("trophy", style = "color:#d69e36;"),
      " Categoria con mayor venta: ",
      strong(as.character(top$categoria[1])),
      paste0(" | Total: ", formato_monto(top$total[1]))
    )
  })


  # GRAFICO 1: EVOLUCION MENSUAL DE VENTAS
  output$grafico_tendencia <- renderPlot({

    d <- datos_filtrados()

    shiny::validate(
      shiny::need(
        nrow(d) > 0,
        "No hay datos para los filtros seleccionados."
      )
    )

    mensual <- d %>%
      mutate(periodo = lubridate::floor_date(fecha, unit = "month")) %>%
      group_by(periodo) %>%
      summarise(total_ventas = sum(monto), .groups = "drop")

    ggplot(mensual, aes(x = periodo, y = total_ventas)) +
      geom_area(fill = "#d9efec", alpha = 0.9) +
      geom_line(color = "#168b7e", linewidth = 1.3) +
      geom_point(color = "#168b7e", size = 2.5) +
      scale_x_date(date_labels = "%b %Y", date_breaks = "1 month") +
      scale_y_continuous(
        labels = scales::dollar_format(scale = 1 / 1000, suffix = "k")
      ) +
      labs(
        title = "Ventas agrupadas por mes",
        x = NULL,
        y = "Monto de ventas"
      ) +
      theme_minimal(base_size = 12) +
      theme(
        plot.title = element_text(face = "bold", color = "#243b53"),
        panel.grid.minor = element_blank(),
        axis.text.x = element_text(angle = 35, hjust = 1),
        panel.grid.major = element_line(color = "#e8edf3")
      )
  })


  # GRAFICO 2: DISTRIBUCION POR CATEGORIA
  output$grafico_torta <- renderPlot({

    d <- datos_filtrados()

    shiny::validate(
      shiny::need(nrow(d) > 0, "No hay datos para mostrar.")
    )

    resumen <- d %>%
      group_by(categoria) %>%
      summarise(total = sum(monto), .groups = "drop") %>%
      mutate(
        porcentaje = total / sum(total) * 100,
        etiqueta = paste0(round(porcentaje, 1), "%")
      )

    ggplot(resumen, aes(x = "", y = total, fill = categoria)) +
      geom_col(width = 1, color = "white", linewidth = 1) +
      coord_polar(theta = "y") +
      geom_text(
        aes(label = etiqueta),
        position = position_stack(vjust = 0.5),
        color = "white",
        fontface = "bold",
        size = 4
      ) +
      scale_fill_brewer(palette = "Set2", name = "Categoria") +
      labs(title = "Participacion en ventas") +
      theme_void() +
      theme(
        plot.title = element_text(
          face = "bold",
          color = "#243b53",
          hjust = 0.5
        ),
        legend.position = "bottom",
        legend.title = element_text(face = "bold")
      )
  })


  # GRAFICO 3: TOP 10 VENDEDORES
  output$grafico_vendedores <- renderPlot({

    d <- datos_filtrados()

    shiny::validate(
      shiny::need(nrow(d) > 0, "No hay datos para mostrar.")
    )

    top <- d %>%
      group_by(vendedor) %>%
      summarise(
        total_ventas = sum(monto),
        transacciones = n(),
        unidades = sum(unidades),
        region_principal = names(sort(table(region), decreasing = TRUE))[1],
        .groups = "drop"
      ) %>%
      arrange(desc(total_ventas)) %>%
      slice_head(n = 10)

    ggplot(
      top,
      aes(
        x = reorder(vendedor, total_ventas),
        y = total_ventas / 1000,
        fill = region_principal
      )
    ) +
      geom_col(width = 0.68, show.legend = TRUE) +
      geom_text(
        aes(label = paste0("$", round(total_ventas / 1000, 1), "k")),
        hjust = -0.12,
        size = 3.6,
        color = "#34445a"
      ) +
      coord_flip() +
      scale_y_continuous(
        expand = expansion(mult = c(0, 0.22)),
        labels = scales::dollar_format(suffix = "k")
      ) +
      scale_fill_brewer(palette = "Set2", name = "Region principal") +
      labs(
        x = NULL,
        y = "Ventas (miles)",
        subtitle = "Ordenados de mayor a menor venta"
      ) +
      theme_minimal(base_size = 12) +
      theme(
        plot.subtitle = element_text(color = "#718096"),
        panel.grid.minor = element_blank(),
        panel.grid.major.y = element_blank(),
        legend.position = "bottom"
      )
  })


  # COMPARACION MENSUAL DE VENTAS
  output$grafico_comparacion_mensual <- renderPlot({

    d <- datos_filtrados()

    shiny::validate(
      shiny::need(nrow(d) > 0, "No hay datos para comparar en este periodo.")
    )

    mensual <- d %>%
      mutate(periodo = lubridate::floor_date(fecha, unit = "month")) %>%
      group_by(periodo) %>%
      summarise(ventas = sum(monto), .groups = "drop") %>%
      arrange(periodo) %>%
      mutate(
        ventas_mes_anterior = dplyr::lag(ventas),
        variacion = ifelse(
          is.na(ventas_mes_anterior) | ventas_mes_anterior == 0,
          NA_real_,
          (ventas / ventas_mes_anterior - 1) * 100
        ),
        estado = ifelse(
          is.na(variacion),
          "Referencia",
          ifelse(variacion >= 0, "Aumento", "Disminucion")
        ),
        etiqueta = ifelse(
          is.na(variacion),
          "Base",
          paste0(ifelse(variacion > 0, "+", ""), round(variacion, 1), "%")
        )
      )

    ggplot(mensual, aes(x = periodo, y = ventas, fill = estado)) +
      geom_col(width = 23) +
      geom_text(
        aes(label = etiqueta),
        vjust = -0.45,
        size = 3.7,
        color = "#34445a"
      ) +
      scale_fill_manual(
        values = c(
          "Referencia" = "#8a9bad",
          "Aumento" = "#168b7e",
          "Disminucion" = "#d97757"
        ),
        name = "Variacion mensual"
      ) +
      scale_x_date(date_labels = "%b %Y", date_breaks = "1 month") +
      scale_y_continuous(
        labels = scales::dollar_format(scale = 1 / 1000, suffix = "k"),
        expand = expansion(mult = c(0, 0.18))
      ) +
      labs(
        x = NULL,
        y = "Ventas (miles)",
        caption = "El porcentaje compara cada mes con el mes anterior disponible en los filtros."
      ) +
      theme_minimal(base_size = 12) +
      theme(
        plot.caption = element_text(color = "#718096", hjust = 0),
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank(),
        legend.position = "bottom"
      )
  })


  # ANALISIS DE VENTAS POR REGION
  output$grafico_regiones <- renderPlot({

    d <- datos_filtrados()

    shiny::validate(
      shiny::need(nrow(d) > 0, "No hay datos regionales para mostrar.")
    )

    resumen_region <- d %>%
      group_by(region) %>%
      summarise(
        ventas = sum(monto),
        transacciones = n(),
        .groups = "drop"
      ) %>%
      arrange(ventas)

    ggplot(
      resumen_region,
      aes(x = reorder(region, ventas), y = ventas / 1000)
    ) +
      geom_col(fill = "#287c9e", width = 0.68) +
      geom_text(
        aes(label = paste0("$", round(ventas / 1000, 1), "k")),
        hjust = -0.12,
        color = "#34445a",
        size = 3.5
      ) +
      coord_flip() +
      scale_y_continuous(
        labels = scales::dollar_format(suffix = "k"),
        expand = expansion(mult = c(0, 0.22))
      ) +
      labs(x = NULL, y = "Ventas (miles)") +
      theme_minimal(base_size = 12) +
      theme(
        panel.grid.minor = element_blank(),
        panel.grid.major.y = element_blank()
      )
  })


  # RANKING DE PRODUCTOS MAS VENDIDOS POR UNIDADES
  output$grafico_productos <- renderPlot({

    d <- datos_filtrados()

    shiny::validate(
      shiny::need(nrow(d) > 0, "No hay productos para mostrar.")
    )

    top_productos <- d %>%
      group_by(producto, categoria) %>%
      summarise(
        unidades_vendidas = sum(unidades),
        ingresos = sum(monto),
        .groups = "drop"
      ) %>%
      arrange(desc(unidades_vendidas)) %>%
      slice_head(n = 10)

    ggplot(
      top_productos,
      aes(
        x = reorder(producto, unidades_vendidas),
        y = unidades_vendidas,
        fill = categoria
      )
    ) +
      geom_col(width = 0.68) +
      geom_text(
        aes(label = scales::comma(unidades_vendidas)),
        hjust = -0.12,
        color = "#34445a",
        size = 3.4
      ) +
      coord_flip() +
      scale_y_continuous(expand = expansion(mult = c(0, 0.20))) +
      scale_fill_brewer(palette = "Set2", name = "Categoria") +
      labs(x = NULL, y = "Unidades vendidas") +
      theme_minimal(base_size = 12) +
      theme(
        panel.grid.minor = element_blank(),
        panel.grid.major.y = element_blank(),
        legend.position = "bottom"
      )
  })


  # TABLA RESUMEN DE LOS 10 PRODUCTOS MAS VENDIDOS
  output$tabla_productos <- DT::renderDT({

    d <- datos_filtrados()

    shiny::validate(
      shiny::need(nrow(d) > 0, "No hay productos para resumir.")
    )

    resumen <- d %>%
      group_by(categoria, producto) %>%
      summarise(
        unidades_vendidas = sum(unidades),
        ingresos = sum(monto),
        transacciones = n(),
        .groups = "drop"
      ) %>%
      arrange(desc(unidades_vendidas)) %>%
      slice_head(n = 10) %>%
      select(
        Categoria = categoria,
        Producto = producto,
        `Unidades vendidas` = unidades_vendidas,
        `Ingresos ($)` = ingresos,
        Transacciones = transacciones
      )

    DT::datatable(
      resumen,
      rownames = FALSE,
      options = list(
        pageLength = 10,
        dom = "tip",
        scrollX = TRUE
      )
    ) %>%
      DT::formatCurrency(
        columns = "Ingresos ($)",
        currency = "$",
        interval = 3,
        mark = ",",
        dec.mark = "."
      )
  })


  # TABLA INTERACTIVA DE TRANSACCIONES
  output$tabla_detalle <- DT::renderDT({

    d <- datos_filtrados()

    shiny::validate(
      shiny::need(
        nrow(d) > 0,
        "No hay transacciones para mostrar."
      )
    )

    tabla <- d %>%
      select(
        `ID de transaccion` = id_transaccion,
        Fecha = fecha,
        Region = region,
        Vendedor = vendedor,
        Categoria = categoria,
        Producto = producto,
        `Monto ($)` = monto,
        Unidades = unidades,
        `Ticket promedio ($)` = ticket_promedio
      ) %>%
      arrange(desc(Fecha))

    DT::datatable(
      tabla,
      extensions = "Buttons",
      options = list(
        pageLength = 10,
        scrollX = TRUE,
        dom = "Bfrtip",
        buttons = c("copy", "csv", "excel"),
        language = list(
          emptyTable = "No hay datos disponibles",
          info = "Mostrando _START_ a _END_ de _TOTAL_ registros",
          infoEmpty = "Mostrando 0 a 0 de 0 registros",
          infoFiltered = "(filtrado de _MAX_ registros totales)",
          lengthMenu = "Mostrar _MENU_ registros",
          loadingRecords = "Cargando...",
          processing = "Procesando...",
          search = "Buscar:",
          zeroRecords = "No se encontraron resultados",
          paginate = list(
            first = "Primero",
            last = "Ultimo",
            `next` = "Siguiente",
            previous = "Anterior"
          )
        )
      ),
      filter = "top",
      rownames = FALSE
    ) %>%
      DT::formatCurrency(
        columns = c(7, 9),
        currency = "$",
        interval = 3,
        mark = ",",
        dec.mark = "."
      )
  })


  # RESUMEN DEL CENTRO DE REPORTES
  output$resumen_exportacion <- renderUI({

    d <- datos_filtrados()

    div(
      h4("Contenido del reporte"),
      tags$ul(
        tags$li(paste("Transacciones:", format(nrow(d), big.mark = ","))),
        tags$li(paste("Unidades:", format(sum(d$unidades), big.mark = ","))),
        tags$li(paste("Ventas totales:", formato_monto(sum(d$monto))))
      ),
      hr(),
      p(
        "Los archivos descargados respetan los filtros aplicados.",
        style = "color:#718096; font-size:12px;"
      ),
      p(
        "Los datos son simulados y se utilizan con fines demostrativos.",
        style = "color:#718096; font-size:12px;"
      )
    )
  })


  # PREPARACION DE DATOS PARA EXPORTAR
  datos_exportar <- reactive({

    datos_filtrados() %>%
      select(
        id_transaccion,
        fecha,
        region,
        vendedor,
        categoria,
        producto,
        monto,
        unidades,
        ticket_promedio
      )
  })


  # DESCARGA CSV, JSON Y PDF
  output$btn_exportar <- downloadHandler(

    filename = function() {
      paste0(
        "reporte_comercial_",
        format(Sys.Date(), "%Y%m%d"),
        ".",
        input$formato_export
      )
    },

    content = function(file) {

      d <- datos_exportar()

      if (input$formato_export == "csv") {

        write.csv(
          d,
          file,
          row.names = FALSE,
          fileEncoding = "UTF-8"
        )

      } else if (input$formato_export == "json") {

        jsonlite::write_json(
          d,
          path = file,
          pretty = TRUE,
          dataframe = "rows",
          auto_unbox = TRUE
        )

      } else if (input$formato_export == "pdf") {

        grDevices::pdf(file, width = 8.27, height = 11.69)
        on.exit(grDevices::dev.off(), add = TRUE)

        graphics::plot.new()
        graphics::plot.window(
          xlim = c(0, 1),
          ylim = c(0, 1)
        )

        ticket <- if (nrow(d) > 0) {
          mean(d$monto, na.rm = TRUE)
        } else {
          0
        }

        lineas <- c(
          "REPORTE DE GESTION COMERCIAL",
          paste("Fecha de generacion:", Sys.Date()),
          paste("Region seleccionada:", input$region_sel),
          paste("Transacciones:", nrow(d)),
          paste("Unidades vendidas:", sum(d$unidades)),
          paste("Ventas totales:", formato_monto(sum(d$monto))),
          paste("Ticket promedio:", formato_monto(ticket)),
          "",
          "VENTAS POR CATEGORIA"
        )

        if (nrow(d) > 0) {

          resumen <- d %>%
            group_by(categoria) %>%
            summarise(
              total = sum(monto),
              .groups = "drop"
            ) %>%
            arrange(desc(total))

          montos_categoria <- formatC(
            resumen$total,
            format = "f",
            digits = 2,
            big.mark = ",",
            decimal.mark = "."
          )

          lineas <- c(
            lineas,
            paste0(
              "- ",
              resumen$categoria,
              ": $",
              montos_categoria
            ),
            "",
            "TOP 5 PRODUCTOS POR UNIDADES"
          )

          resumen_productos <- d %>%
            group_by(producto) %>%
            summarise(unidades = sum(unidades), .groups = "drop") %>%
            arrange(desc(unidades)) %>%
            slice_head(n = 5)

          lineas <- c(
            lineas,
            paste0(
              "- ",
              resumen_productos$producto,
              ": ",
              resumen_productos$unidades,
              " unidades"
            )
          )

        } else {

          lineas <- c(
            lineas,
            "No hay datos para los filtros seleccionados."
          )
        }

        posiciones <- seq(
          from = 0.92,
          to = 0.08,
          length.out = length(lineas)
        )

        # graphics::text admite vectores; no hace falta un bucle for.
        graphics::text(
          x = rep(0.05, length(lineas)),
          y = posiciones,
          labels = lineas,
          adj = c(0, 1),
          cex = 0.85,
          col = "#34445a"
        )
      }
    }
  )
}


# 5. EJECUCION DE LA APLICACION
shinyApp(ui = ui, server = server)
