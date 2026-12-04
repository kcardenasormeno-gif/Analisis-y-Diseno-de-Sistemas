# =========================================================
# CÓDIGO 1: MAPA DE PROCESOS CON DiagrammeR
# =========================================================

# Instalar solo si no lo tienes
# install.packages("DiagrammeR")

library(DiagrammeR)

grViz("
digraph mapa_procesos {

  graph [
    rankdir = TB,
    bgcolor = white,
    nodesep = 0.5,
    ranksep = 0.7
  ]

  node [
    shape = box,
    style = 'rounded,filled',
    fontname = Helvetica,
    fontsize = 11
  ]

  edge [
    color = '#607D8B',
    arrowsize = 0.7
  ]

  # ======================================
  # PROCESOS ESTRATÉGICOS
  # ======================================

  subgraph cluster_estrategicos {

    label = 'PROCESOS ESTRATÉGICOS'
    color = '#90CAF9'
    style = 'rounded,dashed'

    A [
      label = 'Dirección y Gestión Académica',
      fillcolor = '#BBDEFB'
    ]

    B [
      label = 'Seguimiento del rendimiento estudiantil',
      fillcolor = '#BBDEFB'
    ]

    A -> B
  }

  # ======================================
  # PROCESOS CLAVE
  # ======================================

  subgraph cluster_clave {

    label = 'PROCESOS CLAVE'
    color = '#81C784'
    style = 'rounded,dashed'

    C [
      label = 'Registro de información académica',
      fillcolor = '#C8E6C9'
    ]

    D [
      label = 'Validación de datos',
      fillcolor = '#C8E6C9'
    ]

    E [
      label = 'Procesamiento de evaluaciones',
      fillcolor = '#C8E6C9'
    ]

    F [
      label = 'Clasificación académica',
      fillcolor = '#C8E6C9'
    ]

    G [
      label = 'Generación de reportes',
      fillcolor = '#C8E6C9'
    ]

    C -> D
    D -> E
    E -> F
    F -> G
  }

  # ======================================
  # PROCESOS DE SOPORTE
  # ======================================

  subgraph cluster_soporte {

    label = 'PROCESOS DE SOPORTE'
    color = '#FFB74D'
    style = 'rounded,dashed'

    H [
      label = 'Administración del sistema',
      fillcolor = '#FFE0B2'
    ]

    I [
      label = 'Gestión de base de datos',
      fillcolor = '#FFE0B2'
    ]

    J [
      label = 'Recursos tecnológicos',
      fillcolor = '#FFE0B2'
    ]
  }

  # ======================================
  # RELACIONES ENTRE PROCESOS
  # ======================================

  B -> C

  H -> C [style = dashed]
  I -> G [style = dashed]
  J -> H [style = dashed]

}
")

# =========================================================
# CÓDIGO 2: MAPA DE INTERRELACIONES CON igraph
# =========================================================

# Instalar solo si no lo tienes
# install.packages("igraph")

library(igraph)

# ======================================
# CREAR NODOS
# ======================================

nodos <- data.frame(
  
  id = 1:8,
  
  nombre = c(
    "Dirección Académica",
    "Docentes",
    "Estudiantes",
    "Sistema de Control Académico",
    "Administrador Académico",
    "Base de Datos Académica",
    "Reportes Académicos",
    "Recursos Tecnológicos"
  ),
  
  tipo = c(
    "Estratégico",
    "Clave",
    "Clave",
    "Clave",
    "Soporte",
    "Soporte",
    "Clave",
    "Soporte"
  )
)

# ======================================
# CREAR RELACIONES
# ======================================

relaciones <- data.frame(
  
  from = c(
    2,  # Docentes
    3,  # Estudiantes
    5,  # Administrador Académico
    4,  # Sistema
    6,  # Base de Datos
    4,  # Sistema
    7,  # Reportes
    8,  # Recursos Tecnológicos
    1   # Dirección Académica
  ),
  
  to = c(
    4,  # Sistema
    4,  # Sistema
    4,  # Sistema
    6,  # Base de Datos
    4,  # Sistema
    7,  # Reportes
    1,  # Dirección Académica
    4,  # Sistema
    2   # Docentes
  ),
  
  tipo = c(
    "Información",
    "Información",
    "Control",
    "Recurso",
    "Información",
    "Información",
    "Control",
    "Recurso",
    "Control"
  ),
  
  descripcion = c(
    "Registro de notas, evaluaciones y resultados",
    "Consulta de resultados académicos",
    "Gestión y configuración del sistema",
    "Almacenamiento y consulta de información",
    "Recuperación de datos registrados",
    "Generación de resultados procesados",
    "Apoyo para la toma de decisiones",
    "Soporte para la operación del sistema",
    "Seguimiento de procesos académicos"
  )
)

# ======================================
# CREAR GRAFO
# ======================================

grafo <- graph_from_data_frame(
  relaciones,
  vertices = nodos,
  directed = TRUE
)

# ======================================
# CONFIGURAR NODOS
# ======================================

V(grafo)$label <- V(grafo)$nombre

V(grafo)$size <- 35

V(grafo)$color <- ifelse(
  V(grafo)$tipo == "Estratégico",
  "#90CAF9",
  ifelse(
    V(grafo)$tipo == "Clave",
    "#A5D6A7",
    "#FFCC80"
  )
)

# ======================================
# CONFIGURAR ARISTAS SEGÚN TIPO DE FLUJO
# ======================================

E(grafo)$color <- ifelse(
  E(grafo)$tipo == "Información",
  "#1565C0",
  ifelse(
    E(grafo)$tipo == "Recurso",
    "#2E7D32",
    "#C62828"
  )
)

E(grafo)$label <- E(grafo)$tipo

# ======================================
# MOSTRAR GRAFO
# ======================================

plot(
  grafo,
  
  vertex.label = V(grafo)$nombre,
  vertex.label.color = "black",
  vertex.label.cex = 0.75,
  
  vertex.size = 35,
  
  edge.arrow.size = 0.5,
  edge.label.cex = 0.65,
  edge.curved = 0.1,
  
  layout = layout_with_fr(grafo),
  
  main = "Grafo de Interrelaciones del Sistema de Control Académico"
)

# ======================================
# LEYENDA DE FLUJOS
# ======================================

legend(
  "topleft",
  
  legend = c(
    "Información",
    "Recurso",
    "Control"
  ),
  
  col = c(
    "#1565C0",
    "#2E7D32",
    "#C62828"
  ),
  
  lty = 1,
  lwd = 2,
  
  bty = "n",
  
  title = "Tipo de flujo"
)


# =========================================================
# CÓDIGO 3: ANÁLISIS DE MÉTRICAS CON igraph
# =========================================================

# ======================================
# GRADO DE ENTRADA
# ======================================

grado_entrada <- degree(
  grafo,
  mode = "in"
)

# ======================================
# GRADO DE SALIDA
# ======================================

grado_salida <- degree(
  grafo,
  mode = "out"
)

# ======================================
# GRADO TOTAL
# ======================================

grado_total <- degree(
  grafo,
  mode = "all"
)

# ======================================
# CENTRALIDAD DE INTERMEDIACIÓN
# ======================================

centralidad <- betweenness(
  grafo,
  directed = TRUE
)

# ======================================
# DENSIDAD DEL GRAFO
# ======================================

densidad <- edge_density(
  grafo,
  loops = FALSE
)

# ======================================
# CREAR TABLA DE RESULTADOS
# ======================================

resultado <- data.frame(
  
  Nodo = V(grafo)$nombre,
  
  Grado_Entrada = grado_entrada,
  
  Grado_Salida = grado_salida,
  
  Grado_Total = grado_total,
  
  Centralidad = centralidad
)

# ======================================
# MOSTRAR RESULTADOS
# ======================================

resultado

cat(
  "\nDensidad del grafo:",
  round(densidad, 4),
  "\n"
)

# ======================================
# IDENTIFICAR NODO CON MAYOR GRADO
# ======================================

cat(
  "\nNodo con mayor grado total:\n"
)

print(
  resultado[
    which.max(resultado$Grado_Total),
  ]
)

# ======================================
# IDENTIFICAR NODO CON MAYOR CENTRALIDAD
# ======================================

cat(
  "\nNodo con mayor centralidad:\n"
)

print(
  resultado[
    which.max(resultado$Centralidad),
  ]
)


# =========================================================
# CÓDIGO 4: VISUALIZACIÓN INTERACTIVA CON visNetwork
# =========================================================

# Instalar solo si no los tienes
# install.packages("visNetwork")
# install.packages("htmlwidgets")

library(visNetwork)
library(htmlwidgets)

# ======================================
# CREAR NODOS PARA visNetwork
# ======================================

nodos_vis <- data.frame(
  
  id = nodos$id,
  
  label = nodos$nombre,
  
  group = nodos$tipo,
  
  title = paste0(
    "<b>Nodo:</b> ",
    nodos$nombre,
    
    "<br><b>Tipo:</b> ",
    nodos$tipo
  )
)

# ======================================
# CREAR ARISTAS PARA visNetwork
# ======================================

aristas_vis <- data.frame(
  
  from = relaciones$from,
  
  to = relaciones$to,
  
  arrows = "to",
  
  label = relaciones$tipo,
  
  title = paste0(
    "<b>Tipo de flujo:</b> ",
    relaciones$tipo,
    
    "<br><b>Descripción:</b> ",
    relaciones$descripcion
  ),
  
  color = ifelse(
    relaciones$tipo == "Información",
    "#1565C0",
    
    ifelse(
      relaciones$tipo == "Recurso",
      "#2E7D32",
      "#C62828"
    )
  )
)

# ======================================
# CREAR RED INTERACTIVA
# ======================================

red_interactiva <- visNetwork(
  
  nodos_vis,
  
  aristas_vis,
  
  main = "Sistema de Control Académico",
  
  width = "100%",
  
  height = "700px"
  
) %>%
  
  # ====================================
# GRUPO ESTRATÉGICO
# ====================================

visGroups(
  groupname = "Estratégico",
  color = "#90CAF9"
) %>%
  
  # ====================================
# GRUPO CLAVE
# ====================================

visGroups(
  groupname = "Clave",
  color = "#A5D6A7"
) %>%
  
  # ====================================
# GRUPO SOPORTE
# ====================================

visGroups(
  groupname = "Soporte",
  color = "#FFCC80"
) %>%
  
  # ====================================
# CONFIGURACIÓN DE NODOS
# ====================================

visNodes(
  shape = "dot",
  size = 30
) %>%
  
  # ====================================
# CONFIGURACIÓN DE ARISTAS
# ====================================

visEdges(
  smooth = TRUE
) %>%
  
  # ====================================
# OPCIONES INTERACTIVAS
# ====================================

visOptions(
  
  highlightNearest = TRUE,
  
  nodesIdSelection = TRUE
) %>%
  
  # ====================================
# INTERACCIÓN
# ====================================

visInteraction(
  
  hover = TRUE,
  
  navigationButtons = TRUE,
  
  keyboard = TRUE
) %>%
  
  # ====================================
# LEYENDA
# ====================================

visLegend(
  position = "right"
)

# ======================================
# MOSTRAR RED INTERACTIVA
# ======================================

red_interactiva

# ======================================
# GUARDAR COMO HTML
# ======================================

saveWidget(
  
  red_interactiva,
  
  "grafo_interactivo_control_academico.html",
  
  selfcontained = TRUE
)

# ======================================
# MOSTRAR CARPETA DONDE SE GUARDÓ
# ======================================

getwd()