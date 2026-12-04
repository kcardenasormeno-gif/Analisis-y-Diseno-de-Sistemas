# ============================================
# SIMULACIÓN DEL SISTEMA DE CONTROL ACADÉMICO
# ============================================

library(ggplot2)

# Función para realizar la simulación
simular_escenario <- function(nombre, demanda_prevista, capacidad) {
  
  n <- length(demanda_prevista)
  
  registros_nuevos <- numeric(n)
  disponibles <- numeric(n)
  procesados <- numeric(n)
  pendientes <- numeric(n)
  
  for (i in 1:n) {
    
    # Regla de retroalimentación
    if (i == 1) {
      registros_nuevos[i] <- demanda_prevista[i]
      pendiente_anterior <- 0
    } else {
      
      pendiente_anterior <- pendientes[i - 1]
      
      if (pendiente_anterior > 10) {
        registros_nuevos[i] <- demanda_prevista[i] - 6
      } else {
        registros_nuevos[i] <- demanda_prevista[i]
      }
    }
    
    # Registros disponibles
    disponibles[i] <- pendiente_anterior + registros_nuevos[i]
    
    # Registros procesados
    procesados[i] <- min(disponibles[i], capacidad[i])
    
    # Registros pendientes
    pendientes[i] <- disponibles[i] - procesados[i]
  }
  
  data.frame(
    Escenario = nombre,
    Intervalo = 1:n,
    Registros_Nuevos = registros_nuevos,
    Registros_Disponibles = disponibles,
    Capacidad = capacidad,
    Registros_Procesados = procesados,
    Registros_Pendientes = pendientes
  )
}

escenario_A <- simular_escenario(
  "A - Situación inicial",
  demanda_prevista = c(20, 20, 20, 20, 20, 20),
  capacidad = c(16, 16, 16, 16, 16, 16)
)

print(escenario_A)

escenario_B <- simular_escenario(
  "B - Mayor capacidad",
  demanda_prevista = c(20, 20, 20, 20, 20, 20),
  capacidad = c(16, 16, 22, 22, 22, 22)
)

print(escenario_B)

escenario_C <- simular_escenario(
  "C - Mayor carga académica",
  demanda_prevista = c(20, 20, 26, 26, 26, 26),
  capacidad = c(16, 16, 16, 16, 16, 16)
)

print(escenario_C)

resultados <- rbind(
  escenario_A,
  escenario_B,
  escenario_C
)

print(resultados)

ggplot(
  resultados,
  aes(
    x = Intervalo,
    y = Registros_Pendientes,
    color = Escenario,
    group = Escenario
  )
) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  scale_x_continuous(breaks = 1:6) +
  labs(
    title = "Evolución de registros pendientes por escenario",
    subtitle = "Sistema de Control Académico",
    x = "Intervalo",
    y = "Registros pendientes",
    color = "Escenario"
  ) +
  theme_minimal()

# ============================================
# CUADRO COMPARATIVO DE REGISTROS PENDIENTES
# ============================================

cuadro_comparativo <- data.frame(
  Intervalo = 1:6,
  Escenario_A = escenario_A$Registros_Pendientes,
  Escenario_B = escenario_B$Registros_Pendientes,
  Escenario_C = escenario_C$Registros_Pendientes
)

print(cuadro_comparativo)
View(cuadro_comparativo)
