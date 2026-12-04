# Actividad 2 · Modelado de procesos e interrelaciones

La actividad representa el diseño de un sistema de control académico. El modelo conecta a Dirección, docentes, estudiantes y administración con la base de datos, los reportes y los recursos tecnológicos. Las flechas muestran los flujos previstos en el diseño.

[Ver el script de la actividad](sistema_control_academico.R)

| Bloque del script | Qué permite explicar |
| --- | --- |
| 1. Mapa de procesos con DiagrammeR | Distingue procesos estratégicos, clave y de soporte. El recorrido central va del registro y la validación de datos a la generación de reportes. |
| 2. Grafo dirigido con igraph | Modela ocho nodos y nueve relaciones. El sentido de cada flecha indica de dónde parte el flujo de información, control o recursos y adónde llega. |
| 3. Métricas del grafo | Calcula los grados de entrada y salida, el grado total, la intermediación y la densidad. Permite identificar el componente con más conexiones. |
| 4. Red interactiva con visNetwork | Permite seleccionar un nodo y resaltar sus vecinos. El script incluye una exportación a HTML mediante htmlwidgets. |

## Cómo reproducir la actividad

1. Abre el script en RStudio. Si hace falta, instala los paquetes con `install.packages(c("DiagrammeR", "igraph", "visNetwork", "htmlwidgets"))`.
2. Ejecuta los bloques en orden. El bloque 2 crea el objeto `grafo` que usa el bloque 3. En la consola, escribe `resultado` para ver las métricas.
3. Ejecuta el bloque 4 y abre `grafo_interactivo_control_academico.html` en un navegador. La instrucción `getwd()` indica dónde se guardó.

## Ejemplo para la exposición

Sigue el recorrido **Docentes → Sistema de Control Académico → Reportes Académicos → Dirección Académica**. La primera flecha representa el registro de evaluaciones, la segunda representa la generación prevista de resultados y la tercera muestra cómo los reportes apoyarían las decisiones de Dirección.
