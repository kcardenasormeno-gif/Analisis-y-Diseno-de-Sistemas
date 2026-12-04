# Actividad 4 · Muestreo y análisis estadístico en R

¿Cómo comparar la evolución de tres secciones de quinto de secundaria? La práctica parte de una población simulada de 105 estudiantes, con 35 por sección. La primera fase selecciona al azar una muestra estratificada de 91 estudiantes: 31 de A, 30 de B y 30 de C. Tanto las evaluaciones como las respuestas al cuestionario son ficticias.

## Archivos de la actividad

| Orden | Script | Qué hace |
| --- | --- | --- |
| 1 | [Muestreo y encuestas](01_Muestreo_Encuestas_Plots.R) | Genera la población, selecciona la muestra y guarda los CSV. Para cada estudiante de la población simula cinco competencias con tres mediciones por competencia. |
| 2 | [Variabilidad y fiabilidad](02_Variabilidad_Fiabilidad_Plots.R) | Compara la dispersión de los indicadores por sección y calcula el alfa de Cronbach de los cinco ítems del cuestionario estudiantil simulado. |
| 3 | [Pruebas estadísticas y ANOVA](03_Pruebas_ANOVA_Plots.R) | Compara la primera y la tercera evaluación con una prueba t pareada, calcula la correlación de Pearson y usa ANOVA para comparar el cambio medio entre secciones. |
| 4 | [Estructuras de datos](04_Estructuras_Datos_Plots.R) | Representa una ficha con una lista, un historial con una pila, revisiones pendientes con una cola, las secciones con un árbol y el flujo propuesto con un grafo. |
| 5 | [Evidencia de la muestra](Evidencia_91_Estudiantes_Simulados.R) | Une por ID las evaluaciones y respuestas previamente generadas. Exporta una tabla de 91 filas, una por estudiante de la muestra. |

## Cómo ejecutar los scripts

1. Descomprime el repositorio. En RStudio, establece esta carpeta de la actividad como directorio de trabajo. Comprueba la ruta con `getwd()`.
2. Ejecuta primero **01_Muestreo_Encuestas_Plots.R**. Usa la semilla `2026` y genera los CSV que leen los otros cuatro scripts.
3. Ejecuta los scripts 02, 03 y 04 desde el mismo directorio para revisar sus tablas y gráficos. El script de evidencia se puede ejecutar en cualquier momento después del 01.
4. Para mostrar el resultado consolidado, abre `salidas_clase6/EVIDENCIA_91_ESTUDIANTES_SIMULADOS.csv`. El nombre de la carpeta de salida, `salidas_clase6`, aparece así en los cinco scripts originales y todos comparten esa ruta.

## Para la exposición

**¿Por qué hay 525 registros y solo 91 filas de evidencia?** Los 525 registros corresponden a las combinaciones de 105 estudiantes por cinco competencias. Cada registro contiene tres momentos de evaluación. En el CSV final, cada fila reúne los promedios y las respuestas de uno de los 91 estudiantes seleccionados.

Las alertas ilustran una regla de revisión: se marca una competencia cuando el indicador cae al menos tres puntos entre la primera y la tercera evaluación y la tercera también es inferior a la segunda. La regla pertenece a esta simulación en R. La integración de alertas en la web sigue pendiente.
