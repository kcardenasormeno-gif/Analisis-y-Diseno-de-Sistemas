# Actividad 3 · Simulación de registros pendientes

El ejercicio compara la cantidad de registros académicos en espera durante seis intervalos. En cada intervalo, el modelo suma los nuevos registros a los pendientes del intervalo anterior y procesa hasta el límite de su capacidad. Si quedan más de diez pendientes al cierre de un intervalo, reduce en seis las entradas previstas para el siguiente.

[Ver el script de simulación](simulacion_control_academico.R)

## Registros pendientes al cierre de cada intervalo

| Escenario | 1 | 2 | 3 | 4 | 5 | 6 |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| A · Demanda prevista de 20 y capacidad de 16 | 4 | 8 | 12 | 10 | 14 | 12 |
| B · La capacidad sube de 16 a 22 desde el intervalo 3 | 4 | 8 | 6 | 4 | 2 | 0 |
| C · La demanda prevista sube de 20 a 26 desde el intervalo 3; capacidad de 16 | 4 | 8 | 18 | 22 | 26 | 30 |

## Cómo reproducir la actividad

Abre el script en RStudio. Si hace falta, instala `ggplot2` con `install.packages("ggplot2")`. Ejecuta los bloques en orden. En la consola, `cuadro_comparativo` reúne los pendientes de los tres escenarios. El gráfico de líneas muestra cómo cambian con el tiempo.

## Ejemplo para la exposición

En el escenario B hay ocho registros pendientes al terminar el segundo intervalo. A partir del tercero, entran veinte y se pueden atender veintidós. Esto permite recuperar dos pendientes por intervalo hasta llegar a cero. Estas cifras describen un modelo con capacidad fijada de antemano. El rendimiento de la aplicación web requeriría una medición propia.
