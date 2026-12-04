# Actividad 1 · Registro de niveles de logro y análisis en R

La práctica aborda la evaluación de cinco competencias en Ciencias Sociales de quinto de secundaria: tres del área y dos transversales. El programa de consola en C++ recibe una nómina, solicita los niveles AD, A, B o C y calcula el resultado individual. El script de R analiza la exportación para comparar los resultados del aula por competencia.

| Archivo | Uso |
| --- | --- |
| [SISTEMA_FINAL.cpp](cpp/SISTEMA_FINAL.cpp) | Código de consola para Windows. Contiene la carga de estudiantes, el registro de evaluaciones y la exportación de reportes. |
| [estudiantes_cpp.csv](datos/estudiantes_cpp.csv) | Entrada para C++. Contiene 28 filas ficticias con los campos ID, Codigo y Nombre. |
| [analisis_competencias.R](r/analisis_competencias.R) | Script de RStudio que lee los resultados exportados por C++. |

## Cómo reproducir la actividad

1. En Windows, compila el código desde la carpeta de la actividad. Con MinGW puedes usar `g++ cpp/SISTEMA_FINAL.cpp -o sistema_academico.exe -lcomdlg32`. Ejecuta el programa desde una carpeta de trabajo dedicada a los reportes.
2. Cuando se abra el selector, elige el CSV de la carpeta `datos`. Ingresa los cinco niveles para cada estudiante y confirma o corrige la evaluación. Para una exposición breve, usa una copia del CSV con la cabecera y una sola fila.
3. Al completar el grupo, busca `Reporte_Final_Aula.txt` y `resultados_para_R.csv` en la carpeta de trabajo. El programa también escribe un reporte individual por estudiante y reinicia `respaldo_evaluaciones.csv` en cada ejecución.
4. Abre el script en RStudio. Si hace falta, instala sus paquetes con `install.packages(c("readr", "ggplot2", "dplyr", "tidyr"))`. Ejecuta los bloques en orden. En el selector de R, elige **resultados_para_R.csv**: contiene las competencias, el nivel final y el estado necesarios para el análisis.

## Ejemplo para la exposición

Para un estudiante de prueba, ingresa **AD, A, A, B y A**. La regla del programa asigna los valores 4, 3, 3, 2 y 3. El promedio es 3 y corresponde al nivel final **A** y al estado **APROBADO**. En RStudio puedes mostrar cómo ese registro contribuye al conteo de cada competencia.
