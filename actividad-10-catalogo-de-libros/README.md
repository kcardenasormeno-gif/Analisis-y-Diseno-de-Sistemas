# Actividad 10 · Catálogo de libros del Equipo 1

Práctica de lenguajes de consulta en SQL Server. El script crea la base de datos `BIBLIOTECA` y relaciona cada préstamo con un estudiante y un libro. La última sección reúne tres consultas para revisar la disponibilidad de los títulos.

[Abrir el script del Equipo 1](equipo_1.sql)

## Ejercicios del catálogo

| Ejercicio | Consulta | Resultado esperado con los datos del script |
| --- | --- | --- |
| 1 | Mostrar los libros con al menos un ejemplar, ordenados por título. | Cuatro títulos disponibles. |
| 2 | Filtrar los libros de Tecnología con dos o más ejemplares, ordenados por disponibilidad. | Redes básicas (3) e Introducción a SQL (2). |
| 3 | Identificar el libro sin ejemplares disponibles. | Código 102, Diseño de sistemas. |

## Cómo revisar la práctica

Abre el archivo en SQL Server Management Studio. Para reproducir el ejercicio en una instancia de práctica, ejecuta las partes 1 a 4 en orden para preparar las tablas y los datos. Después ejecuta por separado los tres bloques `SELECT` de la parte 5 y compara sus resultados con la tabla anterior.
