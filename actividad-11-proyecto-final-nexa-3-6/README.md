# Actividad 11 · Proyecto final NEXA 3_6

Entrega final del prototipo web de registro académico. Para la exposición, el resultado verificable descrito en el informe es una prueba de Matemática en SQL Server. La integración completa entre las pantallas de Shiny y la base de datos continúa pendiente.

| Material | Uso en la exposición |
| --- | --- |
| [Presentación final](presentacion_final.pdf) | Nueve diapositivas para presentar el problema, el diseño, la evolución del prototipo y sus resultados. |
| [Informe final](informe_final.pdf) | Las páginas 21 a 23 documentan las consultas y una prueba con tres estudiantes de demostración y cuatro competencias. |
| [Base de datos NEXA_36_PRUEBAS](NEXA_36_PRUEBAS.sql) | Script de SQL Server para crear la base de datos y sus tablas, sin carga de registros. |
| [Consulta de Matemática de la Unidad 1](consulta_matematica_unidad_1.sql) | Devuelve el estudiante, el área, la competencia, la unidad, el bimestre y el nivel de logro. Es la consulta entregada en TXT, guardada con extensión SQL para abrirla en el editor. |
| [Código de la entrega final](app.R) | Es la misma versión de `app.R` que se recibió en la [Actividad 7](../actividad-07-nexa-3-6/README.md). Allí se encuentran el proyecto de RStudio, los recursos visuales y los requisitos de conexión. |

## Qué demuestra la consulta

La consulta lee `NEXA_36_PRUEBAS`, relaciona cuatro tablas y filtra Matemática y la Unidad 1. En la prueba documentada, las doce calificaciones corresponden a tres estudiantes por cuatro competencias. Si se ejecuta en otra copia de la base, las filas reflejarán los registros que contenga esa copia.

## Base de datos

El archivo `NEXA_36_PRUEBAS.sql` contiene el esquema exportado desde SQL Server. Antes de ejecutarlo en otro equipo, revisar las rutas de archivos de datos y de registro definidas en `CREATE DATABASE` y adaptarlas si es necesario. No contiene registros de demostración cargados mediante INSERT.
