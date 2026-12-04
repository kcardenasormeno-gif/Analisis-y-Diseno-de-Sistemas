# Actividad 7 · NEXA 3_6

Esta entrega corresponde a la transición del prototipo de registro académico de archivos RDS a SQL Server. El código de NEXA 3.6 usa R, Shiny, DBI y ODBC para trabajar con la base de pruebas `NEXA_36_PRUEBAS`. La web sigue en desarrollo. El avance documentado para la exposición se concentra en la organización y consulta de los datos.

| Archivo | Para qué revisarlo |
| --- | --- |
| [app.R](app.R) | Configuración de conexión, lectura de catálogos, perfiles y estructura de la aplicación. |
| [Proyecto de RStudio](NEXA_3_1.Rproj) | Abre la carpeta de trabajo. Conserva el nombre de proyecto heredado de la versión 3.1. |
| [Recursos de la interfaz](www/) | Escudo y fotografía usados por las pantallas. |
| [Preparación de cuentas ficticias](preparar_demo.R) | Utilidad para generar, cuando se requiera, un CSV local compatible con la rutina de cuentas iniciales. |

## Condiciones de la prueba

Para revisar el código basta con abrir `app.R`. Para ensayar la conexión se requiere la instancia de SQL Server de pruebas, el controlador ODBC Driver 18 y acceso mediante autenticación de Windows. La base y sus tablas deben estar preparadas antes de abrir la aplicación. El script consulta, entre otras, las tablas de unidades y competencias durante el arranque.

El generador de cuentas escribe un CSV local. La preparación del esquema y de los registros de SQL Server es un paso independiente. Las cuentas originales y los respaldos locales quedan fuera de la copia para GitHub.

La [Actividad 11](../actividad-11-proyecto-final-nexa-3-6/README.md) reúne el informe, las diapositivas y la consulta concreta utilizada para explicar esta etapa.
