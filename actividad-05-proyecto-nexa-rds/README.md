# Actividad 5 · NEXA · Prototipo web con datos locales en RDS

El proyecto de RStudio conserva el nombre original `NEXA_3_1.Rproj`. La cabecera de `app.R` identifica la aplicación como **NEXA 3.5** y declara compatibilidad con el esquema de datos de **NEXA 3.1**. Esta entrega documenta el diseño previo a la migración a SQL Server.

| Archivo | Uso |
| --- | --- |
| [Proyecto de RStudio](NEXA_3_1.Rproj) | Abre la carpeta del proyecto como directorio de trabajo. |
| [Aplicación Shiny](app.R) | Contiene la interfaz, la lógica por perfiles y el acceso a archivos RDS locales. |
| [Preparación de la demostración](preparar_demo.R) | Script añadido para generar cuentas ficticias y claves aleatorias en el equipo de quien ensaya. |
| [Recursos visuales](www/) | Escudo y fotografía utilizados en las pantallas del proyecto. |

## Cómo preparar una demostración local

1. Descomprime el repositorio y abre `NEXA_3_1.Rproj` en RStudio. Si hace falta, instala los paquetes con `install.packages(c("shiny", "bslib", "sodium", "png"))`.
2. Ejecuta `source("preparar_demo.R", encoding = "UTF-8")` desde el proyecto. La primera vez se crea `usuarios_iniciales.csv` con una cuenta de Dirección, diez de docentes y tres de estudiantes. Una segunda ejecución conserva las cuentas existentes.
3. Abre el CSV local para consultar el usuario y la clave del perfil que quieras ensayar. Ejecuta `shiny::runApp(".")` desde la consola. El código contempla la inicialización de los datos en `datos/nexa31_datos.rds`.

La copia para el repositorio incluye los archivos fuente y los recursos visuales. La demostración parte de registros nuevos. El CSV original de cuentas, las evaluaciones guardadas y las copias de respaldo se conservaron fuera del material de publicación.

## Para la exposición

Abre `app.R` y ubica `crear_estado_inicial()`. Allí se puede explicar cómo se relacionan los perfiles con las diez áreas y cómo se preparan las ocho unidades. La organización de perfiles y tablas en el código ilustra el diseño del prototipo. La demostración de esta versión corresponde a RDS local; las consultas de SQL Server pertenecen a una etapa posterior.
