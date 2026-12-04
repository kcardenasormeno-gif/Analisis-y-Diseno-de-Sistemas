# Actividad 6 · Práctica de la semana 9 · Campus Atención

Campus Atención es un prototipo de atención de consultas universitarias elaborado con R y Shiny. En una sesión de demostración se puede seguir el recorrido de una solicitud desde el registro por el estudiante hasta la respuesta del administrador. Los dos perfiles se seleccionan desde la pantalla de inicio. Las solicitudes y los avisos se guardan en la memoria de esa sesión.

[Ver el script original APK_CALIFICADA.R](APK_CALIFICADA.R)

## Cómo abrir la práctica en RStudio

1. Abre la carpeta de esta actividad como directorio de trabajo en RStudio.
2. Si es la primera vez que usas Shiny, instala el paquete con `install.packages("shiny")`.
3. En la consola, ejecuta `shiny::runApp("APK_CALIFICADA.R")`.

## Ejemplo para la exposición

1. Elige el perfil de estudiante e ingresa un nombre ficticio. Registra una consulta con el asunto «Horario de matrícula» y anota el código asignado.
2. Usa la opción de salir del perfil para volver al inicio dentro de la misma sesión. Entra como administrador, localiza ese código, actualiza el estado y registra una respuesta.
3. Vuelve al perfil de estudiante con el mismo nombre. Muestra la solicitud, la respuesta y el aviso asociado. Al cerrar la sesión de Shiny se pierden los registros de esa demostración.
