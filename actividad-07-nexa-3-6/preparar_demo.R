# Preparación local para compartir el prototipo con una nómina ficticia.
preparar_demo <- function(archivo = "usuarios_iniciales.csv") {
  if (file.exists(archivo)) {
    message("Se conserva el archivo de cuentas existente: ", archivo)
    return(invisible(NULL))
  }
  if (!requireNamespace("sodium", quietly = TRUE)) {
    stop("Para crear las claves de demostración, instala el paquete sodium.")
  }

  areas <- c(
    "Matemática", "Comunicación", "Inglés como lengua extranjera",
    "Ciencia y Tecnología", "Ciencias Sociales",
    "Desarrollo Personal, Ciudadanía y Cívica", "Educación para el Trabajo (EPT)",
    "Arte y Cultura", "Educación Física", "Educación Religiosa"
  )
  usuarios <- c("demo_dir", sprintf("demo_doc_%02d", seq_along(areas)),
                sprintf("demo_est_%02d", 1:3))
  claves <- vapply(usuarios, function(usuario) {
    paste(format(sodium::random(16)), collapse = "")
  }, character(1), USE.NAMES = FALSE)
  cuentas <- data.frame(
    usuario = usuarios,
    clave = claves,
    rol = c("DIRECTOR", rep("DOCENTE", length(areas)), rep("ESTUDIANTE", 3)),
    nombre = c("Dirección de prueba", sprintf("Docente de prueba %02d", seq_along(areas)),
               sprintf("Estudiante de prueba %02d", 1:3)),
    area = c("", areas, rep("", 3)),
    stringsAsFactors = FALSE
  )
  utils::write.csv(cuentas, archivo, row.names = FALSE, fileEncoding = "UTF-8")
  message("Cuentas ficticias creadas. Consulta el archivo local ", archivo, ".")
}

preparar_demo()
