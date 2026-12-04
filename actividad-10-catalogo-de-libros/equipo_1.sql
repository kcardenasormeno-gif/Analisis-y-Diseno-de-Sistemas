
-- =====================================================
-- PRACTICA: LENGUAJES DE CONSULTA SQL
-- GRUPO 1: CATALOGO DE LIBROS
-- BASE DE DATOS: BIBLIOTECA
-- =====================================================


-- =====================================================
-- PARTE 1: CREACION DE LA BASE DE DATOS
-- =====================================================

USE master;
GO

IF DB_ID(N'BIBLIOTECA') IS NULL
BEGIN
    CREATE DATABASE BIBLIOTECA;
END
GO

USE BIBLIOTECA;
GO


-- =====================================================
-- PARTE 2: CREACION DE LAS TABLAS
-- =====================================================

-- TABLA ESTUDIANTES

IF OBJECT_ID(N'dbo.estudiantes', N'U') IS NULL
BEGIN
    CREATE TABLE estudiantes (
        id_estudiante INT PRIMARY KEY,
        nombre NVARCHAR(100) NOT NULL,
        carrera NVARCHAR(50) NOT NULL
    );
END
GO


-- TABLA LIBROS

IF OBJECT_ID(N'dbo.libros', N'U') IS NULL
BEGIN
    CREATE TABLE libros (
        id_libro INT PRIMARY KEY,
        titulo NVARCHAR(150) NOT NULL,
        categoria NVARCHAR(100) NOT NULL,
        disponibles INT NOT NULL CHECK (disponibles >= 0)
    );
END
GO


-- TABLA PRESTAMOS

IF OBJECT_ID(N'dbo.prestamos', N'U') IS NULL
BEGIN
    CREATE TABLE prestamos (
        id_prestamo INT PRIMARY KEY,
        id_estudiante INT NOT NULL,
        id_libro INT NOT NULL,
        fecha_prestamo DATE NOT NULL,
        fecha_vencimiento DATE NOT NULL,
        fecha_devolucion DATE NULL,

        FOREIGN KEY (id_estudiante)
        REFERENCES estudiantes(id_estudiante),

        FOREIGN KEY (id_libro)
        REFERENCES libros(id_libro)
    );
END
GO


-- =====================================================
-- PARTE 3: INSERCION DE DATOS
-- =====================================================

-- INSERTAR ESTUDIANTES

IF NOT EXISTS (SELECT 1 FROM estudiantes WHERE id_estudiante = 1)
    INSERT INTO estudiantes VALUES (1, N'Ana Torres', N'Sistemas');

IF NOT EXISTS (SELECT 1 FROM estudiantes WHERE id_estudiante = 2)
    INSERT INTO estudiantes VALUES (2, N'Luis Rojas', N'Redes');

IF NOT EXISTS (SELECT 1 FROM estudiantes WHERE id_estudiante = 3)
    INSERT INTO estudiantes VALUES (3, N'Mía León', N'Sistemas');

IF NOT EXISTS (SELECT 1 FROM estudiantes WHERE id_estudiante = 4)
    INSERT INTO estudiantes VALUES (4, N'Joel Ruiz', N'Redes');

IF NOT EXISTS (SELECT 1 FROM estudiantes WHERE id_estudiante = 5)
    INSERT INTO estudiantes VALUES (5, N'Eva Soto', N'Sistemas');
GO


-- INSERTAR LIBROS

IF NOT EXISTS (SELECT 1 FROM libros WHERE id_libro = 101)
    INSERT INTO libros VALUES (101, N'Introducción a SQL', N'Tecnología', 2);

IF NOT EXISTS (SELECT 1 FROM libros WHERE id_libro = 102)
    INSERT INTO libros VALUES (102, N'Diseño de sistemas', N'Tecnología', 0);

IF NOT EXISTS (SELECT 1 FROM libros WHERE id_libro = 103)
    INSERT INTO libros VALUES (103, N'Redes básicas', N'Tecnología', 3);

IF NOT EXISTS (SELECT 1 FROM libros WHERE id_libro = 104)
    INSERT INTO libros VALUES (104, N'Gestión de proyectos', N'Gestión', 1);

IF NOT EXISTS (SELECT 1 FROM libros WHERE id_libro = 105)
    INSERT INTO libros VALUES (105, N'Comunicación efectiva', N'Comunicación', 2);
GO


-- INSERTAR PRESTAMOS

IF NOT EXISTS (SELECT 1 FROM prestamos WHERE id_prestamo = 1)
    INSERT INTO prestamos VALUES (1, 1, 101, '2026-11-10', '2026-11-17', NULL);

IF NOT EXISTS (SELECT 1 FROM prestamos WHERE id_prestamo = 2)
    INSERT INTO prestamos VALUES (2, 2, 102, '2026-11-12', '2026-11-19', NULL);

IF NOT EXISTS (SELECT 1 FROM prestamos WHERE id_prestamo = 3)
    INSERT INTO prestamos VALUES (3, 3, 104, '2026-11-12', '2026-11-19', '2026-11-18');

IF NOT EXISTS (SELECT 1 FROM prestamos WHERE id_prestamo = 4)
    INSERT INTO prestamos VALUES (4, 1, 103, '2026-11-15', '2026-11-22', NULL);

IF NOT EXISTS (SELECT 1 FROM prestamos WHERE id_prestamo = 5)
    INSERT INTO prestamos VALUES (5, 4, 102, '2026-11-09', '2026-11-16', '2026-11-18');

IF NOT EXISTS (SELECT 1 FROM prestamos WHERE id_prestamo = 6)
    INSERT INTO prestamos VALUES (6, 2, 105, '2026-11-14', '2026-11-21', NULL);
GO


-- =====================================================
-- PARTE 4: COMPROBACION DE LOS DATOS
-- =====================================================

SELECT COUNT(*) AS total_estudiantes FROM estudiantes;

SELECT COUNT(*) AS total_libros FROM libros;

SELECT COUNT(*) AS total_prestamos FROM prestamos;
GO


-- =====================================================
-- PARTE 5: DESARROLLO DE LOS EJERCICIOS
-- GRUPO 1: CATALOGO DE LIBROS
-- =====================================================


-- EJERCICIO 1:
-- Mostrar titulo, categoria y ejemplares disponibles
-- de los libros con al menos un ejemplar.
-- Ordenar por titulo.

SELECT titulo, categoria, disponibles
FROM dbo.libros
WHERE disponibles >= 1
ORDER BY titulo ASC;
GO


-- EJERCICIO 2:
-- Listar los libros de Tecnologia con dos o mas
-- ejemplares disponibles.
-- Ordenar de mayor a menor disponibilidad
-- y, si hay empate, por titulo.

SELECT titulo, disponibles
FROM dbo.libros
WHERE categoria = N'Tecnología'
AND disponibles >= 2
ORDER BY disponibles DESC, titulo ASC;
GO


-- EJERCICIO 3:
-- Identificar el libro sin ejemplares disponibles.
-- Mostrar su codigo y titulo.

SELECT id_libro, titulo
FROM dbo.libros
WHERE disponibles = 0;
GO


-- =====================================================
-- FIN DE LA PRACTICA - GRUPO 1
-- =====================================================
