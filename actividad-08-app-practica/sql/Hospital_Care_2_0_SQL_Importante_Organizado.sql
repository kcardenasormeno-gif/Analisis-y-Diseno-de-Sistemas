/*
===============================================================================
HOSPITAL CARE 2.0 - CODIGO SQL IMPORTANTE Y ORGANIZADO
Base de datos: BD_Hospitalaria_Bloque3_2026
Motor: Microsoft SQL Server / T-SQL

CONTENIDO
1. Crear y seleccionar la base de datos.
2. Crear tablas principales: Paciente, Medico, Especialidad, Cita y Diagnostico.
3. Crear indices y procedimientos de citas.
4. Crear usuarios, roles y permisos.
5. Crear historial y auditoria.
6. Crear registro de copias de seguridad.
7. Crear el procedimiento de respaldo utilizado por Shiny.
8. Consultas de verificacion de solo lectura.
9. Consulta adicional para revisar cuentas de usuario sin exponer hashes.

IMPORTANTE
- Este archivo recopila el SQL que se utilizo en Hospital Care 2.0.
- La base de datos del proyecto ya fue implementada. NO ejecutes todo este
  archivo nuevamente sobre la base operativa solo para guardarlo o entregarlo.
- Para una instalacion nueva, respeta el orden de los bloques.
- El bloque de datos maestros puede insertar los medicos M001/M002 y las
  especialidades E001/E002 si no existen.
- No se incluyen instrucciones para borrar tablas ni limpiar registros.
- La cuenta de administrador inicial se creo desde un script R separado;
  no se almacena una contrasena en texto plano en este archivo.
- El procedimiento de respaldo requiere que exista C:\SQLBackups en el
  servidor SQL y que la cuenta del servicio SQL Server tenga permisos.
- La seccion final de verificacion es de solo lectura.

USO
- Guardar este archivo como .sql y abrirlo en SQL Server Management Studio.
- Para consulta o entrega academica, abrirlo sin ejecutar.
===============================================================================
*/

USE [master];
GO

-- ########################################################################################

/* =====================================================================
   HOSPITAL CARE 2.0 - PAQUETE SQL COMPLETO PARA ENTREGA
   Base de datos: BD_Hospitalaria_Bloque3_2026

   CONTENIDO:
   1) Base de datos, tablas, indices y procedimientos del Bloque 3.
   2) Usuarios, roles e indices (Fase 2).
   3) Auditoria e indices (Fase 3).
   4) Registro de respaldos e indices (Fase 4).
   5) Procedimiento de respaldo utilizado por Shiny (Fase 5).
   6) Consultas de verificacion de solo lectura.

   IMPORTANTE:
   - El script esta preparado para no insertar pacientes, citas ni
     diagnosticos simulados.
   - Solo conserva/crea medicos y especialidades de referencia si faltan.
   - No contiene DROP TABLE ni instrucciones para borrar registros.
   - Ejecutar en SSMS en el orden presentado, preferiblemente en una
     base nueva. En la base ya implementada no es necesario volver a
     ejecutar todo el paquete.
   - El procedimiento de respaldo requiere que exista C:\SQLBackups y
     que la cuenta del servicio SQL Server tenga permisos de escritura.
   ===================================================================== */



-- ========================================================================================
-- SQL - BLOQUE 3: BASE DE DATOS, TABLAS, INDICES Y PROCEDIMIENTOS
-- ========================================================================================

/* ============================================================
   ACTIVIDAD SEMANA 11 - ANALISIS Y DISENO DE SISTEMAS
   BLOQUE 3: IMPLEMENTACION EN SQL SERVER
   Base de datos: BD_Hospitalaria_Bloque3_2026

   ARCHIVO ORGANIZADO POR CONSULTAS INDEPENDIENTES.
   Puede ejecutar cada consulta por separado, respetando el orden.
   No elimina tablas ni datos existentes.
   Evita duplicar indices y registros de prueba.
   ============================================================ */

/* ============================================================
   CONSULTA 0 - CREAR Y SELECCIONAR LA BASE DE DATOS
   Ejecutar primero.
   ============================================================ */
IF DB_ID(N'BD_Hospitalaria_Bloque3_2026') IS NULL
BEGIN
    CREATE DATABASE BD_Hospitalaria_Bloque3_2026;
END;
GO

USE BD_Hospitalaria_Bloque3_2026;
GO

/* ============================================================
   CONSULTA 3.1 - CREAR LAS CINCO TABLAS
   Ejecutar despues de la Consulta 0.
   ============================================================ */
USE BD_Hospitalaria_Bloque3_2026;
GO

-- TABLA 1: PACIENTE
IF OBJECT_ID(N'dbo.Paciente', N'U') IS NULL
BEGIN
    CREATE TABLE dbo.Paciente
    (
        ID_Paciente VARCHAR(10) NOT NULL,
        Nombres VARCHAR(60) NOT NULL,
        Apellidos VARCHAR(60) NOT NULL,
        Documento CHAR(8) NOT NULL,
        Telefono VARCHAR(15) NULL,
        CONSTRAINT PK_Paciente PRIMARY KEY (ID_Paciente),
        CONSTRAINT UQ_Paciente_Documento UNIQUE (Documento)
    );
END;
GO

-- TABLA 2: MEDICO
IF OBJECT_ID(N'dbo.Medico', N'U') IS NULL
BEGIN
    CREATE TABLE dbo.Medico
    (
        ID_Medico VARCHAR(10) NOT NULL,
        Nombres VARCHAR(60) NOT NULL,
        Apellidos VARCHAR(60) NOT NULL,
        Telefono VARCHAR(15) NULL,
        CONSTRAINT PK_Medico PRIMARY KEY (ID_Medico)
    );
END;
GO

-- TABLA 3: ESPECIALIDAD
IF OBJECT_ID(N'dbo.Especialidad', N'U') IS NULL
BEGIN
    CREATE TABLE dbo.Especialidad
    (
        ID_Especialidad VARCHAR(10) NOT NULL,
        Nombre VARCHAR(80) NOT NULL,
        Descripcion VARCHAR(200) NULL,
        CONSTRAINT PK_Especialidad PRIMARY KEY (ID_Especialidad)
    );
END;
GO

-- TABLA 4: CITA
IF OBJECT_ID(N'dbo.Cita', N'U') IS NULL
BEGIN
    CREATE TABLE dbo.Cita
    (
        ID_Cita VARCHAR(10) NOT NULL,
        Fecha DATE NOT NULL,
        Hora TIME NOT NULL,
        Estado VARCHAR(20) NOT NULL
            CONSTRAINT DF_Cita_Estado DEFAULT ('Programada'),
        ID_Paciente VARCHAR(10) NOT NULL,
        ID_Medico VARCHAR(10) NOT NULL,
        ID_Especialidad VARCHAR(10) NOT NULL,
        CONSTRAINT PK_Cita PRIMARY KEY (ID_Cita),
        CONSTRAINT FK_Cita_Paciente FOREIGN KEY (ID_Paciente)
            REFERENCES dbo.Paciente(ID_Paciente),
        CONSTRAINT FK_Cita_Medico FOREIGN KEY (ID_Medico)
            REFERENCES dbo.Medico(ID_Medico),
        CONSTRAINT FK_Cita_Especialidad FOREIGN KEY (ID_Especialidad)
            REFERENCES dbo.Especialidad(ID_Especialidad),
        CONSTRAINT CK_Cita_Estado
            CHECK (Estado IN ('Programada', 'Atendida', 'Cancelada'))
    );
END;
GO

-- TABLA 5: DIAGNOSTICO
IF OBJECT_ID(N'dbo.Diagnostico', N'U') IS NULL
BEGIN
    CREATE TABLE dbo.Diagnostico
    (
        ID_Diagnostico VARCHAR(10) NOT NULL,
        ID_Cita VARCHAR(10) NOT NULL,
        Descripcion VARCHAR(250) NOT NULL,
        Fecha_Registro DATE NOT NULL,
        CONSTRAINT PK_Diagnostico PRIMARY KEY (ID_Diagnostico),
        CONSTRAINT FK_Diagnostico_Cita FOREIGN KEY (ID_Cita)
            REFERENCES dbo.Cita(ID_Cita)
    );
END;
GO

/* ============================================================
   CONSULTA 3.2 - CREAR CUATRO INDICES
   Si ya existen, no se vuelven a crear.
   ============================================================ */
USE BD_Hospitalaria_Bloque3_2026;
GO

IF NOT EXISTS
(
    SELECT 1 FROM sys.indexes
    WHERE name = N'IX_Cita_Fecha'
      AND object_id = OBJECT_ID(N'dbo.Cita')
)
BEGIN
    CREATE INDEX IX_Cita_Fecha ON dbo.Cita(Fecha);
END;
GO

IF NOT EXISTS
(
    SELECT 1 FROM sys.indexes
    WHERE name = N'IX_Cita_Paciente'
      AND object_id = OBJECT_ID(N'dbo.Cita')
)
BEGIN
    CREATE INDEX IX_Cita_Paciente ON dbo.Cita(ID_Paciente);
END;
GO

IF NOT EXISTS
(
    SELECT 1 FROM sys.indexes
    WHERE name = N'IX_Cita_Medico'
      AND object_id = OBJECT_ID(N'dbo.Cita')
)
BEGIN
    CREATE INDEX IX_Cita_Medico ON dbo.Cita(ID_Medico);
END;
GO

IF NOT EXISTS
(
    SELECT 1 FROM sys.indexes
    WHERE name = N'IX_Diagnostico_Cita'
      AND object_id = OBJECT_ID(N'dbo.Diagnostico')
)
BEGIN
    CREATE INDEX IX_Diagnostico_Cita ON dbo.Diagnostico(ID_Cita);
END;
GO

PRINT 'Consulta 3.2: indices verificados.';
GO

/* ============================================================
   CONSULTA 3.3 - DATOS MAESTROS NECESARIOS
   Se conservan/crean medicos y especialidades de referencia.
   NO se insertan pacientes, citas ni diagnosticos simulados.
   La aplicacion iniciara el registro de pacientes desde P001
   y de citas desde C001 cuando las tablas esten vacias.
   ============================================================ */
USE BD_Hospitalaria_Bloque3_2026;
GO

-- MEDICOS: solo se insertan si no existen.
IF NOT EXISTS (SELECT 1 FROM dbo.Medico WHERE ID_Medico = 'M001')
BEGIN
    INSERT INTO dbo.Medico (ID_Medico, Nombres, Apellidos, Telefono)
    VALUES ('M001', 'Profesional', 'Demo 1', '000000001');
END;
GO

IF NOT EXISTS (SELECT 1 FROM dbo.Medico WHERE ID_Medico = 'M002')
BEGIN
    INSERT INTO dbo.Medico (ID_Medico, Nombres, Apellidos, Telefono)
    VALUES ('M002', 'Profesional', 'Demo 2', '000000002');
END;
GO

-- ESPECIALIDADES: solo se insertan si no existen.
IF NOT EXISTS (SELECT 1 FROM dbo.Especialidad WHERE ID_Especialidad = 'E001')
BEGIN
    INSERT INTO dbo.Especialidad (ID_Especialidad, Nombre, Descripcion)
    VALUES ('E001', 'Cardiologia', 'Atencion cardiovascular');
END;
GO

IF NOT EXISTS (SELECT 1 FROM dbo.Especialidad WHERE ID_Especialidad = 'E002')
BEGIN
    INSERT INTO dbo.Especialidad (ID_Especialidad, Nombre, Descripcion)
    VALUES ('E002', 'Pediatria', 'Atencion infantil');
END;
GO

PRINT 'Consulta 3.3: medicos y especialidades verificados; no se insertaron pacientes, citas ni diagnosticos de prueba.';
GO

/* ============================================================
   CONSULTA 3.4 - CREAR PROCEDIMIENTOS ALMACENADOS
   Se usa RAISERROR en lugar de THROW.
   ============================================================ */
USE BD_Hospitalaria_Bloque3_2026;
GO

-- PROCEDIMIENTO 1: REGISTRAR UNA CITA
CREATE OR ALTER PROCEDURE dbo.usp_RegistrarCita
    @ID_Cita VARCHAR(10),
    @Fecha DATE,
    @Hora TIME,
    @ID_Paciente VARCHAR(10),
    @ID_Medico VARCHAR(10),
    @ID_Especialidad VARCHAR(10)
AS
BEGIN
    SET NOCOUNT ON;

    IF EXISTS (SELECT 1 FROM dbo.Cita WHERE ID_Cita = @ID_Cita)
    BEGIN
        PRINT 'No se registro: el ID de la cita ya existe.';
        RETURN;
    END;

    INSERT INTO dbo.Cita
        (ID_Cita, Fecha, Hora, Estado, ID_Paciente, ID_Medico, ID_Especialidad)
    VALUES
        (@ID_Cita, @Fecha, @Hora, 'Programada',
         @ID_Paciente, @ID_Medico, @ID_Especialidad);

    PRINT 'Cita registrada correctamente.';
END;
GO

-- PROCEDIMIENTO 2: CONSULTAR LAS CITAS DE UN PACIENTE
CREATE OR ALTER PROCEDURE dbo.usp_ConsultarCitasPaciente
    @ID_Paciente VARCHAR(10)
AS
BEGIN
    SET NOCOUNT ON;

    SELECT
        C.ID_Cita,
        C.Fecha,
        C.Hora,
        C.Estado,
        E.Nombre AS Especialidad,
        M.Nombres + ' ' + M.Apellidos AS Medico
    FROM dbo.Cita AS C
    INNER JOIN dbo.Medico AS M
        ON C.ID_Medico = M.ID_Medico
    INNER JOIN dbo.Especialidad AS E
        ON C.ID_Especialidad = E.ID_Especialidad
    WHERE C.ID_Paciente = @ID_Paciente
    ORDER BY C.Fecha, C.Hora;
END;
GO

/* ============================================================
   CONSULTA 3.5 - VERIFICAR LOS RESULTADOS
   Ejecutar al final.
   ============================================================ */
USE BD_Hospitalaria_Bloque3_2026;
GO

SELECT * FROM dbo.Paciente;
SELECT * FROM dbo.Medico;
SELECT * FROM dbo.Especialidad;
SELECT * FROM dbo.Cita;
SELECT * FROM dbo.Diagnostico;
GO

-- Verificar los indices creados
SELECT
    T.name AS Tabla,
    I.name AS Indice
FROM sys.indexes AS I
INNER JOIN sys.tables AS T
    ON I.object_id = T.object_id
WHERE I.name IN
(
    'IX_Cita_Fecha',
    'IX_Cita_Paciente',
    'IX_Cita_Medico',
    'IX_Diagnostico_Cita'
)
ORDER BY T.name, I.name;
GO

-- Probar el procedimiento de consulta
EXEC dbo.usp_ConsultarCitasPaciente @ID_Paciente = 'P001';
GO

PRINT 'BLOQUE 3 COMPLETADO.';
GO


-- ========================================================================================
-- SQL - FASE 2: USUARIOS, ROLES Y PERMISOS
-- ========================================================================================

/* ================================================================
   HOSPITAL CARE 2.0 - FASE 2
   Tabla de usuarios, roles y permisos
   Ejecutar UNA SOLA VEZ en SSMS sobre BD_Hospitalaria_Bloque3_2026.
   No elimina ni modifica las tablas de pacientes, medicos, citas o diagnosticos.
   ================================================================ */
USE BD_Hospitalaria_Bloque3_2026;
GO

IF OBJECT_ID('dbo.UsuarioSistema', 'U') IS NULL
BEGIN
    CREATE TABLE dbo.UsuarioSistema
    (
        ID_Usuario INT IDENTITY(1,1) NOT NULL
            CONSTRAINT PK_UsuarioSistema PRIMARY KEY,
        Usuario VARCHAR(40) NOT NULL,
        NombreCompleto NVARCHAR(120) NOT NULL,
        PasswordHash NVARCHAR(255) NOT NULL,
        Rol VARCHAR(20) NOT NULL,
        ID_Medico VARCHAR(10) NULL,
        Activo BIT NOT NULL CONSTRAINT DF_UsuarioSistema_Activo DEFAULT (1),
        DebeCambiarClave BIT NOT NULL CONSTRAINT DF_UsuarioSistema_CambiarClave DEFAULT (1),
        FechaCreacion DATETIME2(0) NOT NULL CONSTRAINT DF_UsuarioSistema_Fecha DEFAULT (SYSDATETIME()),
        UltimoAcceso DATETIME2(0) NULL,
        CONSTRAINT UQ_UsuarioSistema_Usuario UNIQUE (Usuario),
        CONSTRAINT CK_UsuarioSistema_Rol CHECK (Rol IN ('ADMINISTRADOR','RECEPCIONISTA','MEDICO')),
        CONSTRAINT FK_UsuarioSistema_Medico FOREIGN KEY (ID_Medico)
            REFERENCES dbo.Medico(ID_Medico),
        CONSTRAINT CK_UsuarioSistema_Medico CHECK
            ((Rol = 'MEDICO' AND ID_Medico IS NOT NULL) OR
             (Rol <> 'MEDICO' AND ID_Medico IS NULL))
    );
END;
GO


IF NOT EXISTS (
    SELECT 1 FROM sys.indexes
    WHERE name = 'UX_UsuarioSistema_ID_Medico'
      AND object_id = OBJECT_ID('dbo.UsuarioSistema')
)
BEGIN
    CREATE UNIQUE INDEX UX_UsuarioSistema_ID_Medico
        ON dbo.UsuarioSistema(ID_Medico)
        WHERE ID_Medico IS NOT NULL AND Activo = 1;
END;
GO

IF NOT EXISTS (
    SELECT 1 FROM sys.indexes
    WHERE name = 'IX_UsuarioSistema_Rol_Activo'
      AND object_id = OBJECT_ID('dbo.UsuarioSistema')
)
BEGIN
    CREATE INDEX IX_UsuarioSistema_Rol_Activo
        ON dbo.UsuarioSistema(Rol, Activo);
END;
GO

SELECT ID_Usuario, Usuario, NombreCompleto, Rol, ID_Medico,
       Activo, DebeCambiarClave, FechaCreacion, UltimoAcceso
FROM dbo.UsuarioSistema
ORDER BY ID_Usuario;
GO


-- ========================================================================================
-- SQL - FASE 3: HISTORIAL Y AUDITORIA
-- ========================================================================================

/* ================================================================
   HOSPITAL CARE 2.0 - FASE 3
   Historial de actividad y auditoria del sistema
   Ejecutar UNA SOLA VEZ en SSMS sobre BD_Hospitalaria_Bloque3_2026.
   No elimina ni modifica pacientes, medicos, citas ni usuarios existentes.
   ================================================================ */
USE BD_Hospitalaria_Bloque3_2026;
GO

IF OBJECT_ID('dbo.AuditoriaSistema', 'U') IS NULL
BEGIN
    CREATE TABLE dbo.AuditoriaSistema
    (
        ID_Auditoria BIGINT IDENTITY(1,1) NOT NULL
            CONSTRAINT PK_AuditoriaSistema PRIMARY KEY,
        ID_Usuario INT NULL,
        Usuario VARCHAR(40) NOT NULL,
        NombreCompleto NVARCHAR(120) NULL,
        Rol VARCHAR(20) NOT NULL,
        Accion VARCHAR(60) NOT NULL,
        Modulo VARCHAR(50) NOT NULL,
        Descripcion NVARCHAR(500) NOT NULL,
        Referencia VARCHAR(60) NULL,
        Resultado VARCHAR(20) NOT NULL
            CONSTRAINT DF_AuditoriaSistema_Resultado DEFAULT ('EXITOSO'),
        FechaHora DATETIME2(0) NOT NULL
            CONSTRAINT DF_AuditoriaSistema_FechaHora DEFAULT (SYSDATETIME()),
        CONSTRAINT CK_AuditoriaSistema_Resultado
            CHECK (Resultado IN ('EXITOSO', 'FALLIDO'))
    );
END;
GO

IF NOT EXISTS (
    SELECT 1 FROM sys.indexes
    WHERE name = 'IX_AuditoriaSistema_FechaHora'
      AND object_id = OBJECT_ID('dbo.AuditoriaSistema')
)
BEGIN
    CREATE INDEX IX_AuditoriaSistema_FechaHora
        ON dbo.AuditoriaSistema(FechaHora DESC);
END;
GO

IF NOT EXISTS (
    SELECT 1 FROM sys.indexes
    WHERE name = 'IX_AuditoriaSistema_Usuario_FechaHora'
      AND object_id = OBJECT_ID('dbo.AuditoriaSistema')
)
BEGIN
    CREATE INDEX IX_AuditoriaSistema_Usuario_FechaHora
        ON dbo.AuditoriaSistema(Usuario, FechaHora DESC);
END;
GO

IF NOT EXISTS (
    SELECT 1 FROM sys.indexes
    WHERE name = 'IX_AuditoriaSistema_Accion_FechaHora'
      AND object_id = OBJECT_ID('dbo.AuditoriaSistema')
)
BEGIN
    CREATE INDEX IX_AuditoriaSistema_Accion_FechaHora
        ON dbo.AuditoriaSistema(Accion, FechaHora DESC);
END;
GO

SELECT TOP (20)
    ID_Auditoria, Usuario, NombreCompleto, Rol, Accion, Modulo,
    Descripcion, Referencia, Resultado, FechaHora
FROM dbo.AuditoriaSistema
ORDER BY FechaHora DESC;
GO


-- ========================================================================================
-- SQL - FASE 4: TABLA DE RESPALDOS
-- ========================================================================================

/* ================================================================
   HOSPITAL CARE 2.0 - FASE 4
   Registro de copias de seguridad y recuperación de base de datos.
   Ejecutar UNA SOLA VEZ en SSMS sobre BD_Hospitalaria_Bloque3_2026.
   No elimina ni modifica pacientes, médicos, citas, usuarios ni auditoría.
   ================================================================ */
USE [BD_Hospitalaria_Bloque3_2026];
GO

IF OBJECT_ID('dbo.RespaldoSistema', 'U') IS NULL
BEGIN
    CREATE TABLE dbo.RespaldoSistema
    (
        ID_Respaldo BIGINT IDENTITY(1,1) NOT NULL
            CONSTRAINT PK_RespaldoSistema PRIMARY KEY,
        NombreArchivo NVARCHAR(260) NOT NULL,
        RutaArchivo NVARCHAR(500) NOT NULL,
        BaseDatos SYSNAME NOT NULL,
        TipoRespaldo VARCHAR(20) NOT NULL
            CONSTRAINT DF_RespaldoSistema_Tipo DEFAULT ('FULL'),
        Usuario VARCHAR(40) NOT NULL,
        NombreCompleto NVARCHAR(120) NULL,
        Estado VARCHAR(24) NOT NULL
            CONSTRAINT DF_RespaldoSistema_Estado DEFAULT ('EN_PROCESO'),
        TamanoBytes BIGINT NULL,
        FechaInicio DATETIME2(0) NOT NULL
            CONSTRAINT DF_RespaldoSistema_FechaInicio DEFAULT (SYSDATETIME()),
        FechaFin DATETIME2(0) NULL,
        Detalle NVARCHAR(1000) NULL,
        CONSTRAINT CK_RespaldoSistema_Estado
            CHECK (Estado IN ('EN_PROCESO', 'VERIFICADO', 'ERROR')),
        CONSTRAINT CK_RespaldoSistema_Tipo
            CHECK (TipoRespaldo IN ('FULL'))
    );
END;
GO

IF NOT EXISTS (
    SELECT 1 FROM sys.indexes
    WHERE name = 'IX_RespaldoSistema_FechaInicio'
      AND object_id = OBJECT_ID('dbo.RespaldoSistema')
)
BEGIN
    CREATE INDEX IX_RespaldoSistema_FechaInicio
        ON dbo.RespaldoSistema(FechaInicio DESC);
END;
GO

SELECT TOP (20)
    ID_Respaldo, NombreArchivo, RutaArchivo, BaseDatos, TipoRespaldo,
    Estado, FechaInicio, FechaFin, Usuario, Detalle
FROM dbo.RespaldoSistema
ORDER BY FechaInicio DESC, ID_Respaldo DESC;
GO


-- ========================================================================================
-- SQL - FASE 5: PROCEDIMIENTO DE RESPALDO ODBC
-- ========================================================================================

USE [BD_Hospitalaria_Bloque3_2026];
GO

CREATE OR ALTER PROCEDURE dbo.usp_HC_CrearRespaldoApp
    @RutaArchivo NVARCHAR(500)
AS
BEGIN
    SET NOCOUNT ON;

    IF @RutaArchivo IS NULL
       OR @RutaArchivo NOT LIKE N'C:\SQLBackups\%.bak'
        THROW 50011, 'Ruta de respaldo no permitida.', 1;

    DECLARE @RutaSQL NVARCHAR(1100);
    DECLARE @SQL NVARCHAR(MAX);

    SET @RutaSQL = N'N''' + REPLACE(@RutaArchivo, N'''', N'''''') + N'''';

    -- Ejecutar el respaldo completo. No se usa STATS para evitar mensajes
    -- de progreso adicionales en la comunicacion ODBC.
    SET @SQL =
        N'BACKUP DATABASE [BD_Hospitalaria_Bloque3_2026] TO DISK = ' +
        @RutaSQL +
        N' WITH COPY_ONLY, INIT, CHECKSUM;';

    EXEC sys.sp_executesql @SQL;

    -- Confirmar que SQL Server registro la finalizacion del respaldo exacto.
    IF NOT EXISTS (
        SELECT 1
        FROM msdb.dbo.backupset AS B
        INNER JOIN msdb.dbo.backupmediafamily AS M
            ON B.media_set_id = M.media_set_id
        WHERE B.database_name = N'BD_Hospitalaria_Bloque3_2026'
          AND B.type = 'D'
          AND B.backup_finish_date IS NOT NULL
          AND UPPER(LTRIM(RTRIM(M.physical_device_name))) =
              UPPER(LTRIM(RTRIM(@RutaArchivo)))
    )
        THROW 50012, 'SQL Server no registro el respaldo completo solicitado.', 1;

    -- Verificar la integridad del archivo. Si falla, el procedimiento
    -- devuelve un error y la aplicacion no lo marca como verificado.
    SET @SQL =
        N'RESTORE VERIFYONLY FROM DISK = ' +
        @RutaSQL + N' WITH CHECKSUM;';

    EXEC sys.sp_executesql @SQL;

    -- Importante: este procedimiento no devuelve SELECT ni resultsets.
    -- La aplicacion consulta msdb por separado despues de dbExecute().
END;
GO

-- Comprobacion de existencia del procedimiento (solo lectura).
SELECT
    OBJECT_ID(N'dbo.usp_HC_CrearRespaldoApp', N'P') AS IdProcedimiento,
    N'dbo.usp_HC_CrearRespaldoApp' AS NombreProcedimiento;
GO


-- ========================================================================================
-- SQL - VERIFICACION FINAL (SOLO LECTURA)
-- ========================================================================================

/* ================================================================
   HOSPITAL CARE 2.0 - FASE 5
   Verificacion integral de la base de datos.
   SOLO CONSULTAS DE LECTURA: no crea, modifica ni elimina datos.
   Base: BD_Hospitalaria_Bloque3_2026
   ================================================================ */
USE [BD_Hospitalaria_Bloque3_2026];
GO
SET NOCOUNT ON;

-- 1. Estado general de la base de datos.
SELECT
    DB_NAME() AS BaseDatos,
    d.state_desc AS Estado,
    d.recovery_model_desc AS ModeloRecuperacion,
    CAST(SERVERPROPERTY('ProductVersion') AS varchar(30)) AS VersionSQLServer
FROM sys.databases AS d
WHERE d.name = DB_NAME();
GO

-- 2. Comprobar que existan las tablas requeridas.
SELECT
    v.NombreTabla,
    CASE WHEN OBJECT_ID(N'dbo.' + v.NombreTabla, N'U') IS NULL
         THEN 'FALTA' ELSE 'OK' END AS Estado
FROM (VALUES
    (N'Paciente'),
    (N'Medico'),
    (N'Especialidad'),
    (N'Cita'),
    (N'Diagnostico'),
    (N'UsuarioSistema'),
    (N'AuditoriaSistema'),
    (N'RespaldoSistema')
) AS v(NombreTabla)
ORDER BY v.NombreTabla;
GO

-- 3. Cantidad de registros principales.
SELECT 'Paciente' AS Tabla, COUNT_BIG(*) AS Total FROM dbo.Paciente
UNION ALL SELECT 'Medico', COUNT_BIG(*) FROM dbo.Medico
UNION ALL SELECT 'Especialidad', COUNT_BIG(*) FROM dbo.Especialidad
UNION ALL SELECT 'Cita', COUNT_BIG(*) FROM dbo.Cita
UNION ALL SELECT 'Diagnostico', COUNT_BIG(*) FROM dbo.Diagnostico
UNION ALL SELECT 'UsuarioSistema', COUNT_BIG(*) FROM dbo.UsuarioSistema
UNION ALL SELECT 'AuditoriaSistema', COUNT_BIG(*) FROM dbo.AuditoriaSistema
UNION ALL SELECT 'RespaldoSistema', COUNT_BIG(*) FROM dbo.RespaldoSistema;
GO

-- 4. Revisar relaciones y posibles registros huerfanos.
SELECT 'Citas sin paciente' AS Validacion, COUNT_BIG(*) AS Total
FROM dbo.Cita AS C
LEFT JOIN dbo.Paciente AS P ON P.ID_Paciente = C.ID_Paciente
WHERE P.ID_Paciente IS NULL
UNION ALL
SELECT 'Citas sin medico', COUNT_BIG(*)
FROM dbo.Cita AS C
LEFT JOIN dbo.Medico AS M ON M.ID_Medico = C.ID_Medico
WHERE M.ID_Medico IS NULL
UNION ALL
SELECT 'Citas sin especialidad', COUNT_BIG(*)
FROM dbo.Cita AS C
LEFT JOIN dbo.Especialidad AS E ON E.ID_Especialidad = C.ID_Especialidad
WHERE E.ID_Especialidad IS NULL
UNION ALL
SELECT 'Diagnosticos sin cita', COUNT_BIG(*)
FROM dbo.Diagnostico AS D
LEFT JOIN dbo.Cita AS C ON C.ID_Cita = D.ID_Cita
WHERE C.ID_Cita IS NULL
UNION ALL
SELECT 'Cuentas medicas sin medico vinculado', COUNT_BIG(*)
FROM dbo.UsuarioSistema AS U
LEFT JOIN dbo.Medico AS M ON M.ID_Medico = U.ID_Medico
WHERE U.Rol = 'MEDICO' AND (U.ID_Medico IS NULL OR M.ID_Medico IS NULL);
GO

-- 5. Revisar documentos duplicados y estados de citas no reconocidos.
SELECT Documento, COUNT_BIG(*) AS Repeticiones
FROM dbo.Paciente
WHERE Documento IS NOT NULL AND LTRIM(RTRIM(Documento)) <> ''
GROUP BY Documento
HAVING COUNT_BIG(*) > 1;
GO
SELECT Estado, COUNT_BIG(*) AS Total
FROM dbo.Cita
GROUP BY Estado
ORDER BY Estado;
GO
SELECT COUNT_BIG(*) AS CitasConEstadoNoReconocido
FROM dbo.Cita
WHERE Estado NOT IN ('Programada', 'Atendida', 'Cancelada') OR Estado IS NULL;
GO

-- 6. Resumen de usuarios por perfil y estado.
SELECT Rol, Activo, COUNT_BIG(*) AS Total
FROM dbo.UsuarioSistema
GROUP BY Rol, Activo
ORDER BY Rol, Activo DESC;
GO
SELECT
    CASE WHEN COUNT_BIG(*) > 0 THEN 'OK' ELSE 'REVISAR' END AS EstadoAdministradorActivo,
    COUNT_BIG(*) AS TotalAdministradoresActivos
FROM dbo.UsuarioSistema
WHERE Rol = 'ADMINISTRADOR' AND Activo = 1;
GO

-- 7. Comprobar restricciones deshabilitadas o no confiables.
SELECT name AS Restriccion, is_disabled AS Deshabilitada,
       is_not_trusted AS NoConfiable
FROM sys.foreign_keys
WHERE is_disabled = 1 OR is_not_trusted = 1
ORDER BY name;
GO

-- 8. Resumen de auditoria.
SELECT Accion, Resultado, COUNT_BIG(*) AS Total
FROM dbo.AuditoriaSistema
GROUP BY Accion, Resultado
ORDER BY Accion, Resultado;
GO
SELECT TOP (20)
    FechaHora, Usuario, Rol, Accion, Modulo, Resultado, Referencia, Descripcion
FROM dbo.AuditoriaSistema
ORDER BY FechaHora DESC, ID_Auditoria DESC;
GO

-- 9. Resumen de respaldos y ultimo respaldo verificado.
SELECT Estado, COUNT_BIG(*) AS Total
FROM dbo.RespaldoSistema
GROUP BY Estado
ORDER BY Estado;
GO
SELECT TOP (10)
    FechaInicio, FechaFin, NombreArchivo, Estado, TamanoBytes,
    Usuario, RutaArchivo, Detalle
FROM dbo.RespaldoSistema
ORDER BY FechaInicio DESC, ID_Respaldo DESC;
GO
SELECT MAX(FechaFin) AS UltimoRespaldoVerificado
FROM dbo.RespaldoSistema
WHERE Estado = 'VERIFICADO';
GO

-- 10. Fin de la verificacion. Todas las consultas anteriores son de lectura.
PRINT 'Verificacion SQL finalizada. No se modificaron datos.';
GO


-- =============================================================================
-- CONSULTA ADICIONAL: VERIFICAR CUENTAS DE USUARIO SIN MOSTRAR CONTRASENAS
-- Consulta de solo lectura. No muestra PasswordHash.
-- =============================================================================
USE [BD_Hospitalaria_Bloque3_2026];
GO

SELECT
    ID_Usuario,
    Usuario,
    NombreCompleto,
    Rol,
    ID_Medico,
    CASE WHEN Activo = 1 THEN 'ACTIVO' ELSE 'INACTIVO' END AS Estado,
    CASE WHEN DebeCambiarClave = 1 THEN 'SI' ELSE 'NO' END AS DebeCambiarClave,
    FechaCreacion,
    UltimoAcceso
FROM dbo.UsuarioSistema
ORDER BY FechaCreacion DESC, ID_Usuario DESC;
GO
