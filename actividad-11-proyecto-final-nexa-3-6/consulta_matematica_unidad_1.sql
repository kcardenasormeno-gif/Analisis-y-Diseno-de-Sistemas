USE NEXA_36_PRUEBAS;
GO

SELECT
    us.nombre AS Estudiante,
    ca.curso AS Area,
    ca.competencia AS Competencia,
    ca.unidad AS Unidad,
    u.bimestre AS Bimestre,
    ca.calificacion AS Nivel_Logro

FROM dbo.Calificaciones AS ca

INNER JOIN dbo.Estudiantes AS e
    ON e.usuario = ca.estudiante_usuario

INNER JOIN dbo.Usuarios AS us
    ON us.usuario = e.usuario

INNER JOIN dbo.Unidades AS u
    ON u.unidad = ca.unidad

WHERE ca.curso = N'Matemática'
AND ca.unidad = N'Unidad 1'

ORDER BY us.nombre, ca.competencia;