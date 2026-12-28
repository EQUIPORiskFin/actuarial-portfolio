Sub Crear_Tabla_Dinamica_DurProm()

    Dim wb As Workbook
    Dim ws As Worksheet
    Dim hoja As Worksheet
    Dim tabla As ListObject
    Dim cache As PivotCache
    Dim pt As PivotTable
    Dim campo As PivotField

    Set wb = ThisWorkbook

    ' Buscar Tabla1 en el libro
    For Each hoja In wb.Worksheets

        On Error Resume Next
        Set tabla = hoja.ListObjects("Tabla1")
        On Error GoTo 0

        If Not tabla Is Nothing Then Exit For

    Next hoja

    If tabla Is Nothing Then
        MsgBox "No se encontró la tabla Tabla1."
        Exit Sub
    End If

    ' Crear hoja de resultados
    Set ws = wb.Worksheets.Add(After:=wb.Worksheets(wb.Worksheets.Count))

    ws.Name = "DurProm_" & Format(Now, "hhmmss")

    ' Crear caché desde Tabla1
    Set cache = wb.PivotCaches.Create( _
        SourceType:=xlDatabase, _
        SourceData:=tabla.Range.Address( _
            ReferenceStyle:=xlR1C1, _
            External:=True))

    ' Crear tabla dinámica
    Set pt = cache.CreatePivotTable( _
        TableDestination:=ws.Range("A3"), _
        TableName:="TablaDinamica_DurProm")

    ' Primera agrupación
    With pt.PivotFields("Ramo o Subramo")
        .Orientation = xlRowField
        .Position = 1
    End With

    ' Segunda agrupación
    With pt.PivotFields("Año")
        .Orientation = xlRowField
        .Position = 2
    End With

    ' Primer campo de valores
    Set campo = pt.AddDataField( _
        pt.PivotFields("Prima emitida"), _
        "Suma de Prima emitida", _
        xlSum)

    campo.NumberFormat = "#,##0"

    ' Segundo campo de valores
    Set campo = pt.AddDataField( _
        pt.PivotFields("Prima emitida*DurProm"), _
        "Suma de Prima emitida*DurProm", _
        xlSum)

    campo.NumberFormat = "#,##0"

    ' Colocar los valores en columnas
    pt.DataPivotField.Orientation = xlColumnField
    pt.DataPivotField.Position = 1

    ' Actualizar tabla dinámica
    pt.RefreshTable

    MsgBox "Tabla dinámica DurProm creada correctamente.", vbInformation

End Sub
