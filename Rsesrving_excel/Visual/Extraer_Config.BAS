Sub ExtraerConfiguracionTD()

    Dim pt As PivotTable
    Dim pf As PivotField
    Dim df As PivotField

    On Error Resume Next
    Set pt = ActiveCell.PivotTable
    On Error GoTo 0

    If pt Is Nothing Then
        MsgBox "Selecciona una celda de la tabla dinámica."
        Exit Sub
    End If

    Debug.Print "===== TABLA DINÁMICA ====="
    Debug.Print "Nombre: " & pt.Name
    Debug.Print "Hoja: " & pt.Parent.Name
    Debug.Print "Origen: " & pt.PivotCache.SourceData

    Debug.Print "===== CAMPOS DE FILAS ====="

    For Each pf In pt.RowFields
        Debug.Print pf.Name & " | Posición: " & pf.Position
    Next pf

    Debug.Print "===== CAMPOS DE COLUMNAS ====="

    For Each pf In pt.ColumnFields
        Debug.Print pf.Name & " | Posición: " & pf.Position
    Next pf

    Debug.Print "===== FILTROS ====="

    For Each pf In pt.PageFields
        Debug.Print pf.Name
    Next pf

    Debug.Print "===== VALORES ====="

    For Each df In pt.DataFields

        Debug.Print "Campo: " & df.SourceName
        Debug.Print "Agregación: " & df.Function
        Debug.Print "Nombre: " & df.Caption
        Debug.Print "Formato: " & df.NumberFormat

    Next df

    MsgBox "Configuración extraída. Presiona Ctrl + G."

End Sub
