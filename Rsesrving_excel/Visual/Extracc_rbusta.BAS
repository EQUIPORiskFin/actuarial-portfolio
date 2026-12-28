Sub ExtraerConfiguracionTD()

    Dim pt As PivotTable
    Dim pf As PivotField
    Dim df As PivotField
    Dim origen As Variant

    On Error Resume Next
    Set pt = ActiveCell.PivotTable
    On Error GoTo 0

    If pt Is Nothing Then
        MsgBox "Selecciona una celda de la tabla dinámica."
        Exit Sub
    End If

    Debug.Print "===== TABLA DINAMICA ====="
    Debug.Print "Nombre: " & pt.Name
    Debug.Print "Hoja: " & pt.Parent.Name

    ' Origen de datos
    On Error Resume Next
    Err.Clear
    origen = pt.PivotCache.SourceData

    If Err.Number = 0 Then
        If IsArray(origen) Then
            Debug.Print "Origen: matriz de referencias"
        Else
            Debug.Print "Origen: " & CStr(origen)
        End If
    Else
        Debug.Print "Origen: no disponible"
    End If
    On Error GoTo 0

    Debug.Print "===== CAMPOS DE FILAS ====="

    For Each pf In pt.RowFields
        Debug.Print "Campo: " & pf.Name
        On Error Resume Next
        Debug.Print "Posicion: " & pf.Position
        On Error GoTo 0
    Next pf

    Debug.Print "===== CAMPOS DE COLUMNAS ====="

    For Each pf In pt.ColumnFields
        Debug.Print "Campo: " & pf.Name
        On Error Resume Next
        Debug.Print "Posicion: " & pf.Position
        On Error GoTo 0
    Next pf

    Debug.Print "===== FILTROS ====="

    For Each pf In pt.PageFields
        Debug.Print pf.Name
    Next pf

    Debug.Print "===== VALORES ====="

    For Each df In pt.DataFields

        Debug.Print "Nombre: " & df.Name

        On Error Resume Next

        Err.Clear
        Debug.Print "Origen: " & df.SourceName

        Err.Clear
        Debug.Print "Funcion: " & df.Function

        Err.Clear
        Debug.Print "Formato: " & df.NumberFormat

        On Error GoTo 0

    Next df

    Debug.Print "===== TODOS LOS CAMPOS ====="

    For Each pf In pt.PivotFields

        Debug.Print "Campo: " & pf.Name

        On Error Resume Next
        Debug.Print "Origen: " & pf.SourceName
        Debug.Print "Orientacion: " & pf.Orientation
        On Error GoTo 0

    Next pf

    MsgBox "Extraccion finalizada. Consulta Ctrl + G."

End Sub
