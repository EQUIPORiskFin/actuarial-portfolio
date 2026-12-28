Option Explicit

Sub Generar_REV()

    Dim wb As Workbook
    Dim ws As Worksheet
    Dim hoja As Worksheet
    Dim tabla As ListObject
    Dim datos As Variant

    Dim grupos As Object
    Dim registros As Object
    Dim claves As Object

    Dim columnas As Variant
    Dim indices(0 To 7) As Long

    Dim i As Long, j As Long
    Dim clave As String
    Dim valor As String
    Dim prima As Double
    Dim item As Variant
    Dim resultado As Variant
    Dim llave As Variant
    Dim fila As Long

    Set wb = ActiveWorkbook

    ' Buscar tabla estructurada
    For Each hoja In wb.Worksheets

        Set tabla = Nothing

        On Error Resume Next
        Set tabla = hoja.ListObjects("Tabla1")
        On Error GoTo 0

        If Not tabla Is Nothing Then Exit For

    Next hoja

    If tabla Is Nothing Then
        MsgBox "No se encontró Tabla1."
        Exit Sub
    End If

    If tabla.DataBodyRange Is Nothing Then
        MsgBox "Tabla1 no contiene registros."
        Exit Sub
    End If

    ' Campos requeridos
    columnas = Array( _
        "Ramo o Subramo", _
        "Año", _
        "poliza", _
        "asegurado", _
        "consecutivo", _
        "Moneda", _
        "Prima_neta", _
        "Cve Esq 1" _
    )

    ' Identificar columnas por nombre
    For j = 0 To 7

        On Error Resume Next
        indices(j) = tabla.ListColumns(columnas(j)).Index
        On Error GoTo 0

        If indices(j) = 0 Then
            MsgBox "Falta la columna: " & columnas(j)
            Exit Sub
        End If

    Next j

    datos = tabla.DataBodyRange.Value2

    Set grupos = CreateObject("Scripting.Dictionary")

    ' Recorrer registros
    For i = 1 To UBound(datos, 1)

        clave = ""

        For j = 0 To 5

            valor = CStr(datos(i, indices(j)))
            clave = clave & Len(valor) & ":" & valor

        Next j

        If Not grupos.Exists(clave) Then

            Set registros = CreateObject("Scripting.Dictionary")

            ReDim resultado(0 To 7)

            For j = 0 To 5
                resultado(j) = datos(i, indices(j))
            Next j

            resultado(6) = 0#
            Set resultado(7) = registros

            grupos.Add clave, resultado

        End If

        item = grupos(clave)

        ' Sumar prima
        If IsNumeric(datos(i, indices(6))) Then

            prima = CDbl(datos(i, indices(6)))
            item(6) = item(6) + prima

        End If

        ' Recuento distinto
        Set registros = item(7)

        If Not IsError(datos(i, indices(7))) Then

            If Not IsEmpty(datos(i, indices(7))) Then

                valor = CStr(datos(i, indices(7)))

                If Len(valor) > 0 Then
                    registros(valor) = True
                End If

            End If

        End If

        grupos(clave) = item

    Next i

    ' Crear hoja de salida
    Set ws = wb.Worksheets.Add
    ws.Name = "REV_" & Format(Now, "hhmmss")

    ' Encabezados
    For j = 0 To 5
        ws.Cells(1, j + 1).Value = columnas(j)
    Next j

    ws.Cells(1, 7).Value = "Suma de Prima_neta"
    ws.Cells(1, 8).Value = "Recuento distinto de Cve Esq 1"

    ' Escribir resultados
    fila = 2

    For Each llave In grupos.Keys

        item = grupos(llave)

        For j = 0 To 5
            ws.Cells(fila, j + 1).Value = item(j)
        Next j

        ws.Cells(fila, 7).Value = item(6)

        Set registros = item(7)
        ws.Cells(fila, 8).Value = registros.Count

        fila = fila + 1

    Next llave

    ws.Columns.AutoFit

    MsgBox "Resultado REV generado correctamente.", vbInformation

End Sub
