
Sub Dur_Rem_Prom()

    ' Optimización: desactiva funciones que ralentizan la ejecución
    Application.ScreenUpdating = False
    Application.Calculation = xlCalculationManual
    Application.EnableEvents = False

    ' Declaración de variables
    Dim ws As Worksheet
    Dim ultimaFila As Long
    Dim i As Long, j As Long, k As Long
    Dim fechaCorte As Date
    Dim fechaInicio As Date
    Dim fechaFin As Date
    Dim diasTotalesVigencia As Long
    Dim inicioPeriodo As Date
    Dim finPeriodo As Date
    Dim diasPeriodo As Long
    Dim diasRestantes As Long
    Dim fechaCorteIterada As Date
    Dim anioHistorico As Integer

    ' Solicita al usuario la fecha de corte
    On Error GoTo Cancelado
    fechaCorte = InputBox("Ingrese la fecha de corte (dd/mm/aaaa):", "Fecha de Corte")
    If fechaCorte = 0 Then GoTo RestaurarFunciones
    On Error GoTo 0

    ' Define la hoja activa y busca la última fila con datos en la columna F
    Set ws = ActiveSheet
    ultimaFila = ws.Cells(ws.Rows.Count, "F").End(xlUp).Row

    ' Establece encabezados en las columnas AD y AE
    ws.Cells(1, "AD").Value = "DurProm"
    ws.Cells(1, "AE").Value = "DurRem"

    ' Ejecuta el cálculo para la fecha de corte y los 4 años anteriores
    For k = 0 To 4
        fechaCorteIterada = DateAdd("yyyy", -k, fechaCorte)

        For i = 2 To ultimaFila

            If IsNumeric(ws.Cells(i, "K").Value) Then
                anioHistorico = ws.Cells(i, "K").Value

                If Year(fechaCorteIterada) <> anioHistorico Then GoTo SiguienteFila

                If IsDate(ws.Cells(i, "F").Value) And IsDate(ws.Cells(i, "G").Value) Then
                    fechaInicio = ws.Cells(i, "F").Value
                    fechaFin = ws.Cells(i, "G").Value

                    If fechaFin <= fechaInicio Then GoTo SiguienteFila

                    diasTotalesVigencia = DateDiff("d", fechaInicio, fechaFin)
                    If diasTotalesVigencia <= 0 Then GoTo SiguienteFila

                    j = 0

                    Do
                        inicioPeriodo = DateAdd("yyyy", j, fechaInicio)
                        finPeriodo = DateAdd("yyyy", 1, inicioPeriodo)
                        If finPeriodo > fechaFin Then finPeriodo = fechaFin

                        If fechaCorteIterada >= inicioPeriodo And fechaCorteIterada < finPeriodo Then
                            diasPeriodo = DateDiff("d", inicioPeriodo, finPeriodo)
                            diasRestantes = DateDiff("d", fechaCorteIterada, finPeriodo)

                            If (ws.Cells(i, "AD").Value = "" Or ws.Cells(i, "AD").Value = 0) And diasPeriodo > 0 Then
                                ws.Cells(i, "AD").Value = diasPeriodo
                            End If

                            If (ws.Cells(i, "AE").Value = "" Or ws.Cells(i, "AE").Value = 0) And diasRestantes > 0 Then
                                ws.Cells(i, "AE").Value = diasRestantes
                            End If

                            Exit Do
                        End If

                        j = j + 1
                    Loop While inicioPeriodo < fechaFin

                End If
            End If

SiguienteFila:
        Next i
    Next k

    MsgBox "Cálculo completado para 5 fechas de corte. Revisa columnas AD (DurProm) y AE (DurRem).", vbInformation

RestaurarFunciones:
    ' Reactiva las funciones desactivadas
    Application.ScreenUpdating = True
    Application.Calculation = xlCalculationAutomatic
    Application.EnableEvents = True
    Exit Sub

Cancelado:
    MsgBox "Operación cancelada o fecha inválida.", vbExclamation
    GoTo RestaurarFunciones

End Sub
