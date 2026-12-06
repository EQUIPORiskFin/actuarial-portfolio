#@uthor Act. Alejandro ALberto García de León Jiménez
#######En este código se prepara la información del archivo Siniestros_ramo_112.xlsx insumo del cákculo del LMR
##########PARTE 1
###########Información de siniestros
##Base a trabajar
Historica = Siniestros
###Se trabaja con dos extractos, uno de la base histórica y otro de los siniestros ocurridos en el ejercicio hasta el corte.
Siniestros_ramo_112_2026 = data.frame(`No. Reclamación` = Historica$`No. De reclamación`)
####Columnas adicionales
#################Outputs: Archivo Siniestros_ramo_112_2026 y Complemento
#####Primera variable: Año
Siniestros_ramo_112_2026$Año = year(Historica$`Fecha Ocurrido`)
#####Segunda variable: Póliza
Siniestros_ramo_112_2026$Póliza  =Historica$Póliza
#####Tercera variable: Producto
Siniestros_ramo_112_2026$Producto = Historica$Producto
#####Cuarta variable: `Suma Asegurada`
Siniestros_ramo_112_2026$`Suma Asegurada` = Historica$Suma_Asegurada
#####Quinta variable Cobertura
Siniestros_ramo_112_2026$Cobertura = 0
#####Sexta variable Moneda
Siniestros_ramo_112_2026$Moneda = Historica$Moneda
#####Novena variable Garantía
###Variale de naturaleza informativa y de validación es el pago mas allá de lo provisionado.
Siniestros_ramo_112_2026$Garantía = Historica$Monto
#####Décima variable Monto
Siniestros_ramo_112_2026$Monto = Historica$Monto
#####Unodécima variable `Fecha Ocurrido`
Siniestros_ramo_112_2026$`Fecha Ocurrido`  =Historica$`Fecha Ocurrido`
