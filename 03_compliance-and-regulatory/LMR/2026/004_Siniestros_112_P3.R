#@uthor Act. Alejandro ALberto García de León Jiménez
#####Cruce con suma asegurada
#####Se continua trabajando con el archivo Siniestros_ramo_112 insumo para cálculo de LMR
###PARTE 2
names(XC)
#####De la agrupación tipo RR4 con duración real se separan las concatenaciones de las 
##pólizas 
Def =XC%>%
  separate_longer_delim(Cobertura_D, delim = "|")
######Se determinan pólizas siniestradas en el ejercicio que no se encuentren en el corte específico
#k = setdiff(Complemento$Póliza,Def$Cobertura_D)
####revisión particular
#Vigor$Fin_vig[Vigor$poliza %in% k[c(13,15)]]
###Dada la naturaleza de los negocios no pueden tratarse igual ciertas pólizas
##################################################################
###############SECCIÓN 1
####Polizas TA
XC1 = XC[sapply(XC$Cobertura_D,function(x){grepl("^(TA)", x, perl = TRUE)}),]
seleccionador = XC1%>%select("Suma_LMR","Cobertura_D","Consecutivo")
seleccionador = seleccionador%>%separate_longer_delim(Cobertura_D, delim = "|")
seleccionador = seleccionador%>%separate_longer_delim(Consecutivo, delim = "|")
##########Separación póliza-certificado
seleccionador = seleccionador%>%distinct()
#####Como suma asegurada se recupera el máximo
seleccionador <- seleccionador %>%
  group_by(Cobertura_D,Consecutivo) %>%
  summarise(
    Suma_LMR = max(Suma_LMR, na.rm = TRUE),
    .groups = "drop"
  )
seleccionador1 = seleccionador%>%distinct()
##############                                                                                 Garantía=sum(Garantía, na.rm = TRUE),Monto = sum(Monto))
##############################SECCIÓN 2
#################################POLIZAS NO TA
XC2 = XC[sapply(XC$Cobertura_D,function(x){grepl("^(?!TA)", x, perl = TRUE)}),]
seleccionador = XC2%>%select("Suma_LMR","Cobertura_D" )
seleccionador = seleccionador%>%separate_longer_delim(Cobertura_D, delim = "|")
seleccionador = seleccionador%>%distinct()
seleccionador <- seleccionador %>%
  group_by(Cobertura_D) %>%
  summarise(
    Suma_LMR = max(Suma_LMR, na.rm = TRUE),
    .groups = "drop"
  )
seleccionador2 = seleccionador%>%distinct()
##########################################################
#Cuidado siniestro DA-EE-0211 monto -1000
SDEF_2026 = Siniestros_ramo_112_2026%>%group_by(No..Reclamación,Año,Póliza,Producto,Cobertura,Moneda,`Fecha Ocurrido`)%>%summarise(`Suma Asegurada` = first(`Suma Asegurada`),
                                                                                                                                   Garantía=sum(Garantía, na.rm = TRUE),Monto = sum(Monto))
SDEF_2026$`Suma Asegurada` = as.numeric(SDEF_2026$`Suma Asegurada`)
##########################################################################
