######Preparación para calculo LMR
#####Insumo Panel
###Variables requeridas 
###Poliza	Fecha Ini	Fecha Fin	DuraciÃ³n	anio	exposicion_anual	n_siniestros	_merge
####Poliza	Fecha Ini	Fecha Fin	DuraciÃ³n	anio	exposicion_anual
source("C:/Users/agarciadeleon/OneDrive - SPPIS/Escritorio/a/Funciones_RR4_V2.R")
source("C:/Users/agarciadeleon/OneDrive - SPPIS/Escritorio/a/Funciones_RR4_V3_GH.R")
#####Base histórica de expuestos y siniestros utilizada para la calibración de un modelo colectivo de frecuencia–severidad, que permite estimar la siniestralidad agregada anual del ramo.
##corte 30-sep-2026
####2022–2025
###Fuente Vigor usado en cálculo de reservas(diversos técnicos) RR3. Auditoría actuarial
library(readxl)
Vigor = read_excel("C:/Users/agarciadeleon/OneDrive - SPPIS/Escritorio/a/20260930_valuacion_reservas.xlsm", 
 sheet = "Base_res",skip = 1)
#Vigor$idRegistro  =Vigor$ID_CON
library(readxl)
Vigor <- read_excel("C:/Users/agarciadeleon/OneDrive - SPPIS/Escritorio/a/R09 RR4_SEP26 por Ramo_v7_CNSF 1.xlsx", 
                                               sheet = "Ramo05")
Vigor$`Cobertura_cnsf` = 0
Vigor$'Prima emitida' = Vigor$Prima_neta
DT = Agrupacion(Vigor)

DT = Preparar_Vigor(Vigor)
DT$inicio_vig[grepl("^TA",DT$poliza)] = DT$F_INI_ENDS[grepl("^TA",DT$poliza)]
DT$Fin_vig[grepl("^TA",DT$poliza)] = DT$F_FIN_ENDS[grepl("^TA",DT$poliza)]
Exp = DT%>%filter(DurRem<5)
names(DT)
XC = Agrupacion(DT)
XC = RR4(XC)
XC$multianual = ifelse(pmax(XC$DPajustada,366)<=366,"A","M")

DFR = Vigor%>%filter(POL =="EE00001311")
#####################################################33
###############################	n_siniestros
library(readxl)
Siniestros <- read_excel("D:/Limites maximos de retencion/OCURRIDO Y PAGADO SINIESTROS ENE A SEP 2026_ENTREGA.xlsx", 
                                                                 sheet = "DAÑOS", skip = 9)
Siniestros <- Siniestros[, colSums(!is.na(Siniestros)) > 0]
z = sort(unique(Siniestros$`Estatus siniestro`))
Siniestros= Siniestros%>%filter(!(`Estatus siniestro` %in% z[c(1,2,3,6)]))
#library(readr)
#Siniestros_ramo_112 <- read_csv("D:/Limites maximos de retencion/2026/Siniestros_ramo_112.csv")
#names(Siniestros_ramo_112)
#Siniestros_ramo_112 = Siniestros_ramo_112[1:13]
#names(Siniestros_ramo_112)
#Siniestros_ramo_112 = Siniestros_ramo_112[,-10]
#names(Siniestros_ramo_112)
################################################################3
################################################################
Historica <- read_excel("D:/Limites maximos de retencion/ASE_HIST.xlsx", skip = 7)
######Preparar archivo siniestros
nombres = c("No. Reclamación", "Año", "Póliza", "Producto", "Suma Asegurada",
  "Cobertura", "Moneda", "Estimado + aumento - disminución",
  "Estimado + aumento - disminución", "Garantía", "Monto",
  "Fecha Ocurrido")
Historica <- Historica[, colSums(!is.na(Historica)) > 0]
#######
##Base a trabajar
Siniestros_ramo_112_2026 = data.frame(`No. Reclamación` = Historica$`No.de Siniestro`)
Complemento = data.frame(`No. Reclamación` = Siniestros$`No.de Siniestro`)
####Columnas adicionales
Siniestros_ramo_112_2026$Año = year(Historica$`Fecha Ocurrido`)
Complemento$Año = year(Siniestros$`Fecha Ocurrido`)
Siniestros_ramo_112_2026$Póliza  =Historica$Póliza
Complemento$Póliza  = Siniestros$Póliza
Siniestros_ramo_112_2026$Producto = Historica$Producto
Complemento$Producto = Siniestros$Producto
Siniestros_ramo_112_2026$`Suma Asegurada` = Historica$`Suma Asegurada`
Complemento$`Suma Asegurada` = 0
Siniestros_ramo_112_2026$Cobertura = 0
Complemento$Cobertura = 0
Siniestros_ramo_112_2026$Moneda = Historica$Moneda
Complemento$Moneda = Siniestros$Moneda
Siniestros_ramo_112_2026 = Siniestros_ramo_112_2026%>%mutate(
  `Estimado + aumento - disminución...8` = ifelse(
    is.na(Historica$`Estimacion inicial`) | trimws(Historica$`Estimacion inicial`) == "",
    0,
    Historica$`Estimacion inicial`
  )
)
Complemento = Complemento %>%mutate(
  `Estimado + aumento - disminución...8` = ifelse(
    is.na(Siniestros$`Estimacion inicial`) | trimws(Siniestros$`Estimacion inicial`) == "",
    0,
    Siniestros$`Estimacion inicial`
  )
)
names(Historica)
Siniestros_ramo_112_2026$tipo_de_cambio = ifelse(Historica$Moneda ==20,Historica$"Monto pagado\r\nM.N."/Historica$"Monto pagado\r\nMoneda original",1)
Complemento$tipo_de_cambio = ifelse(Siniestros$Moneda ==20,Siniestros$"Monto pagado\r\nM.N."/Siniestros$"Monto pagado\r\nMoneda original",1)
#View(Siniestros_ramo_112_2026[is.na(Siniestros_ramo_112_2026$tipo_cambio),])
Siniestros_ramo_112_2026$tipo_de_cambio = ifelse(is.na(Siniestros_ramo_112_2026$tipo_de_cambio),20, Siniestros_ramo_112_2026$tipo_de_cambio)
Complemento$tipo_de_cambio = ifelse(is.na(Complemento$tipo_de_cambio),20, Complemento$tipo_de_cambio)
Siniestros_ramo_112_2026$`Estimado + aumento - disminución...8` <- coalesce(Siniestros_ramo_112_2026$`Estimado + aumento - disminución...8`, 0) +
  coalesce(Historica$`Aumento de reserva`, 0)- coalesce(Historica$`Disminución de reserva`, 0)
Complemento$`Estimado + aumento - disminución...8`=coalesce(Complemento$`Estimado + aumento - disminución...8`, 0) +
  coalesce(Siniestros$`Aumento de reserva`, 0)- coalesce(Siniestros$`Disminución de reserva`, 0)
Siniestros_ramo_112_2026$`Estimado + aumento - disminución...9` <- Siniestros_ramo_112_2026$`Estimado + aumento - disminución...8`*Siniestros_ramo_112_2026$tipo_de_cambio
Complemento$`Estimado + aumento - disminución...9` <-Complemento$`Estimado + aumento - disminución...8`*Complemento$tipo_de_cambio
Siniestros_ramo_112_2026$Garantía = Historica$"Monto pagado\r\nMoneda original"
Complemento$Garantía = Siniestros$"Monto pagado\r\nMoneda original"
Siniestros_ramo_112_2026$Monto = Siniestros_ramo_112_2026$`Estimado + aumento - disminución...9` 
Complemento$Monto = Complemento$`Estimado + aumento - disminución...9`
Siniestros_ramo_112_2026$`Fecha Ocurrido`  =Historica$`Fecha Ocurrido`
Complemento$`Fecha Ocurrido`  =Siniestros$`Fecha Ocurrido`
#####Cruce con suma asegurada
names(XC)
Def =XC%>%
  separate_longer_delim(Cobertura_D, delim = "|")
k = setdiff(Complemento$Póliza,Def$Cobertura_D)
Vigor$Fin_vig[Vigor$poliza %in% k[c(13,15)]]
####Polizas TA
XC1 = XC[sapply(XC$Cobertura_D,function(x){grepl("^(TA)", x, perl = TRUE)}),]
seleccionador = XC1%>%select("Suma_LMR","Cobertura_D","Consecutivo")
seleccionador = seleccionador%>%separate_longer_delim(Cobertura_D, delim = "|")
seleccionador = seleccionador%>%separate_longer_delim(Consecutivo, delim = "|")
seleccionador = seleccionador%>%distinct()
seleccionador <- seleccionador %>%
  group_by(Cobertura_D,Consecutivo) %>%
  summarise(
    Suma_LMR = max(Suma_LMR, na.rm = TRUE),
    .groups = "drop"
  )
seleccionador1 = seleccionador%>%distinct()
Complemento1 =  Complemento[sapply(Complemento$Póliza,function(x){grepl("^(TA)", x, perl = TRUE)}),]
Siniestros_ramo_TA_con_certificado <- read_excel("D:/Limites maximos de retencion/Siniestros_ramo_TA_con certificado.xlsx")
Tablero_TA = Siniestros_ramo_TA_con_certificado%>%select("Póliza","No..Reclamación","Certificado")%>%distinct
Complemento1 =Complemento1%>%left_join(Tablero_TA,by=c("Póliza", "No..Reclamación"="No..Reclamación"))
Complemento1 = Complemento1%>%left_join(seleccionador, by = c("Póliza" = "Cobertura_D","Certificado" = "Consecutivo"))
Complemento1 = Complemento1%>%distinct()
comp = sort(unique(Complemento1$Producto))
Complemento1 = Complemento1[Complemento1$Producto %in% comp[c(1)],]
Complemento1 = Complemento1%>%group_by(No..Reclamación,Año,Póliza,Certificado,Producto,Cobertura,Moneda,`Fecha Ocurrido`)%>%summarise(`Estimado + aumento - disminución...8`  =sum(`Estimado + aumento - disminución...8`),
                                                                                                                          `Estimado + aumento - disminución...9` = sum(`Estimado + aumento - disminución...9`),`Suma Asegurada` = max(`Suma_LMR`),
                                                                                                                          Garantía=sum(Garantía, na.rm = TRUE),Monto = sum(Monto))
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
##############################################
Complemento = Complemento%>%left_join(seleccionador, by = c("Póliza" = "Cobertura_D"))
Complemento = Complemento%>%distinct()
comp = sort(unique(Complemento$Producto))
Complemento1 = Complemento[Complemento$Producto %in% comp[c(1,2,6)],]
Complemento1 = Complemento1%>%group_by(No..Reclamación,Año,Póliza,Producto,Cobertura,Moneda,`Fecha Ocurrido`)%>%summarise(`Estimado + aumento - disminución...8`  =sum(`Estimado + aumento - disminución...8`),
                                                                                      `Estimado + aumento - disminución...9` = sum(`Estimado + aumento - disminución...9`),`Suma Asegurada` = max(`Suma_LMR`),
                                                                                      Garantía=sum(Garantía, na.rm = TRUE),Monto = sum(Monto))

#Cuidado siniestro DA-EE-0211 monto -1000


SDEF_2026 = Siniestros_ramo_112_2026%>%group_by(No..Reclamación,Año,Póliza,Producto,Cobertura,Moneda,`Fecha Ocurrido`)%>%summarise(`Estimado + aumento - disminución...8`  =sum(`Estimado + aumento - disminución...8`),
                                                                                                                                   `Estimado + aumento - disminución...9` = sum(`Estimado + aumento - disminución...9`),`Suma Asegurada` = first(`Suma Asegurada`),
                                                                                                                                   Garantía=sum(Garantía, na.rm = TRUE),Monto = sum(Monto))
SDEF_2026$`Suma Asegurada` = as.numeric(SDEF_2026$`Suma Asegurada`)
names(Complemento1)
SDEF_2026 = rbind(SDEF_2026 ,Complemento1)
SDEF_2026 = SDEF_2026%>%distinct()
SDEF_2026 = SDEF_2026%>%filter(Monto!=0)
df = sort(unique(SDEF_2026$Producto))
SDEF_2026 = SDEF_2026%>%filter(Producto %in% df[c(1,2,7)])
names(SDEF_2026)
orden <- c(
  "No..Reclamación",
  "Año",
  "Póliza",
  "Producto",
  "Suma Asegurada",
  "Cobertura",
  "Moneda",
  "Estimado + aumento - disminución...8",
  "Estimado + aumento - disminución...9",
  "Garantía",
  "Monto",
  "Fecha Ocurrido"
)
SDEF_2026  = SDEF_2026%>%group_by(Póliza,No..Reclamación,Producto)%>%mutate(`Estimado + aumento - disminución...8` = sum(`Estimado + aumento - disminución...8`,na.rm = TRUE),Monto = sum(Monto, na.rm = TRUE),
                                                                            `Estimado + aumento - disminución...9`= sum(`Estimado + aumento - disminución...9`,na.rm = TRUE),`Suma Asegurada` = max(`Suma Asegurada`, na.rm = TRUE), Garantía = max(Garantía, na.rm = TRUE))%>%distinct()
SDEF_2026 <- SDEF_2026[, orden]
SDEF_2026 = SDEF_2026[!is.na(SDEF_2026$Póliza),]

library(openxlsx)
write.xlsx(SDEF_2026,"D:/Limites maximos de retencion/2026/Siniestros_ramo_112.xlsx")
#################################################################################

####Construcción archivos panel
Panel_2026  = XC
Polizas_TA = Panel_2026[sapply(Panel_2026$Cobertura_D,function(x){grepl("^(TA)", x, perl = TRUE)}),]
Polizas_TA =  expandir(Polizas_TA,"Cobertura_D","Consecutivo")
Polizas_TA = Polizas_TA%>%distinct()
#######################################3
Polizas_ = Panel_2026[sapply(Panel_2026$Cobertura_D,function(x){grepl("^(?!TA)", x, perl = TRUE)}),]
Polizas_=  expandir(Polizas_,"Cobertura_D","Consecutivo")
Polizas_ = Polizas_%>%distinct()
Polizas_ = Polizas_%>%filter(abs(Polizas_$Sum_PEAn)>1)
Vigencia = Vigor%>%select("POL","F_EMI","F_INI_POL","F_FIN_POL", "SUBR","CERT")
corte <- as.POSIXct("2026-09-30")
Vigencia = Vigencia%>%filter(F_INI_POL<=corte & F_EMI<=corte)
Vigencia = Vigencia%>%filter(SUBR==112)
Vigencia1  = Vigencia[sapply(Vigencia$POL,function(x){grepl("^(?!TA)", x, perl = TRUE)}),]
Vigencia1 = Vigencia1%>%distinct()
Vigencia1 = Vigencia1%>%left_join(Polizas_ , by = c("POL"="Cobertura_D", "CERT"="Consecutivo"))
Panel_2026_D1 = data.frame(Poliza = Vigencia1$POL)
Panel_2026_D1$CERT = Vigencia1$CERT
Panel_2026_D1$`Fecha Ini` = Vigencia1$F_INI_POL
Panel_2026_D1$`Fecha Fin`= Vigencia1$F_FIN_POL
Panel_2026_D1$`DuraciÃ³n` = Vigencia1$DPajustada
Panel_2026_D1$anio = Vigencia1$Anio
Panel_2026_D1$exposicion_anual  =Vigencia1$Exposicion
Panel_2026_D1 = expandir(Panel_2026_D1,"exposicion_anual","anio")
Panel_2026_D1$exposicion_anual  =pmin(as.numeric(Panel_2026_D1$exposicion_anual)/365,1)
Panel_2026_D1 = Panel_2026_D1%>%distinct()
library(dplyr)
Sin_2 = SDEF_2026%>%filter(grepl("^(?!TA)", Póliza, perl = TRUE))
Sin_2  =Sin_2%>%arrange(Póliza)
Sin_2 = Sin_2%>%distinct()
#####################################################
Resumen2 <- Sin_2%>%
  group_by(Póliza,Año) %>%
  summarise(
    No_Reclamaciones = n(),
    Reclamaciones = paste0(`No..Reclamación`, collapse = "|"),
    .groups = "drop"
  )
Panel_2026_D1$anio  =as.numeric(Panel_2026_D1$anio)
Panel_2026_D1 = Panel_2026_D1%>%left_join(Resumen2, by = c("Poliza"="Póliza", "anio"="Año"))

sum(Panel_2026_D1$No_Reclamaciones, na.rm = TRUE)
sum(Panel_2026_D$No_Reclamaciones, na.rm = TRUE)

#######################################POLIZAS TA
Vigencia = Vigor%>%select("POL","F_EMI","F_INI_CERT","F_FIN_CERT", "SUBR", "CERT")
corte <- as.POSIXct("2026-09-30")
Vigencia$F_INI_POL = Vigencia$F_INI_CERT
Vigencia$F_FIN_POL = Vigencia$F_FIN_CERT
Vigencia = Vigencia%>%filter(F_INI_POL<=corte & F_EMI<=corte)
Vigencia = Vigencia%>%filter(SUBR==112)
Vigencia2  = Vigencia[sapply(Vigencia$POL,function(x){grepl("^(TA)", x, perl = TRUE)}),]
Vigencia2 = Vigencia2%>%left_join(Polizas_TA, by = c("POL"="Cobertura_D", "CERT"="Consecutivo"))
Panel_2026_D = data.frame(Poliza = Vigencia2$POL)
Panel_2026_D$CERT = Vigencia2$CERT
Panel_2026_D$`Fecha Ini` = Vigencia2$F_INI_POL
Panel_2026_D$`Fecha Fin`= Vigencia2$F_FIN_POL
Panel_2026_D$`DuraciÃ³n` = Vigencia2$DPajustada
Panel_2026_D$anio = Vigencia2$Anio
Panel_2026_D$exposicion_anual  =Vigencia2$Exposicion
Panel_2026_D = expandir(Panel_2026_D,"exposicion_anual","anio")
Panel_2026_D$exposicion_anual  =pmin(as.numeric(Panel_2026_D$exposicion_anual)/365,1)
Panel_2026_D = Panel_2026_D%>%distinct()
##Se pidió a siniestros los certificados
#Sin_1 = SDEF_2026%>%filter(grepl("^(TA)", Póliza, perl = TRUE))
#write.xlsx(Sin_1,"D:/Limites maximos de retencion/2026/Siniestros_ramo_TA.xlsx")
Siniestros_ramo_TA_con_certificado <- read_excel("D:/Limites maximos de retencion/Siniestros_ramo_TA_con certificado.xlsx")
Siniestros_ramo_TA_con_certificado = Siniestros_ramo_TA_con_certificado%>%select("No..Reclamación","Certificado","Póliza")%>%arrange(Póliza)
library(dplyr)
Sin_1 = SDEF_2026%>%filter(grepl("^(TA)", Póliza, perl = TRUE))
Sin_1  =Sin_1%>%arrange(Póliza)
#Sin_1  = cbind(Sin_1,Siniestros_ramo_TA_con_certificado)
Sin_1 = Sin_1%>%left_join(Siniestros_ramo_TA_con_certificado, by = c("Póliza"="Póliza","No..Reclamación"="No..Reclamación"))
#Sin_1$bien = ifelse(Sin_1$No..Reclamación...1 == Sin_1$No..Reclamación...13,1,0)
#names(Sin_1)[1]  = "No..Reclamación"
#names(Sin_1)[3] = "Póliza"
Sin_1 = Sin_1%>%distinct()
#####################################################
Resumen <- Sin_1%>%
  group_by(Póliza,Año,Certificado) %>%
  summarise(
    No_Reclamaciones = n(),
    Reclamaciones = paste0(`No..Reclamación`, collapse = "|"),
    .groups = "drop"
  )
Panel_2026_D$anio  =as.numeric(Panel_2026_D$anio)
Panel_2026_D = Panel_2026_D%>%left_join(Resumen, by = c("Poliza"="Póliza", "anio"="Año", "CERT" = "Certificado"))
#Panel_2026_D = Panel_2026_D%>%left_join(SDEF_2026, by = c("Poliza"="Póliza", "anio"="Año", "CERT" = "Certificado"))


Panel_LMR_2026 = rbind(Panel_2026_D,Panel_2026_D1)
Panel_LMR_2026$`_merge` = "left_only"
names(Panel_LMR_2026)
orden <- c(
  "Poliza",
  "CERT",
  "Fecha Ini",
  "Fecha Fin",
  "DuraciÃ³n",
  "exposicion_anual",
  "anio",
  "No_Reclamaciones",
  "_merge"
)
Panel_LMR_2026 = Panel_LMR_2026[,orden]
Panel_LMR_2026$`Fecha Ini` = as.Date(as.character(as.Date(Panel_LMR_2026$`Fecha Ini`)))
Panel_LMR_2026$`Fecha Fin` = as.Date(Panel_LMR_2026$`Fecha Fin`)
names(Panel_LMR_2026)[names(Panel_LMR_2026) == "No_Reclamaciones"] <- "n_siniestros"
Panel_LMR_2026$n_siniestros[is.na(Panel_LMR_2026$n_siniestros)] = 0
names(Panel_LMR_2026)[names(Panel_LMR_2026) == "No_Reclamaciones"] <- "n_siniestros"
#write.xlsx(Panel_LMR_2026,"D:/Limites maximos de retencion/2026/panel_SPP_D.xlsx")
#################################################
################################################
###Archivo vigor
library(readxl)
Vigor1 = read_excel("D:/Limites maximos de retencion/2026/Input_reservas/20260930_valuacion_reservas.xlsm", 
                   sheet = "Base_res",skip = 1)

DT1 = Polizas_VigorLMR(Vigor1)
DT1$inicio_vig[grepl("^TA",DT1$poliza)] = DT1$F_INI_ENDS[grepl("^TA",DT1$poliza)]
DT1$Fin_vig[grepl("^TA",DT1$poliza)] = DT1$F_FIN_ENDS[grepl("^TA",DT1$poliza)]
#Exp = DT%>%filter(DurRem<5)
#names(DT)
Agrup_1 = Agrupacion_LMR(DT1)
Agrup_1 = RR4_LMR(Agrup_1)
Agrup_1$multianual = ifelse(pmax(Agrup_1$DPajustada,366)<=366,"A","M")
Agrup_1=  expandir(Agrup_1,"Cobertura_D","Consecutivo")
Agrupa_Vigor = data.frame(POL = Agrup_1$Cobertura_D)
Agrupa_Vigor$Consecutivo = Agrup_1$Consecutivo
Agrupa_Vigor$`Fecha Ini` = Agrup_1$inicio_vig
Agrupa_Vigor$`Fecha Fin` = Agrup_1$Fin_vig
Agrupa_Vigor$Duración = Agrup_1$DPajustada
write.xlsx(Agrupa_Vigor,"D:/Limites maximos de retencion/2026/Polizas Vigor pesos-dol con vigencias.xlsx", sheetName = "Pesos Básica Depurada")
?write.xlsx
n_siniestros
##Vease Pag 140 PE, ejercicios 128, 129
set.seed(123)
Simular_nsiniestros = function(npol,lambda,pi){
  lam = (1-pi)*lambda
  der = rpois(npol, lam)
  return(der)
}
lambda=  0.3954788156177575
pi = 0.9757203689907209
uy = Simular_nsiniestros(length(Panel_LMR_2026$n_siniestros),lambda,pi)
#cumsum(uy)
ks.test(Panel_LMR_2026$n_siniestros,uy)
plot(cumsum(Panel_LMR_2026$n_siniestros),cumsum(uy))
abline(a = 0,b=1)
####################################33
###ks.test(cumsum(Panel_LMR_2026$n_siniestros),cumsum(uy))
quantile(uy)
###################################
library(arrow)
library(dplyr)

# Carpeta donde están los feather
ruta <- "D:/Limites maximos de retencion/2026/Output/Simulaciones"

# Lista de archivos
archivos <- list.files(
  path = ruta,
  pattern = "\\.feather$",
  full.names = TRUE
)

# Leer y unir todos
df <- archivos |>
  lapply(read_feather) |>
  bind_rows()

#######################################
###########################ACCIDENTES PERSONALES
df3 = df%>%group_by(sim_id)%>%summarise(sum(severity_simulada))%>%distinct()
library(readxl)
Vigor1 = read_excel("D:/Limites maximos de retencion/2026/Input_reservas/20260930_valuacion_reservas.xlsm", 
                    sheet = "Base_res",skip = 1)

DT1 = Polizas_VigorLMR(Vigor1,ramo="033")
#DT1$inicio_vig[grepl("^TA",DT1$poliza)] = DT1$F_INI_ENDS[grepl("^TA",DT1$poliza)]
#DT1$Fin_vig[grepl("^TA",DT1$poliza)] = DT1$F_FIN_ENDS[grepl("^TA",DT1$poliza)]
#Exp = DT%>%filter(DurRem<5)
#names(DT)
Agrup_1 = Agrupacion_LMR(DT1)
Agrup_1 = RR4_LMR(Agrup_1)
Agrup_1$multianual = ifelse(pmax(Agrup_1$DPajustada,366)<=366,"A","M")
Agrup_1=  expandir(Agrup_1,"Cobertura_D","Consecutivo")
Agrupa_Vigor = data.frame(POL = Agrup_1$Cobertura_D)

Accidentes <- read_excel("C:/Users/agarciadeleon/OneDrive - SPPIS/Ensayo/R09 RR4_SEP26 por Ramo_v7_CNSF 1.xlsx", 
                                               sheet = "Ramo22")

 
Vigor1 = Accidentes%>%filter((inicio_vig<=corte & corte<= Fin_vig )& (Fecha_emisión<=corte))
Vigor1= Vigor1%>%filter(tipoEndoso  == "A")
Insumo_Accidentes = data.frame(POL = Vigor1$poliza, ASEG = Vigor1$`No. Asegurados`)
Insumo_Accidentes$COB  =Vigor1$Cobertura...7
Insumo_Accidentes$FE_INI = Vigor1$inicio_vig
Insumo_Accidentes$FE_FIN = Vigor1$Fin_vig
Insumo_Accidentes$SA = Vigor1$LMR
library(dplyr)
library(tidyr)
Insumo_Accidentes <- Insumo_Accidentes%>%uncount(ASEG)
s = sort(unique(Insumo_Accidentes$COB))
Insumo_Accidentes_bas = Insumo_Accidentes[Insumo_Accidentes$COB==s[1],]
Insumo_Accidentes_adic = Insumo_Accidentes[Insumo_Accidentes$COB %in% s[c(2,3,4)],]
s = sort(unique(Insumo_Accidentes_adic$COB))
Insumo_Accidentes_adic$COB[Insumo_Accidentes_adic$COB==s[1]] = "Reembolso de Gastos Medicos"
Insumo_Accidentes_adic$COB[Insumo_Accidentes_adic$COB==s[2]] = "Perdidas Organicas A"
Insumo_Accidentes_adic$COB[Insumo_Accidentes_adic$COB==s[3]] = "Perdidas Organicas B"
#write.xlsx(Insumo_Accidentes_bas,"D:/Limites maximos de retencion/2026/Suma Asegurada AP Vigor.xlsx",sheetName = "Sheet1")
#write.xlsx(Insumo_Accidentes_adic,"D:/Limites maximos de retencion/2026/Suma Asegurada AP Vigor.xlsx",sheetName = "Sheet2")
library(openxlsx)

wb <- createWorkbook()

# Hoja 1
addWorksheet(wb, "Sheet1")
writeData(wb, sheet = "Sheet1", x = Insumo_Accidentes_bas)

# Hoja 2
addWorksheet(wb, "Sheet2")
writeData(wb, sheet = "Sheet2", x = Insumo_Accidentes_adic)

# Guardar archivo
saveWorkbook(wb, "D:/Limites maximos de retencion/2026/Suma Asegurada AP Vigor.xlsx", overwrite = TRUE)







sort(names(SDEF_2026 ))
sort(names(Complemento1))



names(Siniestros)
Sini = Siniestros%>%filter(`Fecha Ocurrido`<=corte)
names(Siniestros_ramo_112)
kj = sort(unique(Sini$Producto))
Sini= Sini%>%filter(Producto %in% kj[c(1,2,6)])
z = sort(unique(Sini$`Estatus siniestro`))
Sini = Sini%>%filter(!(`Estatus siniestro` %in% z[c(1,2,3,6)]))
Sini$`No. Reclamación` = Sini$`No. De reclamación`
Sini$Año = year(Sini$`Fecha Ocurrido`)
Sini$Póliza = Sini$Póliza
Sini$`Suma Asegurada` 
Sini$Cobertura 
Sini$Moneda = Sini$Moneda
Sini$`Estimado + aumento - disminución...8`  =Sini$`Estimacion inicial`+Sini$`Aumento de reserva`-Sini$`Disminución de reserva`+ifelse(is.na(Sini$"Gastos de ajuste\r\nMoneda original"),0,Sini$"Gastos de ajuste\r\nMoneda original") 
Sini$tipo_cambio = ifelse(Sini$Moneda ==20,Sini$"Monto pagado\r\nM.N." /Sini$"Monto pagado\r\nMoneda original",1)
#############Tipos de cambio incompletos
View(Sini[is.na(Sini$tipo_cambio),])
Sini$tipo_cambio = ifelse(is.na(Sini$tipo_cambio),20, Sini$tipo_cambio)
Sini$`Estimado + aumento - disminución...9` = Sini$tipo_cambio*Sini$`Estimado + aumento - disminución...8`
Sini$`Garantía` = 0
Sini$Monto  = Sini$`Estimado + aumento - disminución...9`
Sini$`Fecha Ocurrido` = Sini$`Fecha Ocurrido`
Sini$"...14" = 0
Sini$"...15" = 0
Sini$"...16" = 0
Sini$"...17" = 0
Sini$tipo_cambio
names(Sini)
Sini$`Monto pagado
Moneda original`
Sini$`Estimado + aumento - disminución...9` = Sini$
names(Siniestros)
kj = sort(unique(Sini$Producto))
Sini= Sini%>%filter(Producto %in% kj[c(1,2,6)])
z = sort(unique(Sini$`Estatus siniestro`))
Sini = Sini%>%filter(!(`Estatus siniestro` %in% z[c(1,2,3,6)]))
Sini$Monto_sin = ifelse(Sini$`Estatus siniestro` == "PAGADO", Sini$`TOTAL PAGADO MONEDA ORIGINAL`, Sini$`Ocurrido (Reservas)`)
Sini_1 = Sini%>%group_by(`No.de Siniestro`,Póliza)%>%summarise(Monto = sum(Monto_sin))




#XW = XC%>%left_join(Vigencias, by = c("Cobertura_D"="POL"))%>%distinct()

XC = expandir(XC,"")
library(readxl)
R09_RR4_SEP26_por_Ramo_v7_CNSF <- read_excel("D:/Proceso_Validador_RR4/INSUMOS/SEPTIEMBRE_2026/R09 RR4_SEP26 por Ramo_v7_CNSF.xlsx", 
                                             sheet = "Ramo05")

setdiff(R09_RR4_SEP26_por_Ramo_v7_CNSF$poliza, Vigor$poliza)
Vigor%>%select(Plantilla_encabezado$Encabezado[1:33])
names(Vigor) <- Plantilla_encabezado

# Reordenar según la plantilla
Vigor <- Vigor[, Plantilla_encabezado, drop = FALSE]
Agrupacion()