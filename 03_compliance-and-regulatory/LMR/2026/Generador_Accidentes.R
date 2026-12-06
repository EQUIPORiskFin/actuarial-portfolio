#####Código para preparación de los datos
#Author Act. Alejandro Alberto García de León Jiménez
####
####2022–2025
###Fuente Vigor usado en cálculo de reservas(accidentes personales) RR3. Auditoría actuarial
source("C:/Users/agarciadeleon/OneDrive - SPPIS/Escritorio/a/Funciones_RR4_V3_GH.R")
library(readxl)
#####Ubicacion_archivo
#Vigor = read_excel("C:/Users/agarciadeleon/OneDrive - SPPIS/Escritorio/a/20260930_valuacion_reservas.xlsm", 
#sheet = "Base_res",skip = 1)
Accidentes <- read_excel("C:/Users/agarciadeleon/OneDrive - SPPIS/Ensayo/R09 RR4_SEP26 por Ramo_v7_CNSF 1.xlsx", 
                         sheet = "Ramo22") 
corte <- as.POSIXct("2026-09-30")
###########Preparación de los datos agrupación RR4
##################################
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

