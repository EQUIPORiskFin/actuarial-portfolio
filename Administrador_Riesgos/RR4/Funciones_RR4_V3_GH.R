library(dplyr)
library(tidyr)
library(stringr)
library(readxl)
#Parametros
#x data frame con el RR4 a agrupar
#v vector de cadenas con nombres de las columnas del RR4

RR4_GH = function(x){
  Resumen <- x %>%
    group_by(
      Año,
      `Ramo o Subramo`,
      `Tipo de Vehículo`,
      `Tipo de Registro`,
      Cobertura_cnsf,
      Moneda,
      `Cve Esq 1`,
      `Cve Esq 2`,
      `Cve Esq 3`,
      DRPajustada,
      DPajustada,
      Suma_LMR
    ) %>%
    summarise(
      Reg = paste0(Reg, collapse = "|"),
      inicio_vig=first(inicio_vig),
      Fin_vig =first(Fin_vig),
      Cobertura_D = paste0(poliza, collapse = "|"),
      Consecutivo = paste0(consecutivo, collapse = "|"),
      Suma_aseg      = sum(Asegurados, na.rm = TRUE),
      Sum_PEAn      = sum(Suma_PEA, na.rm = TRUE),
      #Suma_LMR        = sum(Suma_LMR, na.rm = TRUE),
      Cont_asegxcert = n(),
      .groups = "drop"
    ) %>%
    select(
      Año,
      Reg,
      Cobertura_D,
      Consecutivo,
      `Ramo o Subramo`,
      `Tipo de Vehículo`,
      `Tipo de Registro`,
      Cobertura_cnsf,
      Moneda,
      `Cve Esq 1`,
      `Cve Esq 2`,
      `Cve Esq 3`,
      Cont_asegxcert,
      Sum_PEAn,
      inicio_vig,
      Fin_vig,
      DRPajustada,
      Suma_LMR,
      DPajustada,
      Suma_aseg
    ) %>%
    arrange(Año) %>%
    mutate(
      Sum_PEAn   = round(Sum_PEAn, 2),
      DRPajustada = round(DRPajustada, 2),
      Suma_LMR     = round(Suma_LMR, 2),
      DPajustada  = round(DPajustada, 2)
    )
  x = Resumen
  x$Exposicion = mapply(function(fecha_ini, fecha_fin){return(dias_por_anio(fecha_ini, fecha_fin)[1])},fecha_ini=x$inicio_vig, fecha_fin = x$Fin_vig)
  x$Anio = mapply(function(fecha_ini, fecha_fin){return(dias_por_anio(fecha_ini, fecha_fin)[2])},fecha_ini=x$inicio_vig, fecha_fin = x$Fin_vig)
  #x=x%>%select(-`inicio_vig`,-Fin_vig)
  x = x%>%distinct()
  return(x)
}

Agrupacion_ACC = function(x){
  Resumen <- x %>%
    group_by(
      poliza,
      asegurado,
      consecutivo,
      Año,
      `Ramo o Subramo`,
      Edad,
      `Tipo de Registro`,
      Cobertura_cnsf,
      Moneda,
      `Cve Esq 1`,
      `Cve Esq 2`,
      `Cve Esq 3`,
      `Responsabilidad Ilimitada`
    ) %>%
    summarise(
      Asegurados = sum(`Núm Asegurados`, na.rm = TRUE),
      Asegurados_1  = paste0(`No. Asegurados`, collapse = "|"),
      Reg = paste0(idRegistro, collapse = "|"),
      inicio_vig=first(inicio_vig),
      Fin_vig =first(Fin_vig),
      Suma_PE     = sum(`Prima emitida`, na.rm = TRUE),
      Suma_PE_DRP = sum(`Prima emitida*DurRem`, na.rm = TRUE),
      Suma_LMR    = sum(LMR, na.rm = TRUE),
      Suma_PE_DP  = sum(`Prima emitida*DurProm`, na.rm = TRUE),
      Suma_PEA    = sum(`Prima Emitida Directa Anualizada`, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      DRPajustada = Suma_PE_DRP / Suma_PE,
      DPajustada  = Suma_PE_DP / Suma_PE,
      Rangos      = floor((Suma_LMR - 1) / 100000 + 1) * 100000,
      DRPajustada = round(DRPajustada, 2),
      DPajustada  = round(DPajustada, 2),
      Suma_PEA    = round(Suma_PEA, 2),
      Suma_LMR    = round(Suma_LMR, 2)
    )
  return(Resumen)
}

RR4_ACC = function(x){
Resumen <- x %>%
  group_by(
    Año,
    `Ramo o Subramo`,
    Edad,
    `Tipo de Registro`,
    Cobertura_cnsf,
    Moneda,
    `Cve Esq 1`,
    `Cve Esq 2`,
    `Cve Esq 3`,
    DRPajustada,
    Suma_LMR,
    DPajustada,
    `Responsabilidad Ilimitada`#,
    #inicio_vig,
    #Fin_vig
  ) %>%
  summarise(
    inicio_vig=first(inicio_vig),
    Fin_vig =first(Fin_vig),
    Reg = paste0(Reg, collapse = "|"),
    Cobertura_D = paste0(poliza, collapse = "|"),
    Consecutivo = paste0(consecutivo, collapse = "|"),
    Suma_aseg      = sum(Asegurados, na.rm = TRUE),
    Asegurados_1 = paste0(`Asegurados_1`, collapse = "|"),
    Suma_PEAn      = sum(Suma_PEA, na.rm = TRUE),
    Cont_asegxcert = n(),
    .groups = "drop"
  ) %>%
  arrange(Año) %>%
  mutate(
    Suma_PEAn   = round(Suma_PEAn, 2),
    DRPajustada = round(DRPajustada, 2),
    DPajustada  = round(DPajustada, 2),
    Suma_LMR    = round(Suma_LMR, 2)
  ) %>%
  select(
    Año,
    Reg,
    Cobertura_D,
    Consecutivo,
    `Ramo o Subramo`,
    Edad,
    `Tipo de Registro`,
    Cobertura_cnsf,
    Moneda,
    `Cve Esq 1`,
    `Cve Esq 2`,
    `Cve Esq 3`,
    Cont_asegxcert,
    Suma_PEAn,
    inicio_vig,
    Fin_vig,
    DRPajustada,
    Suma_LMR,
    DPajustada,
    `Responsabilidad Ilimitada`,
    Suma_aseg,
    Asegurados_1
  )
x = Resumen
x$Exposicion = mapply(function(fecha_ini, fecha_fin){return(dias_por_anio(fecha_ini, fecha_fin)[1])},fecha_ini=x$inicio_vig, fecha_fin = x$Fin_vig)
x$Anio = mapply(function(fecha_ini, fecha_fin){return(dias_por_anio(fecha_ini, fecha_fin)[2])},fecha_ini=x$inicio_vig, fecha_fin = x$Fin_vig)
#x=x%>%select(-`inicio_vig`,-Fin_vig)
x = x%>%distinct()
return(x)
}

Calcular_prima_period = function(x){
  Plantila_forma_pago <- read_excel("D:/Limites maximos de retencion/Plantila_forma_pago.xlsx")
  x$duracion <- 365 / pmin(
    as.numeric(x$F_FIN_POL  - x$F_INI_POL),
    as.numeric(x$F_FIN_CERT - x$F_INI_CERT),
    na.rm = TRUE
  )
  #x <- x %>% left_join(Plantila_forma_pago, by = c("F_PAGO" = "Periodicidad"))
  #x$Fpago =  x$Factor
  x$`Prima Emitida Directa Anualizada` = x$PT*x$duracion
  return(x)
}
dias_por_anio <- function(fecha_ini, fecha_fin){
  fecha_ini = as.POSIXct(fecha_ini, tz = "UTC")
  fecha_fin = as.POSIXct(fecha_fin, tz = "UTC")
  anios <- seq(
    as.integer(format(fecha_ini, "%Y")),
    as.integer(format(fecha_fin, "%Y"))
  )
  
  res <- data.frame(
    Anio = anios,
    Dias = NA_integer_
  )
  
  for(i in seq_along(anios)){
    ini_anio <- as.Date(paste0(anios[i], "-01-01"))
    ini_anio  = as.POSIXct(ini_anio, tz = "UTC")
    fin_anio <- as.Date(paste0(anios[i], "-12-31"))
    fin_anio  = as.POSIXct(fin_anio, tz = "UTC")
    
    ini_int <- max(fecha_ini, ini_anio)
    fin_int <- min(fecha_fin, fin_anio)
    
    res$Dias[i] <- as.numeric(fin_int - ini_int + 1)
  }
  
  res1 = paste(res$Dias, collapse = "|")
  res2 = paste(res$Anio, collapse = "|")
  return(c(res1,res2))
}

expandir = function(x,s1,s2){
  x <- x %>%
    separate_rows(all_of(s1), all_of(s2), sep = "\\|") 
  return(x)
}
#######################################Diferencias, ciertas variables más
##############################Duraciones completas
#####################Límites máximos de retención
##################################D.Técnicos
Agrupacion_LMR = function(x){
  Redondeado3 <- x %>%
    group_by(
      poliza,
      asegurado,
      consecutivo,
      Año,
      `Ramo o Subramo`,
      `Tipo de Vehículo`,
      `Tipo de Registro`,
      Cobertura_cnsf,
      Moneda,
      `Cve Esq 1`,
      `Cve Esq 2`,
      `Cve Esq 3`,
      inicio_vig,
      Fin_vig
    ) %>%
    summarise(
      Asegurados  = n(),
      Reg = paste0(idRegistro, collapse = "|"),
      Suma_PE     = sum(`Prima emitida`, na.rm = TRUE),
      Suma_PE_DRP = sum(`Prima emitida*DurRem`, na.rm = TRUE),
      Suma_LMR    = max(LMR, na.rm = TRUE),
      Suma_PE_DP  = sum(`Prima emitida*DurProm`, na.rm = TRUE),
      Suma_PEA    = sum(`Prima Emitida Directa Anualizada`, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      DRPajustada = Suma_PE_DRP / Suma_PE,
      DPajustada  = Suma_PE_DP / Suma_PE,
      Rangos      = floor((Suma_LMR - 1) / 100000 + 1) * 100000,
      DRPajustada = round(DRPajustada, 2),
      DPajustada  = round(DPajustada, 2),
      Suma_PEA    = round(Suma_PEA, 2),
      Suma_LMR    = round(Suma_LMR, 2)
    )
  return(Redondeado3)
}
RR4_LMR = function(x){
  x$Exposicion = mapply(function(fecha_ini, fecha_fin){return(dias_por_anio(fecha_ini, fecha_fin)[1])},fecha_ini=x$inicio_vig, fecha_fin = x$Fin_vig)
  x$Anio = mapply(function(fecha_ini, fecha_fin){return(dias_por_anio(fecha_ini, fecha_fin)[2])},fecha_ini=x$inicio_vig, fecha_fin = x$Fin_vig)
  Resumen <- x %>%
    group_by(
      Año,
      inicio_vig,
      Fin_vig,
      `Ramo o Subramo`,
      `Tipo de Vehículo`,
      `Tipo de Registro`,
      Cobertura_cnsf,
      Moneda,
      `Cve Esq 1`,
      `Cve Esq 2`,
      `Cve Esq 3`,
      DRPajustada,
      Suma_LMR,
      DPajustada,
      Exposicion,
      Anio
    ) %>%
    summarise(
      Reg = paste0(Reg, collapse = "|"),
      Cobertura_D = paste0(poliza, collapse = "|"),
      Consecutivo = paste0(consecutivo, collapse = "|"),
      Sum_aseg = sum(Asegurados, na.rm = TRUE),
      Sum_PEAn = sum(Suma_PEA, na.rm = TRUE),
      Sum_PE = sum(Suma_PE, na.rm = TRUE),
      Cont_asegxcert = n(),
      .groups = "drop"
    ) %>%
    arrange(Año) %>%
    mutate(
      Sum_PEAn = trunc(Sum_PEAn*100)/100,
      Sum_PE = trunc(Sum_PE*100)/100,
      DRPajustada = trunc(DRPajustada*100)/100,
      Suma_LMR = trunc(Suma_LMR*100)/100,
      DPajustada = trunc(DPajustada*100)/100
    ) %>%
    select(
      Año,
      Cobertura_D,
      Consecutivo,
      Reg,
      `Ramo o Subramo`,
      `Tipo de Vehículo`,
      `Tipo de Registro`,
      Cobertura_cnsf,
      Moneda,
      `Cve Esq 1`,
      `Cve Esq 2`,
      `Cve Esq 3`,
      Cont_asegxcert,
      Sum_PEAn,
      Sum_PE,
      inicio_vig,
      Fin_vig,
      DRPajustada,
      Suma_LMR,
      DPajustada,
      Sum_aseg,
      Exposicion,
      Anio
    )
  return(Resumen)
}

Preparar_VigorLMR = function(x,ramo=112){
  Vigor = x
  Plantilla<- read_excel("C:/Users/agarciadeleon/OneDrive - SPPIS/Escritorio/a/Plantilla_encabezado.xlsx")
  #Plantilla <- read_excel("D:/Limites maximos de retencion/Plantilla.xlsx")
  #ause  = Plantilla[which(Plantilla$Equivalencia == "CALCULAR"),1]
  #ause  = which(names(Vigor) %in% ause)
  for(i in seq_len(nrow(Plantilla))){
    names(Vigor)[names(Vigor) == as.character(Plantilla[i, 1])] <-  as.character(Plantilla[i, 2])
  }
  Vigor$Vigencia <- Vigor$Fin_vig -Vigor$inicio_vig
  Vigor$Prima_convertida <-Vigor$Prima_neta
  library(lubridate)
  Vigor$Año <-year(Vigor$inicio_vig)
  Vigor$`Cve Esq 1` <-0
  Vigor$`Cve Esq 2` <-0
  Vigor$`Cve Esq 3` <-0
  Vigor$`Núm Asegurados` <-0
  Vigor$`Prima Emitida Directa Anualizada` <- Vigor$Prima_neta*365/as.numeric(Vigor$Vigencia)
  #Vigor$`Duración Promedio` <- Vigor$Fin_vig -Vigor$inicio_vig
  ####################fecha de corte
  corte <- as.POSIXct("2026-09-30")
  #####revisión de fechas
  #class(Vigor$inicio_vig)
  #class(Vigor$Fin_vig)
  #######Duraciones
  Vigor$`Duración Promedio` <-
    as.numeric(
      difftime(
        Vigor$Fin_vig,
        Vigor$inicio_vig,
        units = "days"
      )
    )
  
  fecha_base <- as.POSIXct(
    pmax(
      as.numeric(Vigor$inicio_vig),
      as.numeric(corte)
    ),
    origin = "1970-01-01",
    tz = "UTC"
  )
  
  Vigor$`Duración Remanente Promedio` <-
    pmax(
      as.numeric(
        difftime(
          Vigor$Fin_vig,
          fecha_base,
          units = "days"
        )
      ),
      0
    )
  Vigor$`Tipo de poliza` <-0
  Vigor$DurProm <- Vigor$`Duración Promedio` 
  Vigor$DurRem <-Vigor$`Duración Remanente Promedio`
  Vigor$`Dif. DurProm` <-0
  Vigor$`Dif. DurRem` <-0
  Vigor$`PEDanualizada*DurProm` <-Vigor$Prima_neta*Vigor$`Duración Promedio`
  ######################La prima emitida es anual
  Vigor$`Prima emitida` <-Vigor$Prima_neta
  Vigor$`Prima emitida*DurProm` <-Vigor$`Prima emitida`*Vigor$`Duración Promedio`
  Vigor$`PEDanualizada*DurRem` <-Vigor$`Prima emitida`*Vigor$`Duración Remanente Promedio`
  Vigor$`Prima emitida*DurRem` <-Vigor$`Prima emitida`*Vigor$`Duración Remanente Promedio`
  Vigor$LMR = Vigor$Suma_asegurada
  #############################################
  # Renombrar
  Vigor$`Tipo de Vehículo` = 0
  Vigor$`Tipo de Registro` = 0
  Vigor$`Cobertura_cnsf` = 0
  #Vigor1 = Vigor%>%filter(inicio_vig<=corte & corte<=Fin_vig & corte>=Fecha_emisión) 
  #Vigor1 = Vigor1%>%filter(F_INI_ENDS<=corte & corte<=F_FIN_ENDS & corte>=Fecha_emisión) 
  #Vigor1 = Vigor1%>%filter(Vigor1$F_CAN_POL>corte|is.na(Vigor1$F_CAN_POL))
  Vigor1 = Vigor%>%filter(inicio_vig<=corte & Fecha_emisión<=corte)
  unique(Vigor1$EST_POL)
  ####################################################################3
  ####################################################################
  ##############Base a utilizar
  
  DT = Vigor1%>%filter(Vigor1$`Ramo o Subramo` == ramo)
  
  library(dplyr)
  agrupa <- c(
    "poliza",
    "consecutivo",
    "Cobertura",
    "Moneda",
    "Registro"
  )
  sum_cols <- c(
    "Prima_neta",
    "PR",
    "Prima emitida",
    "Prima Emitida Directa Anualizada"
  )
  
  first_cols <- c(
    "GADM",
    "GADQ",
    "MU",
    "OG",
    "OGF",
    "GREA",
    "LMR"
  )
  keep_cols <- c(
    "idRegistro","F_CORTE","NIVEL_EXP","RMO_ACT","Ramo o Subramo",
    "CVE_PROD","NOM_PROD","OF_EXP","PLAN","TC",
    "asegurado","F_PAGO","Fecha_emisión","DurProm","DurRem",
    "inicio_vig","Fin_vig","F_CAN_CERT","numEndoso",
    "CONS_END","F_INI_ENDS","F_FIN_ENDS", 
    "EST_CER","SIN","F_VENTA","ENTIDAD","T_DOC","Año","Tipo de Vehículo","Tipo de Registro","Cve Esq 1",
    "Cve Esq 2","Cve Esq 3","Prima emitida*DurRem","Prima emitida*DurProm","Prima Emitida Directa Anualizada","Cobertura_cnsf",
    "EST_POL"
  )
  DT <- DT %>%
    group_by(
      across(all_of(agrupa))
    ) %>%
    summarise(
      across(all_of(sum_cols), ~sum(.x, na.rm = TRUE)),
      across(all_of(first_cols), first),
      across(all_of(setdiff(keep_cols, first_cols)), first),
      .groups = "drop"
    )
  names(DT)
  ##########################SOLO RAMO 33
  if(ramo=="033"){
    Vigor$NOM_ASEG = x$NOM_ASEG
    Vigor1 = Vigor%>%filter(inicio_vig<=corte & Fecha_emisión<=corte)
    unique(Vigor1$EST_POL)
    DT = Vigor1%>%filter(Vigor1$`Ramo o Subramo` == ramo)
    library(dplyr)
    agrupa <- c(
      "poliza",
      "consecutivo",
      "Cobertura",
      "Moneda",
      "Registro",
      "NOM_ASEG"
    )
    sum_cols <- c(
      "Prima_neta",
      "PR",
      "Prima emitida",
      "Prima Emitida Directa Anualizada"
    )
    
    first_cols <- c(
      "GADM",
      "GADQ",
      "MU",
      "OG",
      "OGF",
      "GREA",
      "LMR"
    )
    keep_cols <- c(
      "idRegistro","F_CORTE","NIVEL_EXP","RMO_ACT","Ramo o Subramo",
      "CVE_PROD","NOM_PROD","OF_EXP","PLAN","TC",
      "asegurado","F_PAGO","Fecha_emisión","DurProm","DurRem",
      "inicio_vig","Fin_vig","F_CAN_CERT","numEndoso",
      "CONS_END","F_INI_ENDS","F_FIN_ENDS", 
      "EST_CER","SIN","F_VENTA","ENTIDAD","T_DOC","Año","Tipo de Vehículo","Tipo de Registro","Cve Esq 1",
      "Cve Esq 2","Cve Esq 3","Prima emitida*DurRem","Prima emitida*DurProm","Prima Emitida Directa Anualizada","Cobertura_cnsf",
      "EST_POL"
    )
    DT <- DT %>%
      group_by(
        across(all_of(agrupa))
      ) %>%
      summarise(
        across(all_of(sum_cols), ~sum(.x, na.rm = TRUE)),
        across(all_of(first_cols), first),
        across(all_of(setdiff(keep_cols, first_cols)), first),
        .groups = "drop"
      )
  }
  ###############################################
  #####################################
  #DT$DurProm <- DT$`Duración Promedio` 
  #DT$DurRem <-DT$`Duración Remanente Promedio`
  #####Se esta calculando no sobre un año
  ####sino sobre todo el periodo
  ####debe calcularse la duracion promedio sobre prima total, no anual como en RR4
  DT$`PEDanualizada*DurProm` <-DT$`Prima emitida`*DT$DurProm
  DT$`Prima emitida*DurProm` <-DT$`Prima emitida`*DT$DurProm
  DT$`PEDanualizada*DurRem` <-DT$`Prima emitida`*DT$DurRem 
  DT$`Prima emitida*DurRem` <-DT$`Prima emitida`*DT$DurRem 
  return(DT)
}
###################################Accidentes
Polizas_VigorLMR = function(x,ramo=112){
  Vigor = x
  Plantilla_encabezado <- read_excel("D:/Proceso_Validador_RR4/Plantillas/Plantilla_encabezado.xlsx")
  Plantilla <- read_excel("D:/Limites maximos de retencion/Plantilla.xlsx")
  #ause  = Plantilla[which(Plantilla$Equivalencia == "CALCULAR"),1]
  #ause  = which(names(Vigor) %in% ause)
  for(i in seq_len(nrow(Plantilla))){
    names(Vigor)[names(Vigor) == as.character(Plantilla[i, 2])] <-  as.character(Plantilla[i, 1])
  }
  Vigor$Vigencia <- Vigor$Fin_vig -Vigor$inicio_vig
  Vigor$Prima_convertida <-Vigor$Prima_neta
  library(lubridate)
  Vigor$Año <-year(Vigor$inicio_vig)
  Vigor$`Cve Esq 1` <-0
  Vigor$`Cve Esq 2` <-0
  Vigor$`Cve Esq 3` <-0
  Vigor$`Núm Asegurados` <-0
  Vigor$`Prima Emitida Directa Anualizada` <- Vigor$Prima_neta*365/as.numeric(Vigor$Vigencia)
  #Vigor$`Duración Promedio` <- Vigor$Fin_vig -Vigor$inicio_vig
  ####################fecha de corte
  corte <- as.POSIXct("2026-09-30")
  #####revisión de fechas
  #class(Vigor$inicio_vig)
  #class(Vigor$Fin_vig)
  #######Duraciones
  Vigor$`Duración Promedio` <-
    as.numeric(
      difftime(
        Vigor$Fin_vig,
        Vigor$inicio_vig,
        units = "days"
      )
    )
  
  fecha_base <- as.POSIXct(
    pmax(
      as.numeric(Vigor$inicio_vig),
      as.numeric(corte)
    ),
    origin = "1970-01-01",
    tz = "UTC"
  )
  
  Vigor$`Duración Remanente Promedio` <-
    pmax(
      as.numeric(
        difftime(
          Vigor$Fin_vig,
          fecha_base,
          units = "days"
        )
      ),
      0
    )
  Vigor$`Tipo de poliza` <-0
  Vigor$DurProm <- Vigor$`Duración Promedio` 
  Vigor$DurRem <-Vigor$`Duración Remanente Promedio`
  Vigor$`Dif. DurProm` <-0
  Vigor$`Dif. DurRem` <-0
  Vigor$`PEDanualizada*DurProm` <-Vigor$Prima_neta*Vigor$`Duración Promedio`
  ######################La prima emitida es anual
  Vigor$`Prima emitida` <-Vigor$Prima_neta
  Vigor$`Prima emitida*DurProm` <-Vigor$`Prima emitida`*Vigor$`Duración Promedio`
  Vigor$`PEDanualizada*DurRem` <-Vigor$`Prima emitida`*Vigor$`Duración Remanente Promedio`
  Vigor$`Prima emitida*DurRem` <-Vigor$`Prima emitida`*Vigor$`Duración Remanente Promedio`
  Vigor$LMR = Vigor$Suma_asegurada
  #############################################
  # Renombrar
  Vigor$`Tipo de Vehículo` = 0
  Vigor$`Tipo de Registro` = 0
  Vigor$`Cobertura_cnsf` = 0
  Vigor1 = Vigor%>%filter(inicio_vig<=corte & corte<=Fin_vig & corte>=Fecha_emisión) 
  Vigor1 = Vigor1%>%filter(F_INI_ENDS<=corte & corte<=F_FIN_ENDS & corte>=Fecha_emisión) 
  Vigor1 = Vigor1%>%filter(Vigor1$F_CAN_POL>corte|is.na(Vigor1$F_CAN_POL))
  #Vigor1 = Vigor%>%filter(inicio_vig<=corte & Fecha_emisión<=corte)
  unique(Vigor1$EST_POL)
  ####################################################################3
  ####################################################################
  ##############Base a utilizar
  DT = Vigor1%>%filter(Vigor1$`Ramo o Subramo` == ramo)
  
  library(dplyr)
  agrupa <- c(
    "poliza",
    "consecutivo",
    "Cobertura",
    "Moneda",
    "Registro"
  )
  sum_cols <- c(
    "Prima_neta",
    "PR",
    "Prima emitida",
    "Prima Emitida Directa Anualizada"
  )
  
  first_cols <- c(
    "GADM",
    "GADQ",
    "MU",
    "OG",
    "OGF",
    "GREA",
    "LMR"
  )
  keep_cols <- c(
    "idRegistro","F_CORTE","NIVEL_EXP","RMO_ACT","Ramo o Subramo",
    "CVE_PROD","NOM_PROD","OF_EXP","PLAN","TC",
    "asegurado","F_PAGO","Fecha_emisión","DurProm","DurRem",
    "inicio_vig","Fin_vig","F_CAN_CERT","numEndoso",
    "CONS_END","F_INI_ENDS","F_FIN_ENDS", 
    "EST_CER","SIN","F_VENTA","ENTIDAD","T_DOC","Año","Tipo de Vehículo","Tipo de Registro","Cve Esq 1",
    "Cve Esq 2","Cve Esq 3","Prima emitida*DurRem","Prima emitida*DurProm","Prima Emitida Directa Anualizada","Cobertura_cnsf",
    "EST_POL"
  )
  DT <- DT %>%
    group_by(
      across(all_of(agrupa))
    ) %>%
    summarise(
      across(all_of(sum_cols), ~sum(.x, na.rm = TRUE)),
      across(all_of(first_cols), first),
      across(all_of(setdiff(keep_cols, first_cols)), first),
      .groups = "drop"
    )
  #DT$DurProm <- DT$`Duración Promedio` 
  #DT$DurRem <-DT$`Duración Remanente Promedio`
  #####Se esta calculando no sobre un año
  ####sino sobre todo el periodo
  ####debe calcularse la duracion promedio sobre prima total, no anual como en RR4
  DT$`PEDanualizada*DurProm` <-DT$`Prima emitida`*DT$DurProm
  DT$`Prima emitida*DurProm` <-DT$`Prima emitida`*DT$DurProm
  DT$`PEDanualizada*DurRem` <-DT$`Prima emitida`*DT$DurRem 
  DT$`Prima emitida*DurRem` <-DT$`Prima emitida`*DT$DurRem 
  return(DT)
}
RR4_LMR_ACC = function(x){
  x$Exposicion = mapply(function(fecha_ini, fecha_fin){return(dias_por_anio(fecha_ini, fecha_fin)[1])},fecha_ini=x$inicio_vig, fecha_fin = x$Fin_vig)
  x$Anio = mapply(function(fecha_ini, fecha_fin){return(dias_por_anio(fecha_ini, fecha_fin)[2])},fecha_ini=x$inicio_vig, fecha_fin = x$Fin_vig)
  Resumen <- x %>%
    group_by(
      Año,
      inicio_vig,
      Fin_vig,
      `Ramo o Subramo`,
      `Tipo de Registro`,
      Cobertura_cnsf,
      Moneda,
      `Cve Esq 1`,
      `Cve Esq 2`,
      `Cve Esq 3`,
      DRPajustada,
      Suma_LMR,
      DPajustada,
      Exposicion,
      Anio
    ) %>%
    summarise(
      Reg = paste0(Reg, collapse = "|"),
      Cobertura_D = paste0(poliza, collapse = "|"),
      Consecutivo = paste0(Cobertura, collapse = "|"),
      Sum_aseg = sum(Asegurados, na.rm = TRUE),
      Sum_PEAn = sum(Suma_PEA, na.rm = TRUE),
      Sum_PE = sum(Suma_PE, na.rm = TRUE),
      Cont_asegxcert = n(),
      .groups = "drop"
    ) %>%
    arrange(Año) %>%
    mutate(
      Sum_PEAn = trunc(Sum_PEAn*100)/100,
      Sum_PE = trunc(Sum_PE*100)/100,
      DRPajustada = trunc(DRPajustada*100)/100,
      Suma_LMR = trunc(Suma_LMR*100)/100,
      DPajustada = trunc(DPajustada*100)/100
    ) %>%
    select(
      Año,
      Cobertura_D,
      Consecutivo,
      Reg,
      `Ramo o Subramo`,
      `Tipo de Registro`,
      Cobertura_cnsf,
      Moneda,
      `Cve Esq 1`,
      `Cve Esq 2`,
      `Cve Esq 3`,
      Cont_asegxcert,
      Sum_PEAn,
      Sum_PE,
      inicio_vig,
      Fin_vig,
      DRPajustada,
      Suma_LMR,
      DPajustada,
      Sum_aseg,
      Exposicion,
      Anio
    )
  return(Resumen)
}
Agrupacion_LMR_ACC = function(x){
  Redondeado3 <- x %>%
    group_by(
      poliza,
      asegurado,
      Cobertura,
      Año,
      `Ramo o Subramo`,
      `Tipo de Registro`,
      Cobertura_cnsf,
      Moneda,
      `Cve Esq 1`,
      `Cve Esq 2`,
      `Cve Esq 3`,
      inicio_vig,
      Fin_vig
    ) %>%
    summarise(
      Asegurados  =n_distinct(NOM_ASEG, na.rm = TRUE),
      Reg = paste0(idRegistro, collapse = "|"),
      Suma_PE     = sum(`Prima emitida`, na.rm = TRUE),
      Suma_PE_DRP = sum(`Prima emitida*DurRem`, na.rm = TRUE),
      Suma_LMR    = max(LMR, na.rm = TRUE),
      Suma_PE_DP  = sum(`Prima emitida*DurProm`, na.rm = TRUE),
      Suma_PEA    = sum(`Prima Emitida Directa Anualizada`, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      DRPajustada = Suma_PE_DRP / Suma_PE,
      DPajustada  = Suma_PE_DP / Suma_PE,
      Rangos      = floor((Suma_LMR - 1) / 100000 + 1) * 100000,
      DRPajustada = round(DRPajustada, 2),
      DPajustada  = round(DPajustada, 2),
      Suma_PEA    = round(Suma_PEA, 2),
      Suma_LMR    = round(Suma_LMR, 2)
    )
  return(Redondeado3)
}
