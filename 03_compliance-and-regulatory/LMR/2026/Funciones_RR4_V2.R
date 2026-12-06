##################################D.Técnicos
Agrupacion = function(x){
   Redondeado3 <- x %>%
    group_by(
      Año,
      poliza,
      asegurado,
      consecutivo,
      `Ramo o Subramo`,
      `Tipo de Vehículo`,
      `Tipo de Registro`,
      Cobertura_cnsf,
      Moneda,
      `Cve Esq 1`,
      `Cve Esq 2`,
      `Cve Esq 3`
    ) %>%
    summarise(
      #Anio = paste0(Anio,collapse = "|"),
      #Exposicion = paste0(Exposicion,collapse ="|"),
      inicio_vig=first(inicio_vig),
      Fin_vig =first(Fin_vig),
      Asegurados  = n(),
      Reg = paste0(idRegistro, collapse = "|"),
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
  return(Redondeado3)
}
RR4 = function(x){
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
      Suma_LMR,
      DPajustada,
      inicio_vig,
      Fin_vig
    ) %>%
    summarise(
      #Exposicion  =paste0(Exposicion,collapse = "|"),
      #Anio  =paste0(Anio, collapse = "|"),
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
      Sum_aseg
      )
    x = Resumen
    x$Exposicion = mapply(function(fecha_ini, fecha_fin){return(dias_por_anio(fecha_ini, fecha_fin)[1])},fecha_ini=x$inicio_vig, fecha_fin = x$Fin_vig)
    x$Anio = mapply(function(fecha_ini, fecha_fin){return(dias_por_anio(fecha_ini, fecha_fin)[2])},fecha_ini=x$inicio_vig, fecha_fin = x$Fin_vig)
   #x=x%>%select(-`inicio_vig`,-Fin_vig)
   x = x%>%distinct()
    return(x)
}
Preparar_Vigor = function(x,ramo=112){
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
  library(lubridate)
  
  # corte es una única fecha
  corte <- as.Date("2026-09-30")
  
  # años completos transcurridos desde el inicio hasta el corte
  n_anios <- floor(
    time_length(
      interval(Vigor$inicio_vig, corte),
      "year"
    )
  )
  
  # inicio del año de vigencia que contiene al corte
  Inicio_Anio_Vigencia <- Vigor$inicio_vig %m+% years(n_anios)
  
  # fin del año de vigencia que contiene al corte
  Fin_Anio_Vigencia <- pmin(
    Vigor$inicio_vig %m+% years(n_anios + 1),
    Vigor$Fin_vig
  )
  
  # duración del tramo anual
  Vigor$`Duración Promedio` <-
    as.numeric(
      difftime(
        Vigor$Fin_vig,
        Vigor$inicio_vig,
        units = "days"
      )
    )
  
  
  # duración remanente desde el corte
  Vigor$`Duración Remanente Promedio` <-
    pmax(
      as.numeric(
        difftime(
          Fin_Anio_Vigencia,
          corte,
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

