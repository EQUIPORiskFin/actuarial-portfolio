#####Este Script contiene modificaciones
###Segun la entrega del mes de diciembre, 
###Emisión entregó una base, después entregó
##otra
###La base tiene una estructura diferente totalmente
##################################D.Técnicos
###La fecha indica el peridod en que cambió la metodología
Duracion_corregida_NOVIEMBRE_2026 = function(DT){
  DT$dias_DP = mapply(function(x,y,z){DIAS_ANIO_NOV_2026(x,y,z)[[1]]},x = DT$inicio_vig, y= DT$Fin_vig, z = DT$Fecha_cierre)
  DT$Periodo_DP = mapply(function(x,y,z){DIAS_ANIO_NOV_2026(x,y,z)[[2]]},x = DT$inicio_vig, y= DT$Fin_vig, z = DT$Fecha_cierre)
  #DT$dias_DR = mapply(function(x,y,z){dias_por_anio_1(x,y,z)[[1]]},x = DT$Fecha_cierre, y= DT$Fin_vig, z = DT$Fecha_cierre)
  DT$DuracionP = mapply(function(x,y,z){DIAS_ANIO_NOV_2026(x,y,z)[[3]]},x = DT$inicio_vig, y= DT$Fin_vig, z = DT$Fecha_cierre)
  return(DT)
}
ordenar_campo <- function(x) {
  sapply(strsplit(as.character(x), "|", fixed = TRUE), function(v) {
    paste(sort(as.numeric(v)), collapse = "|")
  })
}

DIAS_ANIO_NOV_2026 = function(fecha_ini, fecha_fin, corte) {
  
  fecha_ini <- as.Date(fecha_ini)
  fecha_fin <- as.Date(fecha_fin)
  corte <- as.Date(corte)
  
  if (anyNA(c(fecha_ini, fecha_fin, corte)) ||
      fecha_fin < fecha_ini) {
    stop("Fechas inválidas")
  }
  
  n <- 0:(lubridate::year(fecha_fin) -
            lubridate::year(fecha_ini) + 1L)
  
  # Aniversarios calculados desde la fecha original
  inicios <- lubridate::`%m+%`(
    fecha_ini,
    lubridate::years(n)
  )
  
  # Evitar fechas repetidas y ordenar
  inicios <- sort(unique(inicios[inicios <= fecha_fin]))
  
  # Cada periodo termina antes del siguiente aniversario
  fines <- c(
    inicios[-1L] - 1L,
    fecha_fin
  )
  
  # Conteo sin considerar ultimo periodo 
  dias <- as.integer(fines - inicios) + 1L
  
  # Ajustar únicamente el último periodo cuando sea parcial
  ultimo <- length(dias)
  
  if (ultimo > 0L &&
      !dias[ultimo] %in% c(365L, 366L)) {
    
    dias[ultimo] <- max(0L, dias[ultimo] - 1L)
  }
  # Identificar periodo correspondiente al corte
  indice <- which(
    corte >= inicios & corte <= fines
  )
  
  dias_corte <- if (length(indice) == 1L) {
    dias[indice]
  } else {
    NA_integer_
  }
  
  list(
    Periodo = paste(seq_along(inicios), collapse = "|"),
    dias_DP = paste(dias, collapse = "|"),
    dias_corte = dias_corte
  )
}

library(lubridate)
Agrupacion_NOVIEMBRE_2026 = function(x){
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
      `Cve Esq 3`,
      `Identificador T_CON_REAS`
    ) %>%
    summarise(
      #Anio = paste0(Anio,collapse = "|"),
      #Exposicion = paste0(Exposicion,collapse ="|"),
      inicio_vig=first(inicio_vig),
      Fin_vig =first(Fin_vig),
      Asegurados  = sum(`Núm Asegurados`,na.rm = TRUE),
      Reg = paste0(idRegistro, collapse = "|"),
      Suma_PE     = sum(`Prima emitida`, na.rm = TRUE),
      Suma_PE_DRP = sum(`Prima emitida*DurRem`, na.rm = TRUE),
      Suma_LMR    = sum(LMR, na.rm = TRUE),
      Suma_LMR    = case_when(
        first(`Identificador T_CON_REAS`) == 0 ~ sum(LMR, na.rm = TRUE),
        first(`Identificador T_CON_REAS`) == 1 ~ max(LMR, na.rm = TRUE),
        TRUE ~ NA_real_
      ),
      Max_LMR = max(LMR, na.rm = TRUE),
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
      Suma_LMR    = round(Suma_LMR, 2),
      Max_LMR = round(Max_LMR, 2)
    )
  return(Redondeado3)
}

Preparacion_RR4_NOVIEMBRE_2026 = function(x,corte,mi = TRUE){
  Vigor = x
  # años completos transcurridos desde el inicio hasta el corte
  Inicio <- as.Date(Vigor$inicio_vig)
  Fin    <- as.Date(Vigor$Fin_vig)
  Corte  <- as.Date(corte)
  # Fecha de referencia dentro de la vigencia
  Referencia <- pmax(
    Inicio,
    pmin(Corte, Fin - days(1))
  )
  
  # Años transcurridos hacia atrás desde el vencimiento
  n_anios <- floor(
    time_length(
      interval(Referencia, Fin),
      "year"
    )
  )
  
  # Fin del periodo anual correspondiente
  Fin_Anio_Vigencia <- Fin %m-% years(n_anios)
  
  # Inicio del periodo anual correspondiente
  Inicio_Anio_Vigencia <- pmax(
    Fin %m-% years(n_anios + 1),
    Inicio
  )
  
  # Duración del periodo
  x$DurProm <- x$DuracionP
  # Duración remanente desde el corte
  x$DurRem <- x$DuracionR
  x$`Dif. DurProm` = x$`Duración Promedio`-x$DurProm
  x$`Dif. DurRem` = x$`Duración Remanente Promedio`-x$DurRem
  ####El cambio queda en prima emitida
  ###Antes x$`Prima emitida` =x$Prima_convertida
  ###Ahora
  x$`Prima emitida` =x$`Prima Emitida Directa Anualizada`
  x$`Prima emitida` = x$`Prima emitida`*x$DuracionP
  x$`Prima emitida` = x$`Prima emitida`/365
  x$`Prima emitida` = sapply(x$`Prima emitida`,function(y){abs(y)}) 
  if(mi == TRUE){
    x$`PEDanualizada*DurProm` = x$`Prima Emitida Directa Anualizada`*x$DurProm
    x$`Prima emitida*DurProm` = x$`Prima emitida`*x$DurProm
    x$`PEDanualizada*DurRem` = x$`Prima Emitida Directa Anualizada`*x$DurRem
    x$`Prima emitida*DurRem` = x$`Prima emitida`*x$DurRem
  }else{
    x$`PEDanualizada*DurProm` = x$`Prima Emitida Directa Anualizada`*x$`Duración Promedio`
    x$`Prima emitida*DurProm` = x$`Prima emitida`*x$`Duración Promedio`
    x$`PEDanualizada*DurRem` = x$`Prima Emitida Directa Anualizada`*x$`Duración Remanente Promedio`
    x$`Prima emitida*DurRem` = x$`Prima emitida`*x$`Duración Remanente Promedio`
  }
  return(x)
}

RR4_NOVIEMBRE_2026 = function(x){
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
      LMR_FINAL,
      DPajustada,
      #inicio_vig,
      #Fin_vig
    ) %>%
    summarise(
      inicio_vig = first(inicio_vig),
      Fin_vig = first(Fin_vig),
      #Exposicion  =paste0(Exposicion,collapse = "|"),
      #Anio  =paste0(Anio, collapse = "|"),
      Reg = paste0(Reg, collapse = "|"),
      Cobertura_D = paste0(poliza, collapse = "|"),
      Consecutivo = paste0(consecutivo, collapse = "|"),
      Sum_aseg = sum(Asegurados, na.rm = TRUE),
      Sum_PEAn = sum(Suma_PEA, na.rm = TRUE),
      Sum_PE = sum(Suma_PE, na.rm = TRUE),
      Cont_asegxcert = n(),
      NumIdsOrigen = stringr::str_count(Reg, fixed("|")) + 1,
      .groups = "drop"
    ) %>%
    arrange(Año) %>%
    mutate(
      Sum_PEAn = trunc(Sum_PEAn*100)/100,
      Sum_PE = trunc(Sum_PE*100)/100,
      DRPajustada = trunc(DRPajustada*100)/100,
      Suma_LMR = trunc(LMR_FINAL*100)/100,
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
      NumIdsOrigen
    )
  x = Resumen
  x$Exposicion = mapply(function(fecha_ini, fecha_fin){return(dias_por_anio(fecha_ini, fecha_fin)[1])},fecha_ini=x$inicio_vig, fecha_fin = x$Fin_vig)
  x$Anio = mapply(function(fecha_ini, fecha_fin){return(dias_por_anio(fecha_ini, fecha_fin)[2])},fecha_ini=x$inicio_vig, fecha_fin = x$Fin_vig)
  #x=x%>%select(-`inicio_vig`,-Fin_vig)
  x = x%>%distinct()
  return(x)
}