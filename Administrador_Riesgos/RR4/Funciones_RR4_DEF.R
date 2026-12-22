##################################D.Técnicos
library(lubridate)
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
      `Cve Esq 3`,
      `Tipo reas`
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
      `SA MAX` = max(`SA_MAX`, na.rm = TRUE),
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
      `SA MAX` = round(`SA MAX`, 2)
      #Max_LMR = round(Max_LMR, 2)
    )
  return(Redondeado3)
}
######################Función tipo de cambio
Tipo_cambio = function(x,tipo){
  x$`SA MAX` =  ifelse(x$Moneda =="20",tipo*x$`SA MAX`,x$`SA MAX`)
  x$`LMR_FINAL` = ifelse(x$`Tipo reas` == "Facultativo",x$`SA MAX`,x$Suma_LMR)
  #x$`LMR_FINAL` = x$Suma_LMR
  return(x)
}
#############Función RR4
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
      Sum_aseg
      )
    x = Resumen
    x$Exposicion = mapply(function(fecha_ini, fecha_fin){return(dias_por_anio(fecha_ini, fecha_fin)[1])},fecha_ini=x$inicio_vig, fecha_fin = x$Fin_vig)
    x$Anio = mapply(function(fecha_ini, fecha_fin){return(dias_por_anio(fecha_ini, fecha_fin)[2])},fecha_ini=x$inicio_vig, fecha_fin = x$Fin_vig)
   #x=x%>%select(-`inicio_vig`,-Fin_vig)
   x = x%>%distinct()
    return(x)
}
#####Función para generar insumo final con las columnas para RR4
Generar_RR4 = function(x,Columnas){
  #Resultado <- Datos %>%
   # select(all_of(Columnas)) %>%
    #unite("Identificador", everything(), sep = "|")
  ####Se necesita quitar notación científica y dejar dos decimales
  ##truncamiento, no redondeo
  ###Si fuera entero sin decimales
  Resultado <- x %>%
    select(all_of(Columnas)) %>%
    mutate(
      across(
        where(is.numeric),
        ~ ifelse(
          .x == trunc(.x),
          formatC(.x, format = "f", digits = 0),
          formatC(trunc(.x * 100) / 100,
                  format = "f", digits = 2)
        )
      )
    ) %>%
    mutate(
      Concatenado = do.call(
        paste,
        c(across(all_of(Columnas)), sep = "|")
      )
    )
  
  return(Resultado)
  
}
####Función para preparar duración
Validar_duracion = function(DT,corte){
  DT$Vigencia = DT$Fin_vig - DT$inicio_vig
  DT$Multi = ifelse(DT$Vigencia>366,1,0)
  cierres <- seq.Date(
    from = corte,
    to = as.Date(corte) - years(4),
    by = "-1 year"
  )
  anios  =year(cierres)
  diccionario <- setNames(
    as.character(seq_len(5)),
    as.character(anios))
  DT$Pasa = sapply(DT$Año,function(x){as.numeric(diccionario[as.character(x)])})
  DT$Pasa = ifelse(DT$Fin_vig>=cierres[DT$Pasa]& DT$inicio_vig<=cierres[DT$Pasa],1,0)
  table(DT$Pasa)
  DT$Pasa1 = sapply(DT$Año,function(x){as.numeric(diccionario[as.character(x)])})
  DT$Fecha_cierre = cierres[DT$Pasa1]
  return(DT)
}
##############Parametros 
####inicio_vig, Fin_vig, Fecha_cierre
###return columnas DuracionP duración actual 
####return columna dias_DP los dias de cada periodo de duración
####return columna Periodo_DP cada periodo numerado desde inciio vigencia
Duracion = function(DT){
  DT$dias_DP = mapply(function(x,y,z){dias_por_anio_1(x,y,z)[[1]]},x = DT$inicio_vig, y= DT$Fin_vig, z = DT$Fecha_cierre)
  DT$Periodo_DP = mapply(function(x,y,z){dias_por_anio_1(x,y,z)[[2]]},x = DT$inicio_vig, y= DT$Fin_vig, z = DT$Fecha_cierre)
  #DT$dias_DR = mapply(function(x,y,z){dias_por_anio_1(x,y,z)[[1]]},x = DT$Fecha_cierre, y= DT$Fin_vig, z = DT$Fecha_cierre)
  DT$DuracionP = mapply(function(x,y,z){dias_por_anio_1(x,y,z)[[3]]},x = DT$inicio_vig, y= DT$Fin_vig, z = DT$Fecha_cierre)
return(DT)
}

Duracion_eficiente <- function(DT) {
  
  resultados <- Map(
    dias_por_anio_1_eficientes,
    DT$inicio_vig,
    DT$Fin_vig,
    DT$Fecha_cierre
  )
  
  DT$dias_DP <- vapply(
    resultados,
    `[[`,
    character(1),
    1
  )
  
  DT$Periodo_DP <- vapply(
    resultados,
    `[[`,
    character(1),
    2
  )
  
  DT$DuracionP <- vapply(
    resultados,
    `[[`,
    integer(1),
    3
  )
  
  return(DT)
}
#######################DURACION REMANENTE
Duracion_remanente = function(DT){
  DT$DuracionR = mapply(function(x,y,z){dias_hasta_fin_periodo(x, y, z)},x = DT$inicio_vig, y= DT$Fin_vig, z = DT$Fecha_cierre)
return(DT)
}
dias_hasta_fin_periodo_eficientes <- function(inicio, fin, fecha_cierre) {
  
  inicio <- as.Date(inicio)
  fin <- as.Date(fin)
  fecha_cierre <- as.Date(fecha_cierre)
  
  resultado <- integer(length(inicio))
  
  valido <- !is.na(inicio) & !is.na(fin) &
    !is.na(fecha_cierre) &
    fecha_cierre >= inicio &
    fecha_cierre < fin
  
  if (!any(valido)) return(resultado)
  
  i <- inicio[valido]
  f <- fin[valido]
  c <- fecha_cierre[valido]
  
  # Estimación de años completos
  n <- lubridate::year(c) - lubridate::year(i)
  
  # Inicio del periodo anual
  inicio_periodo <- i %m+% lubridate::years(n)
  
  # Ajustar cuando el aniversario supera el corte
  ajuste <- inicio_periodo > c
  
  n[ajuste] <- n[ajuste] - 1L
  
  # Final del periodo anual
  fin_periodo <- i %m+% lubridate::years(n + 1L)
  
  # Limitar por fin de vigencia
  fin_periodo <- pmin(fin_periodo, f)
  
  # Días remanentes
  resultado[valido] <- as.integer(fin_periodo - c)
  
  return(resultado)
}
#################################
Duracion_remanente_eficiente <- function(DT) {
  
  DT$DuracionR <- dias_hasta_fin_periodo_eficientes(
    DT$inicio_vig,
    DT$Fin_vig,
    DT$Fecha_cierre
  )
  
  return(DT)
}
##########################################
#############Función auxiliar para calcular duración
dias_por_anio_1 <- function(fecha_ini, fecha_fin, corte) {
  ###########Se convierten a fechas
  fecha_ini <- as.Date(fecha_ini)
  fecha_fin <- as.Date(fecha_fin)
  corte <- as.Date(corte)
#####Tratamiento NA's  
  if (anyNA(c(fecha_ini, fecha_fin, corte)) ||
      fecha_fin < fecha_ini) {
    stop("Fechas inválidas")
  }
  ####Secuencia de años
  n <- 0:(lubridate::year(fecha_fin) -
            lubridate::year(fecha_ini) + 1)
 #####Secuencia de aniversarios por póliza 
  aniversarios <- lubridate::`%m+%`(
    fecha_ini, lubridate::years(n)
  )
  #####secuencia d einciios de aniversarios
  inicios <- aniversarios[aniversarios <= fecha_fin]
  #####secuencia de fines de aniversario topados
  fines <- pmin(
    lubridate::`%m+%`(inicios, lubridate::years(1)) - 1,
    fecha_fin
  )
  ####data frame con periodo, inicios fines y dias
  res <- data.frame(
    Periodo = seq_along(inicios),
    Inicio = inicios,
    Fin = fines,
    Dias = as.integer(fines - inicios + 1)
  )
  
  # Periodo correspondiente al corte
  indice <- which(corte >= res$Inicio & corte <= res$Fin)
  ###################excepción si el corte queda fuera de la vigencia
  dias_corte <- if (length(indice) == 1) {
    res$Dias[indice]
  } else {
    NA_integer_
  }
  ####Valor a retornar
  return(list(
    Periodo = paste(res$Periodo, collapse = "|"),
    dias_DP = paste(res$Dias, collapse = "|"),
    dias_corte = dias_corte
  ))
}
dias_por_anio_1_eficientes <- function(fecha_ini, fecha_fin, corte) {
  
  fecha_ini <- as.Date(fecha_ini)
  fecha_fin <- as.Date(fecha_fin)
  corte <- as.Date(corte)
  
  if (anyNA(c(fecha_ini, fecha_fin, corte)) ||
      fecha_fin < fecha_ini) {
    stop("Fechas inválidas")
  }
  
  n <- 0:(lubridate::year(fecha_fin) -
            lubridate::year(fecha_ini) + 1L)
  
  inicios <- lubridate::`%m+%`(
    fecha_ini,
    lubridate::years(n)
  )
  
  inicios <- inicios[inicios <= fecha_fin]
  
  fines <- pmin(
    lubridate::`%m+%`(
      inicios,
      lubridate::years(1)
    ) - 1,
    fecha_fin
  )
  
  dias <- as.integer(fines - inicios) + 1L
  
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



##############Función auxiliar para calcular duración remanente
dias_hasta_fin_periodo <- function(inicio, fin, fecha_cierre) {
  #####convertir a fechas
  inicio <- as.Date(inicio)
  fin <- as.Date(fin)
  fecha_cierre <- as.Date(fecha_cierre)
  ###No en perodo de vigencia
  if (fecha_cierre < inicio || fecha_cierre >= fin) {
    return(0L)
  }
  
  # Años completos desde el inicio
  n <- floor(time_length(interval(inicio, fecha_cierre), "year"))
  
  # Inicio del periodo anual
  inicio_periodo <- inicio %m+% years(n)
  
  ###incicio de periodo
  if (inicio_periodo > fecha_cierre) {
    n <- n - 1
    inicio_periodo <- inicio %m+% years(n)
  }
  ###fin del perodo topado
  # Fin del periodo anual, limitado por fin de vigencia
  fin_periodo <- min(
    inicio %m+% years(n + 1),
    fin
  )
  
  # Diferencia en días
  as.integer(fin_periodo - fecha_cierre)
}
#######################################################33
##################################
Preparacion_RR4 = function(x,corte,mi = TRUE){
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
  x$`Prima emitida` =x$Prima_convertida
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


####################################################
####################################################
#################Anterior
Preparar_Vigor_1 = function(x,corte,mi = TRUE){
  Vigor = x
  # años completos transcurridos desde el inicio hasta el corte
  library(lubridate)
  
  library(lubridate)
  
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
  x$DurProm <- as.numeric(
    difftime(
      Fin_Anio_Vigencia,
      Inicio_Anio_Vigencia,
      units = "days"
    )
  )
  
  # Duración remanente desde el corte
  x$DurRem <- ifelse(
    Corte >= Inicio & Corte < Fin,
    pmax(
      as.numeric(
        difftime(
          Fin_Anio_Vigencia,
          Corte,
          units = "days"
        )
      ),
      0
    ),
    0
  )
  x$`Dif. DurProm` = x$`Duración Promedio`-x$DurProm
  x$`Dif. DurRem` = x$`Duración Remanente Promedio`-x$DurRem
  x$`Prima emitida` =x$Prima_convertida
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
##################Preparar vigor para LMR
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
        Fin_Anio_Vigencia,
        Inicio_Anio_Vigencia,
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
  #Vigor1 = Vigor%>%filter(inicio_vig<=corte & Fecha_emisión<=corte)
  #unique(Vigor1$EST_POL)
  ####################################################################3
  ####################################################################
  ##############Base a utilizar
  
  DT = Vigor%>%filter(Vigor$`Ramo o Subramo` == ramo)
  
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
    #Vigor = Vigor%>%filter(inicio_vig<=corte & Fecha_emisión<=corte)
    #unique(Vigor1$EST_POL)
    DT = Vigor%>%filter(Vigor$`Ramo o Subramo` == ramo)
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