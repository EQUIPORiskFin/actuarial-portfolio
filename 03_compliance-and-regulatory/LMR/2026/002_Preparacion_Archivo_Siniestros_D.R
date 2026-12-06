library(readxl)
Auxiliar <- read_excel("C:/Users/agarciadeleon/OneDrive - SPPIS/Escritorio/a/20260930_Siniestros historicos_ACTUARIA_ENTREGA.xlsx", 
                       sheet = "DAÑOS ACUMULADO", skip = 8)

library(dplyr)
library(lubridate)

Auxiliar  <- Auxiliar %>%
  rename(
    Monto_pagado_MO = `Monto pagado\r\nMoneda original`,
    Monto_pagado_MN = `Monto pagado\r\nM.N.`
  ) %>%
  mutate(
    Anio_Ocurrido = year(`Fecha Ocurrido`)
  ) %>%
  group_by(
    Ramo,
    Producto,
    Póliza,
    Certificado,
    Moneda,
    Cobertura,
    `Estatus siniestro`,
    Anio_Ocurrido,
    `Fecha Ocurrido`
  ) %>%
  summarise(
    Suma_Asegurada = pmax(`Suma Asegurada`, na.rm = TRUE),
    `No. De reclamación` = paste(unique(`No. Siniestro`),collapse = "|"),
    Reserva = sum(
      `Estimacion inicial` +
        `Aumento de reserva` -
        `Disminución de reserva`,
      na.rm = TRUE
    ),
    
    Monto_pagado_MO = sum(Monto_pagado_MO, na.rm = TRUE),
    Monto_pagado_MN = sum(Monto_pagado_MN, na.rm = TRUE),
    
    .groups = "drop"
  )
Auxiliar <- Auxiliar %>%
  mutate(
    Monto = ifelse(Monto_pagado_MN == 0,
                   Monto_pagado_MO,
                   Monto_pagado_MN)
  )
Auxiliar = Auxiliar%>%distinct()
Auxiliar = Auxiliar%>%filter(Ramo == 112)
z = sort(unique(Auxiliar$`Estatus siniestro`))
z
sum(Auxiliar$Monto)
Auxiliar= Auxiliar%>%filter(!(`Estatus siniestro` %in% z[c(1,2,4,3,7)]))
sum(Auxiliar$Monto)
z = sort(unique(Auxiliar$`Estatus siniestro`))
z
Sin_2 = Auxiliar
#Auxiliar1 = Auxiliar%>%select(`No. #Siniestro`,Póliza,Cobertura,Certificado)%>%distinct()
library(stringr)
Sin_2$Certificado <- str_pad(
  Sin_2$Certificado,
  width = 4,
  side = "left",
  pad = "0"
)
head(Sin_2,7)
Siniestros = Sin_2
