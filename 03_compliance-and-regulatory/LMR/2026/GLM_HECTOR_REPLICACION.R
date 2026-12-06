####Replicacion Hector
# Cargar datos
#data1 <- read.xlsx(
#  "datos/vicios_0.txt",
#  dec = ",",
#  sep = ";",
#  header = TRUE
#)
library(readxl)
#data1 = read_excel("D:/Limites maximos de retencion/2026/data2.xlsx")
data1 = read_excel("C:/Users/agarciadeleon/OneDrive - SPPIS/Escritorio/a/data5.xlsx")
names(data1) = c("FACT1","FACT2","anio","NumClaims","Severidad","Duración Total","Duration","POL", "Certificado",
                 "SA","Fecha Fin","Fecha Ini","Reclamaciones")
#data1 $Duration = data1$`Duración D*`
#data1$NumClaims  =data1$Siniestros*data1$Duration
# Conversión de variables
data1$Duration  <- as.numeric(data1$Duration)
data1$Severidad <- as.numeric(data1$Severidad)
data1 = data1[data1$Severidad>0,]

data1$FACT1 <- as.factor(data1$FACT1)
data1$FACT2 <- as.factor(data1$FACT2)

# Niveles de referencia
data1$FACT1 <- relevel(data1$FACT1, ref = "1")
data1$FACT2 <- relevel(data1$FACT2, ref = "1")

levels(data1$FACT1)

#################################################
# MODELO DE FRECUENCIA
#################################################

mymodel <- glm(
  formula = (NumClaims)^2 ~ FACT1 + FACT2+Duration,
  family = "poisson",
  data = data1,
  offset = exp(Duration)
)

summary(mymodel)

mat1 <- model.matrix(mymodel, data = data1)
betas1 <- coef(mymodel)

#subsection{Enfoque Zinar(p)}
#Se usará la técnica series de tiempo generalizadas usando distribución de parte media móvil 
#$$X_t - \sum_{i=1}^{p} \alpha_{i} X_{t-i} \sim Poisson(\lambda)$$ 
  
#Usando optimización Bayesiana pueden estimarse los parámetros del modelo asumiendo verosimilitud poisson; En nuestro caso probamos con el orden $p$ desde 1 hasta 4 donde se consideró se tuvo un excelente ajuste.
library("ZINARp")
set.seed(1234)
res = exp(residuals(mymodel,type = "response")) + 2
x = res
p=4
m = estimate_zinarp(
  x,
  p,
  iter = 5000,
  thin = 2,
  burn = 0.1,
  innovation = "Poisson"
)

#Se guardaron los parámetros del modelo
a1 = mean(m$alpha[,1])
a2 = mean(m$alpha[,2])
a3 = mean(m$alpha[,3])
a4 = mean(m$alpha[,4])
lambda = mean(m$lambda)
#Se contrastó con la serie original
set.seed(1234)
serie1 = serie[-length(serie)]
serie2 = serie[-c(length(serie),(length(serie)-1))]
serie3 = serie[-c(length(serie),(length(serie)-1),(length(serie)-2))]
serie4 = serie[-c(length(serie),(length(serie)-1),(length(serie)-2),length(serie)-3)]
poi = rpois(length(serie1),lambda = lambda)
Proceso = a1*serie1 +a2*serie2 + a3*serie3+a4*serie4 +poi
ks.test(Proceso,serie)





############################Validacion
mat1 <- model.matrix(mymodel, data = data1)
betas1 <- coef(mymodel)
set.seed(123)
res = (residuals(mymodel,type = "response"))^2 
library(MASS)
bin_neg <- function(par, data) {
x = data
size <- par[1]
prob <- (par[2])  
loglik <- sum(dnbinom(x, size, prob, log = TRUE))
return(-loglik)  # optim minimiza
}
start <- c(size = round(mean(res),0), prob = .01)
x = data1$NumClaims
fit <- optim(par = start,fn = bin_neg,data = x,method = "BFGS")
fit
length(x)
bneg = rnbinom(34, size = fit$par[1],prob = fit$par[2])
ks = ks.test(bneg, x)
ks
###########################################
escenario = rnbinom(2000000, size = fit$par[1],prob = fit$par[2])
escenario = escenario[!is.na(escenario)]
summary(escenario)
Escenario = escenario
Escenario = Escenario[Escenario>=0]
summary(Escenario)



?pnbinom()


theta_hat <- fit$par[1]

gamma_hat <- exp(fit$par[2])



c(theta_hat, gamma_hat)



fit <- fitdistr(res,  densfun = "poisson")
fit$estimate
poisson = rpois(34, fit$estimate[1])
ks = ks.test(poisson, res)
ks
set.seed(123)
#escenario = rpois(2000000,fit$estimate[1]) 
tendencia = (mymodel$coefficients[1]*colMeans(mat1)[1]) + sum(mymodel$coefficients[2:7]*colMeans(mat1)[2:7])
escenario = rpois(2000000,fit$estimate[1]) 
escenario = escenario[!is.na(escenario)]
summary(escenario)
length(escenario)
escenario = escenario-900
Escenario =  (escenario + tendencia)
Escenario  = sign(Escenario) * abs(Escenario)
Escenario = Escenario[Escenario>=0]
summary(Escenario)
###############################################
pdf("D:/Limites maximos de retencion/Resultados_2026/FrecKS_Test.pdf", width = 8, height = 6)
plot.new()
texto <- capture.output(ks)
text(
  x = 0,
  y = 1,
  labels = paste(texto, collapse = "\n"),
  adj = c(0, 1),
  family = "mono"
)
dev.off()
###################################
#############Severidad
#################################################
# MODELO DE SEVERIDAD
#################################################
data2 <- data1[data1$NumClaims > 0, ]
data2$Severidad+1
mymodel2 <- glm(
  formula = log(Severidad) ~ FACT1 + FACT2 + anio,
  family = Gamma(link = "log"),
  weights = NumClaims,
  data = data2
)
mat2 <- model.matrix(mymodel2, data = data1)
summary(mymodel2)
###############
res = residuals(mymodel2,type = "response")+7
library(MASS)
fit <- fitdistr(res, densfun = "gamma")
fit$estimate
set.seed(123)
gama = rgamma(36,shape= fit$estimate[1],rate = fit$estimate[2])
ks1 = ks.test(gama, res)
ks1
###########
set.seed(1234)
escenario2 = rgamma(length(Escenario),shape= fit$estimate[1],rate = fit$estimate[2])
escenario2 = escenario2-7
tendencia2 = exp((mymodel2$coefficients[1]*colMeans(mat2)[1]) + sum(mymodel2$coefficients[2:8]*colMeans(mat2)[2:8]))
Escenario2 = exp(escenario2+tendencia2)
#Escenario2 = exp(Escenario2)
Escenario2 = Escenario2[Escenario2>=0]
summary(Escenario2)
boxplot(Escenario2)
Escenario_Def = Escenario*Escenario2
PRUEB_LMR = pmax(Escenario_Def-20000000,0)
summary(Escenario_Def)
quantile(probs = .95,PRUEB_LMR)
boxplot(PRUEB_LMR)
Escenario_Def = Escenario_Def[!is.na(Escenario_Def)]

se1  <- data.frame(Estadistico = names(summary(Escenario_Def)),
                   Valor = as.numeric(summary(Escenario_Def)))

frec1 <- data.frame(Estadistico = names(summary(Escenario)),
                    Valor = as.numeric(summary(Escenario)))

sev1 <- data.frame(Estadistico = names(summary(Escenario2)),
                   Valor = as.numeric(summary(Escenario2)))
RETENCION = 20000000
PruebaLMR = pmax(Escenario_Def-RETENCION,0)
summary(Escenario_Def)
quantile(PruebaLMR,.95,na.rm = TRUE)
summary(PruebaLMR)
Res1  <- data.frame(Estadistico = names(summary(PruebaLMR)),
                   Valor = as.numeric(summary(PruebaLMR)))
#summary(PruebaLMR)
#dfg = data.frame(E1 = Escenario)
library(openxlsx)

wb <- createWorkbook()

# Hoja 1
addWorksheet(wb, "Sheet1")
dfg = data.frame(Simulacion = Escenario)
writeData(wb, sheet = "Sheet1", x = dfg)

# Hoja 2
addWorksheet(wb, "Sheet2")
dfg = data.frame(Simulacion = Escenario2)
writeData(wb, sheet = "Sheet2", x = dfg)

# Hoja 3
addWorksheet(wb, "Sheet3")
dfg = data.frame(Simulacion = Escenario_Def)
writeData(wb, sheet = "Sheet3", x = dfg)
# Hoja 4
addWorksheet(wb, "Tablas_control1")
writeData(wb, sheet = "Tablas_control1", x = frec1)
# Hoja 5
addWorksheet(wb, "Tablas_control2")
writeData(wb, sheet = "Tablas_control2", x = sev1)
# Hoja 6
addWorksheet(wb, "Tablas_control3")
writeData(wb, sheet = "Tablas_control3", x = se1)
##################
addWorksheet(wb, "ResultadosDM")
writeData(wb, sheet = "Tablas_control3", x = PruebaLMR)
##################
addWorksheet(wb, "Tabla_ResultadosDM")
writeData(wb, sheet = "Tabla_ResultadosDM", x = Res1)

# Guardar archivo

saveWorkbook(wb, "D:/Limites maximos de retencion/Resultados_2026/Miscelaneos/OutcomeSimulDM.xlsx", overwrite = TRUE)







#Escenario2 = Escenario2 + escenario2
summary(Escenario2)

Escenario_def = Escenario * Escenario2
summary(Escenario_def)
View(Escenario2)

mymodel$coefficients colMeans(mat1)[1]
View(Escenario)

log(rpois(2000000,fit$estimate[1]))+mean(mymodel$fitted.values)
lam = round(fit$estimate[1])
fi = rpois(2000000,lam)
max(fi)-min(fi)
mymodel$fitted.values
mymodel$coefficients*mat1
#################################################################
############################Validacion
res = mymodel2$residuals 
library(MASS)
fit <- fitdistr(exp(res), densfun = "gamma")
fit$estimate
gama = rgamma(9,shape= fit$estimate[1],rate = fit$estimate[2])
ks.test(gama, exp(res))
#################################################################
res = mymodel2$residuals

mat2 <- model.matrix(mymodel2, data = data1)

library(tidyverse)

betas2 <- coef(mymodel2)

valespSev <- exp(mat2 %*% betas2)

cel <- paste0(
  "FACT1", data1$FACT1,
  "_FACT2", data1$FACT2
)

#################################################
# GRÁFICA DE SEVERIDAD
#################################################

ggplot(
  data = cbind(data1, cel, valespSev),
  aes(x = 1:nrow(data1))
) +
  geom_point(
    aes(y = Severidad, size = NumClaims),
    color = "red"
  ) +
  geom_line(
    aes(y = Severidad, group = 1),
    colour = "red"
  ) +
  geom_point(
    aes(y = valespSev),
    colour = "blue",
    size = 2
  ) +
  geom_line(
    aes(y = valespSev, group = 1),
    colour = "blue"
  ) +
  scale_x_continuous(
    breaks = 1:nrow(data1),
    labels = cel
  ) +
  theme_bw() +
  theme(
    axis.text.x = element_text(
      angle = 60,
      hjust = 1
    )
  )

#################################################
# COMPONENTES FRECUENCIA Y SEVERIDAD
#################################################

cel <- paste0(
  "FACT1", data1$FACT1,
  "_FACT2", data1$FACT2
)

valesp1.1 <- round(
  exp(mat1 %*% c(betas1[1:5], rep(0, 0))),
  5
)

valesp1.2 <- round(
  exp(mat2 %*% c(rep(0, 0), betas2[1:5])),
  3
)

#################################################
# GRÁFICA DE FRECUENCIA
#################################################

ggplot(
  data = cbind(data1, cel, valesp1.1, valesp1.2),
  aes(x = 1:nrow(data1))
) +
  geom_point(
    aes(y = NumClaims / Duration, size = Duration),
    color = "red"
  ) +
  geom_line(
    aes(y = NumClaims / Duration, group = 1),
    color = "red"
  ) +
  geom_point(
    aes(y = valesp1.1),
    size = 3,
    color = "blue"
  ) +
  geom_line(
    aes(y = valesp1.1, group = 1),
    colour = "blue"
  ) +
  geom_text(
    aes(
      y = max(valesp1.1),
      label = valesp1.1
    ),
    vjust = 1,
    angle = 30
  ) +
  geom_text(
    aes(
      y = max(valesp1.1) * 0.9,
      label = valesp1.2
    ),
    vjust = 1,
    angle = 30
  ) +
  geom_vline(
    xintercept = 11,
    color = "red",
    linetype = "dashed",
    linewidth = 1
  ) +
  scale_x_continuous(
    breaks = 1:nrow(data1),
    labels = cel
  ) +
  theme_bw() +
  theme(
    axis.text.x = element_text(
      angle = 60,
      hjust = 1
    )
  )