library(tsoutliers)

rm(list=ls()) ## limpia la base de datos del R
cat("\014")
datos_salidas <- read.table("C:/andres/tfg_ASG_nuevo.txt", header=TRUE, quote="\"")
# Obtenemos el número de salidas en aeropuertos de Baleares
salidas<-datos_salidas[1:8400,1]
salidas=log(salidas)
salidas <- ts(salidas, start = c(1997, 1), frequency = 365.25)
plot(salidas)

# Representacion trigonometrica para la parte de la estacionalidad anual S=365 + tendencia temporal
t=datos_salidas$time[1:8400] #variable tiempo

det_seas=cos(0*t)
for (j in 1:182) {det_seas=cbind(det_seas,cos(2*pi*t*j/365.25),sin(2*pi*t*j/365.25))} #loop para generar las variables trig.

end1 <- salidas

#variables de dias especiales para vars Dummies//outliers
D_out = datos_salidas[1:8400,10:230]
#D_out_sem = datos_salidas[1:8400,4:230]
exo1 = cbind(det_seas,D_out)
exo1 = cbind(exo1,t,t^2)
exo1 = as.matrix(exo1) #por alguna razon el comando funciona con la siguiente linea de codigo, pero no sé lo que hace
rho <-solve(t(exo1)%*%exo1, tol = 1e-21)%*%(t(exo1)%*%end1)
rho_f<-rho
salidas_residuos=salidas-exo1%*%rho
salidas_fit=exo1%*%rho
salidas_residuos <- ts(salidas_residuos, start = c(1997, 1), frequency = 365.25)
salidas_fit <- ts(salidas_fit, start = c(1997, 1), frequency = 365.25)
ts.plot(salidas,salidas_fit,col=1:2)

ts.plot(salidas_residuos)
spectrum(salidas_residuos)
spectrum(salidas_residuos, method = "ar")
spectrum(salidas_residuos,kernel("fejer",50,r=2))
acf(salidas_residuos,lag.max=28)
pacf(salidas_residuos,lag.max=28)
acf(diff(salidas_residuos,7),lag.max=52)
pacf(diff(salidas_residuos,7),lag.max=52)

# Al cabo de diferentes intentos, este es uno de los ARIMA×SARIMA que me pareció congruente. Otros "dan el pego", aunque habría que mirar por si uno más simple cumple con su trabajo.
m1=arima(salidas_residuos,order=c(2,0,1),seasonal = list(order = c(0,1,0), period = 7))

#y desde sus residuos:
op <- par(no.readonly = TRUE)
layout(matrix(c(1,2,3,4,5,6),3,2,byrow=TRUE))
plot.ts(m1$residuals,ylab='') # gr???fico serie temporal 
acf(m1$residuals,main="Autocorrelation",ylab='',ylim=c(-0.1,0.1), ci.col="black",lag=12) # AF
pacf(m1$residuals,main="Partial Autocorrelations",ylab='',ylim=c(-0.1,0.1), ci.col="black",lag=12 ) # PAF
spectrum(m1$residuals, method="ar") # estima el espectro con un AR espectral kernel
spectrum(m1$residuals, kernel("fejer",200,r=6)) # estima el espectro con ventana espectral de Fejer (equivalente a Bartlett)
spectrum(m1$residuals) # periodograma "raw"
par(op)
tsdiag(m1)
for (j in 1:21) {print(Box.test(m1$residuals, lag = j, type = c("Ljung-Box")))}


# Al cabo de diferentes intentos, este es uno de los ARIMA×SARIMA que me pareció congruente. Otros "dan el pego", aunque habría que mirar por si uno más simple cumple con su trabajo.
m2=arima(salidas_residuos,order=c(2,0,1),seasonal = list(order = c(0,1,1), period = 7))
#y desde sus residuos:
op <- par(no.readonly = TRUE)
layout(matrix(c(1,2,3,4,5,6),3,2,byrow=TRUE))
plot.ts(m2$residuals,ylab='') # gr???fico serie temporal 
acf(m2$residuals,main="Autocorrelation",ylab='',ylim=c(-0.1,0.1), ci.col="black",lag=12) # AF
pacf(m2$residuals,main="Partial Autocorrelations",ylab='',ylim=c(-0.1,0.1), ci.col="black",lag=12 ) # PAF
spectrum(m2$residuals, method="ar") # estima el espectro con un AR espectral kernel
spectrum(m2$residuals, kernel("fejer",200,r=6)) # estima el espectro con ventana espectral de Fejer (equivalente a Bartlett)
spectrum(m2$residuals) # periodograma "raw"
par(op)
tsdiag(m2)
for (j in 1:21) {print(Box.test(m2$residuals, lag = j, type = c("Ljung-Box")))}

m3=arima(salidas_residuos,order=c(2,0,1),seasonal = list(order = c(0,1,1), period = 7),xreg=cbind(datos_salidas$dummy_1,datos_salidas$dummy_2,datos_salidas$dummy_3,datos_salidas$dummy_4,datos_salidas$dummy_5,datos_salidas$dummy_6),include.mean = TRUE)

op <- par(no.readonly = TRUE)
layout(matrix(c(1,2,3,4,5,6),3,2,byrow=TRUE))
plot.ts(m3$residuals,ylab='') # gr???fico serie temporal 
acf(m3$residuals,main="Autocorrelation",ylab='',ylim=c(-0.1,0.1), ci.col="black",lag=12) # AF
pacf(m3$residuals,main="Partial Autocorrelations",ylab='',ylim=c(-0.1,0.1), ci.col="black",lag=12 ) # PAF
spectrum(m3$residuals, method="ar") # estima el espectro con un AR espectral kernel
spectrum(m3$residuals, kernel("fejer",200,r=6)) # estima el espectro con ventana espectral de Fejer (equivalente a Bartlett)
spectrum(m3$residuals) # periodograma "raw"
par(op)
tsdiag(m3)
for (j in 1:21) {print(Box.test(m3$residuals, lag = j, type = c("Ljung-Box")))}

m4=arima(salidas_residuos,order=c(2,0,0),seasonal = list(order = c(0,1,1), period = 7),xreg=cbind(datos_salidas$dummy_1,datos_salidas$dummy_2,datos_salidas$dummy_3,datos_salidas$dummy_4,datos_salidas$dummy_5,datos_salidas$dummy_6),include.mean = TRUE)




#
##LO VOLVEMOS A HACER PERO AÑADIENDO TANTO DUMMIES SEMANALES COMO TRIGONOMETRICAS ENTERAS##
#
rm(list=ls()) ## limpia la base de datos del R
cat("\014")
datos_salidas <- read.table("C:/Users/andre/Desktop/tfg_2_0/tfg_RStudio/tfg_ASG_nuevo.txt", header=TRUE, quote="\"")
# Obtenemos el número de salidas en aeropuertos de Baleares
salidas<-datos_salidas[1:8400,1]
salidas=log(salidas)
salidas <- ts(salidas, start = c(1997, 1), frequency = 365.25)
plot(salidas)

# Representacion trigonometrica para la parte de la estacionalidad anual S=365 + tendencia temporal
t=datos_salidas$time[1:8400] #variable tiempo

det_seas=cos(0*t)
for (j in 1:182) {det_seas=cbind(det_seas,cos(2*pi*t*j/365.25),sin(2*pi*t*j/365.25))} #loop para generar las variables trig.

end1 <- salidas

D_out_sem = datos_salidas[1:8400,4:230]
exo1 = cbind(det_seas,D_out_sem)
exo1 = cbind(exo1,t,t^2)
exo1 = as.matrix(exo1) #por alguna razon el comando funciona con la siguiente linea de codigo, pero no sé lo que hace
rho <-solve(t(exo1)%*%exo1, tol = 1e-21)%*%(t(exo1)%*%end1)
rho_f<-rho
salidas_residuos=salidas-exo1%*%rho
salidas_fit=exo1%*%rho
salidas_residuos <- ts(salidas_residuos, start = c(1997, 1), frequency = 365.25)
salidas_fit <- ts(salidas_fit, start = c(1997, 1), frequency = 365.25)
ts.plot(salidas,salidas_fit,col=1:2)


ts.plot(salidas_residuos)
spectrum(salidas_residuos)
spectrum(salidas_residuos, method = "ar")
spectrum(salidas_residuos,kernel("fejer",50,r=2))
acf(salidas_residuos,lag.max=28)
pacf(salidas_residuos,lag.max=28)
acf(diff(salidas_residuos,7),lag.max=52)
pacf(diff(salidas_residuos,7),lag.max=52)

# Al cabo de diferentes intentos, este es uno de los ARIMA×SARIMA que me pareció congruente. 
#Otros "dan el pego", aunque habría que mirar por si uno más simple cumple con su trabajo.

m1=arima(salidas_residuos,order=c(5,0,2),seasonal = list(order = c(2,1,1), period = 7))

#y desde sus residuos:
op <- par(no.readonly = TRUE)
layout(matrix(c(1,2,3,4,5,6),3,2,byrow=TRUE))
plot.ts(m1$residuals,ylab='') # Gráfico temporal de los residuos
acf(m1$residuals,main="Autocorrelation",ylab='',ylim=c(-0.1,0.1), ci.col="black",lag=12) # AF
pacf(m1$residuals,main="Partial Autocorrelations",ylab='',ylim=c(-0.1,0.1), ci.col="black",lag=12 ) # PAF
spectrum(m1$residuals, method="ar") # estima el espectro con un AR espectral kernel
spectrum(m1$residuals, kernel("fejer",200,r=6)) # estima el espectro con ventana espectral de Fejer (equivalente a Bartlett)
spectrum(m1$residuals) # periodograma "raw"
par(op)