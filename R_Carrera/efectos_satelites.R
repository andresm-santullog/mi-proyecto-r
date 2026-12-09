ee <- rnorm(512,0,1)
e <- matrix(data=ee,nrow=512,ncol=1)
uu<-e[13:nrow(e)]-0.7*e[1:(nrow(e)-12)]
u <- matrix(data=uu,nrow=500,ncol=1)
x<-u[2:nrow(u)]-0.8*u[1:(nrow(u)-1)]
x=ts(x,start=1,frequency=12)

op <- par(no.readonly = TRUE)
layout(matrix(c(1,2,3,4,5,6),3,2,byrow=TRUE))
plot.ts(x,ylab='') # gr???fico serie temporal 
acf(x,main="Autocorrelation",ylab='',ylim=c(-1,1), ci.col="black",lag=36) # Autocorrelaci???n simple
pacf(x,main="Partial Autocorrelations",ylab='',ylim=c(-1,1), ci.col="black",lag=36 ) # Autocorrelaci???n parcial
spectrum(x, method="ar") # estimaci???n espectro AR espectral kernel
spectrum(x, kernel("fejer",40,r=10)) # estimaci???n espectro con ventana espectral de Fejer equivalente a Bartlet
spectrum(x) # periodograma
par(op)


fit1<-arima(x,order=c(0,0,1),include.mean = FALSE)
op <- par(no.readonly = TRUE)
layout(matrix(c(1,2,3,4,5,6),3,2,byrow=TRUE))
plot.ts(fit1$residuals,ylab='') # gr???fico serie temporal 
acf(fit1$residuals,main="Autocorrelation",ylab='',ylim=c(-1,1), ci.col="black",lag=36) # Autocorrelaci???n simple
pacf(fit1$residuals,main="Partial Autocorrelations",ylab='',ylim=c(-1,1), ci.col="black",lag=36 ) # Autocorrelaci???n parcial
spectrum(fit1$residuals, method="ar") # estimaci???n espectro AR espectral kernel
spectrum(fit1$residuals, kernel("fejer",40,r=10)) # estimaci???n espectro con ventana espectral de Fejer equivalente a Bartlet
spectrum(fit1$residuals) # periodograma
par(op)

fit2<-arima(x,order=c(0,0,0),seasonal = list(order = c(0, 0, 1), period = 12),include.mean = FALSE)
op <- par(no.readonly = TRUE)
layout(matrix(c(1,2,3,4,5,6),3,2,byrow=TRUE))
plot.ts(fit2$residuals,ylab='') # gr???fico serie temporal 
acf(fit2$residuals,main="Autocorrelation",ylab='',ylim=c(-1,1), ci.col="black",lag=36) # Autocorrelaci???n simple
pacf(fit2$residuals,main="Partial Autocorrelations",ylab='',ylim=c(-1,1), ci.col="black",lag=36 ) # Autocorrelaci???n parcial
spectrum(fit2$residuals, method="ar") # estimaci???n espectro AR espectral kernel
spectrum(fit2$residuals, kernel("fejer",40,r=10)) # estimaci???n espectro con ventana espectral de Fejer equivalente a Bartlet
spectrum(fit2$residuals) # periodograma
par(op)

fit3<-arima(x,order=c(0,0,1),seasonal = list(order = c(0, 0, 1), period = 12),include.mean = FALSE)

op <- par(no.readonly = TRUE)
layout(matrix(c(1,2,3,4,5,6),3,2,byrow=TRUE))
plot.ts(fit3$residuals,ylab='') # gr???fico serie temporal 
acf(fit3$residuals,main="Autocorrelation",ylab='',ylim=c(-1,1), ci.col="black",lag=36) # Autocorrelaci???n simple
pacf(fit3$residuals,main="Partial Autocorrelations",ylab='',ylim=c(-1,1), ci.col="black",lag=36 ) # Autocorrelaci???n parcial
spectrum(fit3$residuals, method="ar") # estimaci???n espectro AR espectral kernel
spectrum(fit3$residuals, kernel("fejer",40,r=10)) # estimaci???n espectro con ventana espectral de Fejer equivalente a Bartlet
spectrum(fit3$residuals) # periodograma
par(op)