# set.seed(123456) # para tener siempre la misma realizaci???n
e <- rnorm(500,0,1) # innovaci???n e_t Niid(0,1)

#Ruido blanco white noise
# genera un gr???fico m???ltiple
op <- par(no.readonly = TRUE)
layout(matrix(c(1,2,3,4,5,6),3,2,byrow=TRUE))
plot.ts(x,ylab='') # gr???fico serie temporal 
acf(e,main="Autocorrelation",ylab='',ylim=c(-1,1), ci.col="black",lag=12) # Autocorrelaci???n simple
pacf(e,main="Partial Autocorrelations",ylab='',ylim=c(-1,1), ci.col="black",lag=12 ) # Autocorrelaci???n parcial
spectrum(e, method="ar") # estimaci???n espectro AR espectral kernel
spectrum(e, kernel("fejer",100,r=9)) # estimaci???n espectro con ventana espectral de Fejer equivalente a Bartlet
spectrum(e) # periodograma
par(op)

# MA(1) positivo theta=0.7 x_t=(1-0.7L)e_t
x<-e[2:500]-0.7*e[1:499]
op <- par(no.readonly = TRUE)
layout(matrix(c(1,2,3,4,5,6),3,2,byrow=TRUE))
plot.ts(x,ylab='') # gr???fico serie temporal 
acf(x,main="Autocorrelation",ylab='',ylim=c(-1,1), ci.col="black",lag=12) # Autocorrelaci???n simple
pacf(x,main="Partial Autocorrelations",ylab='',ylim=c(-1,1), ci.col="black",lag=12 ) # Autocorrelaci???n parcial
spectrum(x, method="ar") # estimaci???n espectro AR espectral kernel
spectrum(x, kernel("fejer",100,r=9)) # estimaci???n espectro con ventana espectral de Fejer equivalente a Bartlet
spectrum(x) # periodograma
par(op)


# MA(1) negativo theta=-0.7 x_t=(1+0.7L)e_t
x<-e[2:500]+0.7*e[1:499]
op <- par(no.readonly = TRUE)
layout(matrix(c(1,2,3,4,5,6),3,2,byrow=TRUE))
plot.ts(x,ylab='') # gr???fico serie temporal 
acf(x,main="Autocorrelation",ylab='',ylim=c(-1,1), ci.col="black",lag=12) # Autocorrelaci???n simple
pacf(x,main="Partial Autocorrelations",ylab='',ylim=c(-1,1), ci.col="black",lag=12 ) # Autocorrelaci???n parcial
spectrum(x, method="ar") # estimaci???n espectro AR espectral kernel
spectrum(x, kernel("fejer",100,r=9)) # estimaci???n espectro con ventana espectral de Fejer equivalente a Bartlet
spectrum(x) # periodograma
par(op)


# MA(2) con raices complejas asociado a la frequencia pi/3
#x_t=(1-0.7*2*cos(pi/3)L+0.7^2*L^2)e_t
x<-e[3:500]-0.7*2*cos(pi/3)*e[2:499]+0.7*0.7*e[1:498]
op <- par(no.readonly = TRUE)
layout(matrix(c(1,2,3,4,5,6),3,2,byrow=TRUE))
plot.ts(x,ylab='') # gr???fico serie temporal 
acf(x,main="Autocorrelation",ylab='',ylim=c(-1,1), ci.col="black",lag=12) # Autocorrelaci???n simple
pacf(x,main="Partial Autocorrelations",ylab='',ylim=c(-1,1), ci.col="black",lag=12 ) # Autocorrelaci???n parcial
spectrum(x, method="ar") # estimaci???n espectro AR espectral kernel
spectrum(x, kernel("fejer",100,r=9)) # estimaci???n espectro con ventana espectral de Fejer equivalente a Bartlet
spectrum(x) # periodograma
par(op)


# MA(2) con raices complejas asociado a la frequencia 2*pi/3
#x_t=(1-0.7*2*cos(pi/3)L+0.7^2*L^2)e_t
x<-e[3:500]-0.7*2*cos(2*pi/3)*e[2:499]+0.7*0.7*e[1:498]
op <- par(no.readonly = TRUE)
layout(matrix(c(1,2,3,4,5,6),3,2,byrow=TRUE))
plot.ts(x,ylab='') # gr???fico serie temporal 
acf(x,main="Autocorrelation",ylab='',ylim=c(-1,1), ci.col="black",lag=12) # Autocorrelaci???n simple
pacf(x,main="Partial Autocorrelations",ylab='',ylim=c(-1,1), ci.col="black",lag=12 ) # Autocorrelaci???n parcial
spectrum(x, method="ar") # estimaci???n espectro AR espectral kernel
spectrum(x, kernel("fejer",100,r=9)) # estimaci???n espectro con ventana espectral de Fejer equivalente a Bartlet
spectrum(x) # periodograma
par(op)

