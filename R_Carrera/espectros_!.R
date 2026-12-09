# set.seed(123456) # para tener siempre la misma realizaci???n
e <- rnorm(500,0,1) # innovaci???n e_t Niid(0,1)
x <- array(0,500)  # X_t=0
# bucle q genera AR(1) (1-0.8L)x_t=e_t
for (i in 2:500){
  x[i]=0.8*x[i-1]+e[i]        
}
x<-x[2:500] # elimina la obs inicial 

# genera un gr???fico m???ltiple
op <- par(no.readonly = TRUE)
layout(matrix(c(1,2,3,4,5,6),3,2,byrow=TRUE))
plot.ts(x,ylab='') # gr???fico serie temporal 
acf(x,main="Autocorrelation",ylab='',ylim=c(-1,1), ci.col="black",lag=12) # Autocorrelaci???n simple
pacf(x,main="Partial Autocorrelations",ylab='',ylim=c(-1,1), ci.col="black",lag=12 ) # Autocorrelaci???n parcial
spectrum(x, method="ar") # estimaci???n espectro AR espectral kernel
spectrum(x, kernel("fejer",200,r=6)) # estimaci???n espectro con ventana espectral de Fejer equivalente a Bartlet
spectrum(x) # periodograma
par(op)

# Lo mismo con AR(1) phi=-0.8
x2 <- array(0,500)  # X_t=0
# bucle q genera AR(1) (1+0.8L)x_t=e_t
for (i in 2:500){
  x2[i]=-0.8*x2[i-1]+e[i]        
}
x2<-x2[2:500] # elimina la obs inicial 

# genera un gr???fico m???ltiple
op <- par(no.readonly = TRUE)
layout(matrix(c(1,2,3,4,5,6),3,2,byrow=TRUE))
plot.ts(x,ylab='') # gr???fico serie temporal 
acf(x2,main="Autocorrelation",ylab='',ylim=c(-1,1), ci.col="black",lag=12) # Autocorrelaci???n simple
pacf(x2,main="Partial Autocorrelations",ylab='',ylim=c(-1,1), ci.col="black",lag=12 ) # Autocorrelaci???n parcial
spectrum(x2, method="ar") # estimaci???n espectro AR espectral kernel
spectrum(x2, kernel("fejer",200,r=6)) # estimaci???n espectro con ventana espectral de Fejer equivalente a Bartlet
spectrum(x2) # periodograma
par(op)

# Lo mismo con AR(2) frecuencia pi/6
x3 <- array(0,500)  # X_t=0
# bucle q genera AR(2) (1-0.8*2*cos(phi/6)L+(0.8^2)*L^2)x_t=e_t
for (i in 3:500){
  x3[i]=0.8*2*cos(pi/6)*x3[i-1]-(0.8^2)*x3[i-2]+e[i]        
}
x3<-x3[3:500] # elimina la obs inicial 

# genera un gr???fico m???ltiple
op <- par(no.readonly = TRUE)
layout(matrix(c(1,2,3,4,5,6),3,2,byrow=TRUE))
plot.ts(x,ylab='') # gr???fico serie temporal 
acf(x3,main="Autocorrelation",ylab='',ylim=c(-1,1), ci.col="black",lag=12) # Autocorrelaci???n simple
pacf(x3,main="Partial Autocorrelations",ylab='',ylim=c(-1,1), ci.col="black",lag=12 ) # Autocorrelaci???n parcial
spectrum(x3, method="ar") # estimaci???n espectro AR espectral kernel
spectrum(x3, kernel("fejer",200,r=6)) # estimaci???n espectro con ventana espectral de Fejer equivalente a Bartlet
spectrum(x3) # periodograma
par(op)


# Lo mismo con AR(2) frecuencia 2pi/3
x4 <- array(0,500)  # X_t=0
# bucle q genera AR(2) (1-0.8*2*cos(2*phi/3)L+(0.8^2)*L^2)x_t=e_t
for (i in 3:500){
  x4[i]=0.8*2*cos(2*pi/3)*x4[i-1]-(0.8^2)*x4[i-2]+e[i]        
}
x4<-x4[3:500] # elimina la obs inicial 

# genera un gr???fico m???ltiple
op <- par(no.readonly = TRUE)
layout(matrix(c(1,2,3,4,5,6),3,2,byrow=TRUE))
plot.ts(x,ylab='') # gr???fico serie temporal 
acf(x4,main="Autocorrelation",ylab='',ylim=c(-1,1), ci.col="black",lag=12) # Autocorrelaci???n simple
pacf(x4,main="Partial Autocorrelations",ylab='',ylim=c(-1,1), ci.col="black",lag=12 ) # Autocorrelaci???n parcial
spectrum(x4, method="ar") # estimaci???n espectro AR espectral kernel
spectrum(x4, kernel("fejer",200,r=6)) # estimaci???n espectro con ventana espectral de Fejer equivalente a Bartlet
spectrum(x4) # periodograma
par(op)

