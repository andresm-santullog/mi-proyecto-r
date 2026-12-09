# set.seed(123456) # para tener siempre la misma realizaci???n
e <- rnorm(500,0,1) # innovaci???n e_t Niid(0,1)
x <- array(0,500)  # X_t=0

# Lo mismo con AR(2) frecuencia pi/6
x <- array(0,500)  # X_t=0
for (i in 3:500){
  x3[i]=0.7*2*cos(pi/6)*x[i-1]-(0.7^2)*x[i-2]+e[i]-0.8*2*cos(5*pi/6)*e[i-1]+-(0.8^2)*e[i-2]        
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


