library(tseries)
alpha0<-0.5
alpha1<-0.7
e <- rnorm(1000,0,1)
sig2<- e^2
x <- array(0,1000)
for (i in 2:1000){
  sig2[i]=alpha0+alpha1*x[i-1]^2
  x[i]=e[i]*sqrt(sig2[i])        
  
}
x<-x[2:1000]

# Graficos de x_t
op <- par(no.readonly = TRUE)
layout(matrix(c(1,2,3,4),2,2,byrow=TRUE))
plot.ts(x,ylab='')
acf(x,main="Autocorrelation x",lag=30)
pacf(x,main="Partial Autocorrelations x",lag=30 )
par(op)

# Graficos de x^2_t
op <- par(no.readonly = TRUE)
layout(matrix(c(1,2,3,4),2,2,byrow=TRUE))
plot.ts(x^2,ylab='')
acf(x^2,main="Autocorrelation x^2",lag=30)
pacf(x^2,main="Partial Autocorrelations x^2",lag=30 )
McLeod.Li.test(y=x)
par(op)

m_1<-arima(x^2,order=c(1,0,0))

m1=garch(x,order=c(0,1))

Plot(m1)


beta1<-0.4
alpha0<-0.5
alpha1<-0.5
e <- rnorm(1000,0,1)
sig2<- e^2
y <- array(0,1000)
for (i in 2:1000){
  sig2[i]=alpha0+alpha1*y[i-1]^2+beta1*sig2[i-1]
  y[i]=e[i]*sqrt(sig2[i])        
}
y<-y[2:1000]


op <- par(no.readonly = TRUE)
layout(matrix(c(1,2,3,4),2,2,byrow=TRUE))
plot.ts(y,ylab='')
acf(y,main="Autocorrelation x",lag=30)
pacf(y,main="Partial Autocorrelations x",lag=30 )
par(op)


op <- par(no.readonly = TRUE)
layout(matrix(c(1,2,3,4),2,2,byrow=TRUE))
plot.ts(y^2,ylab='')
acf(y^2,main="Autocorrelation x^2",lag=30)
pacf(y^2,main="Partial Autocorrelations x^2",lag=30 )
McLeod.Li.test(y=y)
par(op)

m_2<-arima(y^2,order=c(1,0,1))

m2<-garch(y,order=c(1,1))
plot(m2)
