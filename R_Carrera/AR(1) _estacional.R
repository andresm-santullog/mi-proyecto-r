# set.seed(123456) # para tener siempre la misma realizaci???n
e <- rnorm(500,0,1)
x <- array(0,500)

for (i in 5:500){
  x[i]=0.7*x[i-4]+e[i]        
}
x<-x[5:500]


op <- par(no.readonly = TRUE)
layout(matrix(c(1,2,3,4,5,6),3,2,byrow=TRUE))
plot.ts(x,ylab='')
acf(x,main="Autocorrelation",ylab='',ylim=c(-1,1), ci.col="black",lag=12)
pacf(x,main="Partial Autocorrelations",ylab='',ylim=c(-1,1), ci.col="black",lag=12 )
spectrum(x, method="ar")
spectrum(x, kernel("fejer",200,r=6))
spectrum(x)
par(op)

# set.seed(123456) # para tener siempre la misma realizaci???n
e <- rnorm(500,0,1)
x <- array(0,500)

for (i in 13:500){
  x[i]=0.7*x[i-12]+e[i]        
}
x<-x[13:500]


op <- par(no.readonly = TRUE)
layout(matrix(c(1,2,3,4,5,6),3,2,byrow=TRUE))
plot.ts(x,ylab='')
acf(x,main="Autocorrelation",ylab='',ylim=c(-1,1), ci.col="black",lag=36)
pacf(x,main="Partial Autocorrelations",ylab='',ylim=c(-1,1), ci.col="black",lag=36 )
spectrum(x, method="ar")
spectrum(x, kernel("fejer",50,r=6))
spectrum(x)
par(op)



# set.seed(123456) # para tener siempre la misma realizaci???n
e <- rnorm(500,0,1)
x <- array(0,500)
phi_1=-0.7
phi_12=0.6


for (i in 14:500){
  x[i]=phi_1*x[i-1]+phi_12*x[i-12]-phi_1*phi_12*x[i-13]+e[i]        
}
x<-x[14:500]


op <- par(no.readonly = TRUE)
layout(matrix(c(1,2,3,4,5,6),3,2,byrow=TRUE))
plot.ts(x,ylab='')
acf(x,main="Autocorrelation",ylab='',ylim=c(-1,1), ci.col="black",lag=36)
pacf(x,main="Partial Autocorrelations",ylab='',ylim=c(-1,1), ci.col="black",lag=36 )
spectrum(x, method="ar")
spectrum(x, kernel("fejer",50,r=6))
spectrum(x)
par(op)


# set.seed(123456) # para tener siempre la misma realizaci???n
e <- rnorm(500,0,1)
x <- array(0,500)
phi_1=0.7
phi_12=0.6


for (i in 6:500){
  x[i]=phi_1*x[i-1]+phi_12*x[i-4]-phi_1*phi_12*x[i-5]+e[i]        
}
x<-x[6:500]


op <- par(no.readonly = TRUE)
layout(matrix(c(1,2,3,4,5,6),3,2,byrow=TRUE))
plot.ts(x,ylab='')
acf(x,main="Autocorrelation",ylab='',ylim=c(-1,1), ci.col="black",lag=36)
pacf(x,main="Partial Autocorrelations",ylab='',ylim=c(-1,1), ci.col="black",lag=36 )
spectrum(x, method="ar")
spectrum(x, kernel("fejer",50,r=6))
spectrum(x)
par(op)



# set.seed(123456) # para tener siempre la misma realizaci???n
e <- rnorm(500,0,1)
x <- array(0,500)

for (i in 13:500){
  x[i]=e[i]-0.7*e[i-12]        
}
x<-x[13:500]


op <- par(no.readonly = TRUE)
layout(matrix(c(1,2,3,4,5,6),3,2,byrow=TRUE))
plot.ts(x,ylab='')
acf(x,main="Autocorrelation",ylab='',ylim=c(-1,1), ci.col="black",lag=36)
pacf(x,main="Partial Autocorrelations",ylab='',ylim=c(-1,1), ci.col="black",lag=36 )
spectrum(x, method="ar")
spectrum(x, kernel("fejer",50,r=6))
spectrum(x)
par(op)

