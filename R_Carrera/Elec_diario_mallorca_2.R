library(tsoutliers)
ell <- read.table(file="C:\\pruebas_r\\elec_diario.dat", header=FALSE)
# En ell hay columnas, la primera es la q interesa
elma_<-ell[1:5020,1] 
elma_ <- ts(elma_, start = c(1994, 1), frequency = 365)
elma_2s <-elma_[4291:5020] # Dos ultimos a???os de la serie
elma<-elma_[1:4655] #  datos excluyendo el ultimo a???o
elma <- ts(elma, start = c(1994, 1), frequency = 365)
plot(log(elma))
spectrum(log(elma))
spectrum(log(elma), method = "ar")
spectrum(log(elma),kernel("fejer",50,r=2))
acf(log(elma),lag.max=28)
pacf(log(elma),lag.max=28)


# Representacion trigonometrica para la parte de la eatacionalidad anual S=365
t=seq(1,length(elma))
det_seas=cos(0*t)
for (j in 1:182) {det_seas=cbind(det_seas,cos(2*pi*t*j/365),sin(2*pi*t*j/365))}
end1 <-log(elma)
exo1 <-cbind(det_seas) # Si solo pones la representaci???n trigonometrica no coge la tendencia
rho <-solve(t(exo1)%*%exo1)%*%(t(exo1)%*%end1)

rho_f<-rho
elma_e=log(elma)-exo1%*%rho
elma_f=exo1%*%rho
elma_e <- ts(elma_e, start = c(1994, 1), frequency = 365)
elma_f <- ts(elma_f, start = c(1994, 1), frequency = 365)
ts.plot(log(elma),elma_f,col=1:2) # por eso hace falta meter t y t^2 por lo menos
lm.seas <- lm(log(elma) ~ det_seas - 1)
#Ahora bien con t y t^2

t=seq(1,length(elma))
det_seas=cos(0*t)
for (j in 1:182) {det_seas=cbind(det_seas,cos(2*pi*t*j/365),sin(2*pi*t*j/365))}
end1 <-log(elma)
exo1 <-cbind(det_seas,t,t^2) # ahora si
rho <-solve(t(exo1)%*%exo1)%*%(t(exo1)%*%end1)

rho_f<-rho # Guardamos las parametros estimados para hacer la predicci???n despues
elma_e=log(elma)-exo1%*%rho
elma_f=exo1%*%rho
elma_e <- ts(elma_e, start = c(1994, 1), frequency = 365)
elma_f <- ts(elma_f, start = c(1994, 1), frequency = 365)
ts.plot(log(elma),elma_f,col=1:2) #ahora si


ts.plot(elma_e)
spectrum(elma_e)
spectrum(elma_e, method = "ar")
spectrum(elma_e,kernel("fejer",50,r=2))
acf(elma_e,lag.max=28)
pacf(elma_e,lag.max=28)
acf(diff(elma_e,7),lag.max=28)
pacf(diff(elma_e,7),lag.max=28)

m0=arima(elma_e,order=c(0,0,0),seasonal = list(order = c(0,1,1), period = 7))
acf(m0$residuals,lag.max=28)
pacf(m0$residuals,lag.max=28)
spectrum(m0$residuals)
spectrum(m0$residuals, method = "ar")
spectrum(m0$residuals,kernel("fejer",50,r=2))


# aqui podemos probar arma(1,1), ar(2) o ar(1)
m1=arima(elma_e,order=c(1,0,1),seasonal = list(order = c(0,1,0), period = 7))
acf(m1$residuals,lag.max=28)
pacf(m1$residuals,lag.max=28)
spectrum(m1$residuals)
spectrum(m1$residuals, method = "ar")
spectrum(m1$residuals,kernel("fejer",50,r=2))


m1=arima(elma_e,order=c(1,0,1),seasonal = list(order = c(0,1,1), period = 7))
acf(m1$residuals,lag.max=28)
pacf(m1$residuals,lag.max=28)
tsdiag(m1)
spectrum(m1$residuals)
spectrum(m1$residuals, method = "ar")
spectrum(m1$residuals,kernel("fejer",50,r=2))

for (i in 1:21){
  print(Box.test(m1$residuals, lag = i, type = "Ljung"))  
}

box_m1<-Box.test(m1$residuals, lag = 21, type = "Ljung")


# m11=arima(log(elma), xreg =exo1 ,order=c(1,0,1),seasonal = list(order = c(0,1,1), period = 7))

f_m1=fitted(m1)
ts.plot(elma_e,f_m1,col=1:2)
ff_m1=f_m1+elma_f
ts.plot(log(elma),ff_m1,col=1:2)
ff_m1_er=log(elma)-ff_m1
ts.plot(ff_m1_er)

# tarda mucho
#m_tso <- tso(y = elma_e, cval = 3.5, types = c("AO", "LS", "TC", "SLS"), maxit = 1, discard.method = "bottom-up", tsmethod = "arima", args.tsmethod = list(order = c(1, 0, 1), seasonal = list(order = c(0, 1, 1),period=7))) 


# Preddicci???n

t=seq(1,length(elma_)) # cacula t para todo el periodo incluido el periodo de predicci???n
det_seasp=cos(0*t)
for (j in 1:182) {det_seasp=cbind(det_seasp,cos(2*pi*t*j/365),sin(2*pi*t*j/365))}
exo1p <-cbind(det_seasp,t,t^2)

for_det<-exo1p%*%rho_f #  obtenemos la predicci???n para el modelo de la parte determinista S_1=364

ts.plot(for_det,log(elma_),col=1:2)


for_det<-for_det[4656:5020] # ultimo a???o de la pred parte determinista

predm1<-predict(m1,n.ahead=365) # Pred un a???o hacia adelante modelo m1

predict <- ts(c(rep(NA, length(elma_e)-1),elma_e[length(elma_e)], predm1$pred ), start=c(1994, 1), frequency = 365)
upper <- ts(c(rep (NA, length(elma_e)-1),elma_e[length(elma_e)], predm1$pred+2*predm1$se),start=c(1994, 1), frequency = 365) 
lower <- ts(c(rep (NA, length(elma_e)-1),elma_e[length(elma_e)], predm1$pred-2*predm1$se),start=c(1994, 1), frequency = 365) 
observed <-ts(elma_e, start=c(1994, 1), frequency = 365)

## P l o t o f a c t u a l and f o r e c a s t e d v a l u e s 14
plot(observed , type = "l", ylab = "Actual and predictd values", xlab = "",ylim=c(min(elma_e),max(predm1$pred+2*predm1$se))) 
lines(predict , col = "blue", lty=2)
lines(lower, col = "red",lty = 5) 
lines(upper, col = "red",lty = 5) 



predict <- ts(c(rep(NA, length(elma_2s)/2-1),elma_2s[length(elma_2s)/2], predm1$pred ), start= 1,frequency = 1)
upper <- ts(c(rep (NA, length(elma_2s)/2-1),elma_2s[length(elma_2s)/2], predm1$pred+2*predm1$se),start = 1, frequency = 1) 
lower <- ts(c(rep (NA, length(elma_2s)/2-1),elma_2s[length(elma_2s)/2], predm1$pred-2*predm1$se),start = 1, frequency = 1)
observed <-ts(c(elma_e[4291:4655],rep(NA, length(elma_2s)/2-1)),start = 1, frequency = 1)

## P l o t o f a c t u a l and f o r e c a s t e d v a l u e s 14
plot(observed , type = "l", ylab = "Actual and predictd values", xlab = "",ylim=c(min(predm1$pred-2*predm1$se),max(predm1$pred+2*predm1$se))) 
lines(predict , col = "blue", lty=2)
lines(lower, col = "red",lty = 5) 
lines(upper, col = "red",lty = 5) 

for_totm1<-predm1$pred+for_det # suma de las dos pre

predictm1 <- ts(c(rep(NA, 365),for_totm1), start= 1,frequency = 1)
observed <-ts(log(elma_2s),start = 1, frequency = 1)

ts.plot(observed,predictm1,col=1:2)

# Calculo del ECM y EAM

err_m1<-observed[366:length(observed)]-for_totm1

ECM_m1<-(t(err_m1)%*%err_m1)/365 #ECM 
EAM_m1<-(sum(abs(err_m1)))/365 #EAM

# Ahora con modelo 2 ARIMA(2,0,0)*SARIMA(0,1,1)

m2=arima(elma_e,order=c(2,0,0),seasonal = list(order = c(0,1,1), period = 7))
acf(m2$residuals,lag.max=28)
pacf(m2$residuals,lag.max=28)
tsdiag(m2)
spectrum(m2$residuals)
spectrum(m2$residuals, method = "ar")
spectrum(m2$residuals,kernel("fejer",50,r=2))

for (i in 1:21){
  print(Box.test(m2$residuals, lag = i, type = "Ljung"))  
}

box_m2<-Box.test(m2$residuals, lag = 21, type = "Ljung")


f_m2=fitted(m2)
ts.plot(elma_e,f_m2,col=1:2)
ff_m2=f_m2+elma_f
ts.plot(log(elma),ff_m2,col=1:2)
ff_m2_er=log(elma)-ff_m2
ts.plot(ff_m2_er)


# Preddicci???n

predm2<-predict(m2,n.ahead=365) # Pred un a???o hacia adelante modelo m1

predict <- ts(c(rep(NA, length(elma_e)-1),elma_e[length(elma_e)], predm2$pred ), start=c(1994, 1), frequency = 365)
upper <- ts(c(rep (NA, length(elma_e)-1),elma_e[length(elma_e)], predm2$pred+2*predm2$se),start=c(1994, 1), frequency = 365) 
lower <- ts(c(rep (NA, length(elma_e)-1),elma_e[length(elma_e)], predm2$pred-2*predm2$se),start=c(1994, 1), frequency = 365) 
observed <-ts(elma_e, start=c(1994, 1), frequency = 365)

## P l o t o f a c t u a l and f o r e c a s t e d v a l u e s 14
plot(observed , type = "l", ylab = "Actual and predictd values", xlab = "",ylim=c(min(elma_e),max(predm1$pred+2*predm1$se))) 
lines(predict , col = "blue", lty=2)
lines(lower, col = "red",lty = 5) 
lines(upper, col = "red",lty = 5) 



predict <- ts(c(rep(NA, length(elma_2s)/2-1),elma_2s[length(elma_2s)/2], predm2$pred ), start= 1,frequency = 1)
upper <- ts(c(rep (NA, length(elma_2s)/2-1),elma_2s[length(elma_2s)/2], predm2$pred+2*predm2$se),start = 1, frequency = 1) 
lower <- ts(c(rep (NA, length(elma_2s)/2-1),elma_2s[length(elma_2s)/2], predm2$pred-2*predm2$se),start = 1, frequency = 1)
observed <-ts(c(elma_e[4291:4655],rep(NA, length(elma_2s)/2-1)),start = 1, frequency = 1)

## P l o t o f a c t u a l and f o r e c a s t e d v a l u e s 14
plot(observed , type = "l", ylab = "Actual and predictd values", xlab = "",ylim=c(min(predm1$pred-2*predm1$se),max(predm1$pred+2*predm1$se))) 
lines(predict , col = "blue", lty=2)
lines(lower, col = "red",lty = 5) 
lines(upper, col = "red",lty = 5) 

for_totm2<-predm2$pred+for_det # suma de las dos pre

predictm2 <- ts(c(rep(NA, 365),for_totm2), start= 1,frequency = 1)
observed <-ts(log(elma_2s),start = 1, frequency = 1)

ts.plot(observed,predictm2,col=1:2)

# Calculo del ECM y EAM

err_m2<-observed[366:length(observed)]-for_totm2

ECM_m2<-(t(err_m2)%*%err_m2)/365 #ECM 
EAM_m2<-(sum(abs(err_m2)))/365 #EAM

acf(m2$residuals^2,lag.max=28)
acf(m1$residuals^2,lag.max=28)
