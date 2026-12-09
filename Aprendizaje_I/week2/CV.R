rm(list = ls())
require(ISLR)
#install.packages("ISLR")
setwd("~/Coding/UIB/Aprendizaje_I/week2")

Auto <- read.csv("Auto.csv", header=T, na.strings ="?")
str(Auto)
Auto <- na.omit(Auto)
attach(Auto)
plot(mpg~horsepower, data=Auto)
########################################
### Metodo de Conjunto de Validacion ###
########################################
set.seed(1)
## Vamos a repartir el conjunto de observaciones en dos mitades con 196 observaciones cada una
?sample
train = sample(392, 196, replace=FALSE)
## Utilizamos la restriccion de subconjunto en "lm()" para ajustar una 
## regresion utilizando solamente las obs. de entrenamiento
lm.fit = lm(mpg~horsepower, data = Auto, subset = train)
plot(mpg~horsepower, data = Auto[train,], cex=0.5)
abline(lm.fit, col="blue")
## Ahora utilizamos "predict" para estimar la respuesta para las 392 observaciones 
## y "mean" para calcular el MSE de la muestra de validacion "[-train]"
mean((mpg-predict(lm.fit, Auto))[-train]^2)
## Podemos utilizar "poly" para estimar el error de prueba para las regresiones 
## polinomicas y cubicas
lm.fit2=lm(mpg~poly(horsepower,2),data=Auto,subset=train) # modelo cuadratico
mean((mpg-predict(lm.fit2,Auto))[-train]^2)
points(horsepower[train], predict(lm.fit2,Auto)[train], col="red", cex=0.5)
## Reg Cubica
lm.fit3=lm(mpg~poly(horsepower,3),data=Auto,subset=train)
mean((mpg-predict(lm.fit3,Auto))[-train]^2)

## Reg secreta
hp_=1/horsepower
lm.fit4=lm(mpg~poly(hp_,1),data=Auto,subset=train)

plot(mpg~horsepower, data = Auto[train,], cex=0.5)
abline(lm.fit4, col="blue")

mean((mpg-predict(lm.fit4,Auto))[-train]^2)

## Si elegimos otro conjunto de entrenamiento, obtendremos errores distintos en 
## el conjunto de validacion
set.seed(3)
train = sample(392,196)
lm.fit = lm(mpg~horsepower, data = Auto, subset= train)
mean((mpg-predict(lm.fit,Auto))[-train]^2)
lm.fit2=lm(mpg~poly(horsepower ,2),data=Auto,subset=train)
mean((mpg-predict(lm.fit2,Auto))[-train]^2)
lm.fit3=lm(mpg~poly(horsepower ,3),data=Auto,subset=train)
mean((mpg-predict(lm.fit3,Auto))[-train]^2)
## Los resultados son consistentes: el modelo cuadratico posee el menor error de prueba

##################################
### Validacion Cruzada K-Veces ###
##################################
?glm
## Vamos a utilizar el "glm" en lugar del "lm" porque el "glm" puede ser usado 
## en Validacion Cruzada por medio de "cv.glm"
glm.fit=glm(mpg~horsepower, data=Auto)
coef(glm.fit)
lm.fit=lm(mpg~horsepower, data=Auto)
coef(lm.fit)
## La funcion "cv.glm" es parte de la library "boot"
require(boot)
?cv.glm
## Cross-Validation Prediction Error - LOOCV
glm.fit=glm(mpg~horsepower, data=Auto)
cv.err=cv.glm(Auto, glm.fit)
cv.err$delta ## LOOCV por defecto
cv.glm(Auto, glm.fit, K=10)$delta


## Vamos a crear una funcion para utilizar la formula directa en modelos lineales
loocv <- function(fit){
  h <- lm.influence(fit)$h
  mean((residuals(fit)/(1-h))^2)
}

## Ahora la probamos
loocv(glm.fit)

## Vamos a ajustar polinomios de distintos ordenes (degrees) y aplicar el LOOCV
cv.error=rep(0,5)
degree=1:5
for(d in degree){
  glm.fit=glm(mpg~poly(horsepower,d), data=Auto)
  cv.error[d]=loocv(glm.fit)
}
cv.error
plot(degree,cv.error,type="b")

## Validacion Cruzada 10-Veces
## La funcion "cv.glm" puede ser utilizada para la validacion cruzada de K-Veces

cv.error10=rep(0,5)
for(d in degree){
  glm.fit=glm(mpg~poly(horsepower,d), data=Auto)
  cv.error10[d]=cv.glm(Auto,glm.fit,K=10)$delta[1]
}
cv.error10
plot(1:5, cv.error10, xlab="Orden", ylab="Error de Validacion Cruzada 10-Veces", 
     type="b", pch=20, lwd=2,  ylim=c(18, 25))



min.point = min(cv.error10)
sd.points = sd(cv.error10)
abline(h=min.point + 0.2 * sd.points, col="red", lty="dashed")
abline(h=min.point - 0.2 * sd.points, col="red", lty="dashed")
legend("topright", "Lineas de 0.2-desviaciones tipicas", lty="dashed", col="red")



