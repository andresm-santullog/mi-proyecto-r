####################################################################################################
### MRLS: ###
####################################################################################################
rm(list=ls())
cat("\014") ## limpia la pantalla del R

## Define el directorio de trabajo
setwd("C:/R_Proyectos/Fonaments/W3_OLS")
## Carga los datos
turismo <- read.csv2("Datos Turismo.csv", dec = ".")
attach(turismo)
## Ejercicio 1
## a)
?lm
m1 = lm(log_llegadas~estpol,data=turismo)
summary(m1)

#respuesta: tiene el signo esperado, pero es muy reducido su coeficiente y por tanto la variable no es significativa
#la estabilidad politica no es una buena variable para explicar las llegadas de turistas a un pais determinado.
#la fiabilidad depende de si la variable depende de otros factores que si se incluyen en el termino de error, o si los datos fueron recogidos de manera imprecisa. recogen realmente la estabilidad politica u otra cosa?


## b) Bondad de ajuste (R2)
# La bondad de ajuste vemos que es muy pequeñita, ajusta poquísimo a los datos.
#el RSS (EER) es 1 coma 909, 1.909; el error estándar de los residuos EER es 1.909^2 = S^2.


## c)
#Coef de estpol
#según los datos no son importantes siempre y cuando asumamos que no tienen correlación con el termino de perturbacion. 
# en caso contrario, podrían explicar parte de las llegadas.
#como la variable dep está en logaritmos, un cambio en una unidad de la independiente (no-log) es un cambio porcentual en la var dependiente. Dicho cambio porcentual tiene la siguiente manera de funcionar:
# 1 punto más de estabilidad politica, haría que se redujera un ~0.65%. Pero esto no es muy coherente, el signo no es lo que se espera. Cuanto más estabilidad más lógico es que llegue gente!!!


#p-valor contraste significatividad
# El contraste nos da un p valor enorme. La variable por sí sola no es significativa.



## Errores estándar robustos a heterocedasticidad
#install.packages(c("sandwich", "lmtest"))
library(sandwich)
library(lmtest)
 # test de heterocedasticidad de Breusch-Pagan



# Estimación de los errores estándar robustos a heterocedasticidad:


## Ejercicio 2

#a) regresion
m2 = lm(log_pib~log_llegadas, turismo)
summary(m2)
res2=summary(m2)
res2$coefficients[2,1] #beta1 de log_llegadas para log_pib
# ans.
# El coef de llegadas es positivo, un mayor num de llegadas esta correlacionado positivamente con un mayor pib. En este caso los dos están en incrementos porcentuales, por lo que un 1% mas de llegadas aumenta el pib un beta % (1.04308%) más de pib.

# b)contraste signif del coef de llegadas al 1%. el turismo afecta?
# aquí para usar el contraste simplemente comparamos el t ratio con otro valor critico un poco menos cercano a 0, ya que aumentara el area donde no rechazamos que sea insignificativo
# el nuevo valor critico usado sería t al alpha = 1% con 148 grados de libertad
# el valor critico es una perra de calcular. hay que ir a la tabla no? pues el R lo hara por nosotros

# c)
# guardamos res2$coefficients[2,1] como beta1 gorro
b1 <- res2$coefficients[2,1]
sd_b1 <- res2$coefficients[2,2]

tratio_1 = (b1-1)/sd_b1
t=tratio_1

# valorcritico o pvalor?

gl = res2$df[2]

pvalor_1=pt(t,df=gl,lower.tail = FALSE)

# El pvalor no rechaza la nula

# d) El R2 por ciento es la variabilidad (de la dependendiente, log_pib) explicada por el modelo.
# En este caso el modelo es mirar si lo explicaba la otra variable, log_llegadas.
res2$r.squared

# e) intervalo de conf del 95% (alpha 5%) del coef beta 1.



#2.61 será el valor bilateral.
# miramos a ver si el tratio de nuestro beta es mayor o menor a éste.
res2$coefficients
res2$coefficients[2,3]>qt(1-0.01/2, df = 148)
# Como el tratio es mayor (al ser positivo) que nuestro valor critico, se rechaza la nula y el beta es significativo al 1% segun la muestra.
#estas cosas raras del tratio no son necesarias teniendo el pvalor, pero es bueno hacer el ejercicio.

## c)

## d)

## e)




## f) predicción x=15
new.x<-data.frame(log_llegadas=15)
predict(m2, newdata=new.x)
## g)
new.y<-data.frame(log_llegadas=log_llegadas[13])
predict(m2, newdata=new.y,interval = "prediction", level=.90)
## h)


# TEST DE HETEROCEDASTICIDAD DE BREUSCH-PAGAN -BP- Y 
# LUEGO USAR ERRORES ROBUSTOS DE MR. WHITE

bptest(m1)

#dato aparte: wooldridge da mas info sobre el BP

# Ojo: nos interesa el pvalor. si es menor a 5%, se rechaza la
# nula y hay heterocedasticidad con un 95% de confianza de que no 
# fallamos al decir esto.

# como nos devuelve heterocedasticidad, tenemos que corregir 
# los errores gordos estos con lo que nos dice mr white

#mr white's robust errors :

summary(m1)
coeftest(m1, vcov=vcovHC(m1,type="HC1"))
coeftest(m2, vcov=vcovHC(m2,type="HC1"))


#EJERCICIO 3
 
# a)

# b)

# c)

# d)

# e)

# f)

# g)

# h)







