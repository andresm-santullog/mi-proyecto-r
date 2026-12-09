##
## Ejemplo con datos reales: indicadores turísticos de islas
## 
## K-medias y agrupacion jerarquica
## 

dataWN <- read.table("IIT.txt", header=TRUE)
#columna 1 nombre de la isla
#columna 2 indice de turistas/poblacion, usando "el mundo" como base.
#columna 3 indice de ingresos turisticos/pib, usando "el mundo" como base.
#columna 4 es columna 2 estandarizada.
#columna 5 es columna 3 estandarizada.
#columna 6 es un indice de intensidad turistica (basado en 2 y 3).
summary(dataWN)

island <- dataWN[,1]

x <- dataWN[,2:3]
summary(x)
plot(x)

# Aqui usamos k=3, para obtener tres clusters.
km.out <- kmeans(x, 3, nstart = 30)
km.out

plot(x, col = km.out$cluster, cex = 1, pch = 1, lwd = 1)
# ¿Que variable tiene mas peso en la agrupacion?
sd(x[,1]) 
sd(x[,2])
# Si no queremos dar mas peso a una de las variables podemos estandarizar. 
xs <- matrix(c(scale(x1),scale(x2)),nrow=length(x1))
km.out <- kmeans(dataWN[,4:5], 3, nstart = 30)
km.out
plot(dataWN[,4:5], col = km.out$cluster, cex = 1, pch = 1, lwd = 1)


# agrupacion jerarquica
hc.average <- hclust(dist(x), method = "average")
plot(hc.average, labels=island)

#Queremos tener tres cluster aqui tambien. 
hc.cut <- cutree(hc.average, 3)
plot(x, col = hc.cut, cex = 1, pch = 1, lwd = 1)
