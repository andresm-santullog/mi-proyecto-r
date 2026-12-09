##
## Simulacion: 2 variables y 4 grupos 
## 
## K-medias y agrupacion jerarquica
## 

rm(list = ls())
set.seed(101)
n <- 100
x <- matrix(rnorm(100 * 2), n, 2) # 100 observaciones de 2 variables N(0,1) independientes
xmean <- matrix(rnorm(8, sd = 4), 4, 2) # generamos las medias de los 4 grupos
xmean
which <- sample(1:4, n, replace = TRUE) # repartimos al azar las observaciones en 4 grupos
x <- x + xmean[which, ] # asignamos las medias de grupo a cada observación
plot(x, col = which, pch = 19)



##
## K-means
##
?kmeans

#Intentamos con k=3,..,5.
km.out.3 <- kmeans(x, 3, nstart = 15)
km.out.3
km.out.3$totss==(km.out.3$tot.withinss+km.out.3$betweenss) # descomposición de la variación total
km.out.3$tot.withinss

km.out.3$totss
km.out.3$withinss
km.out.3$betweenss

km.out.4 <- kmeans(x, 4, nstart = 15)
km.out.4
xmean
km.out.4$centers
km.out.4$tot.withinss

(km.out.3$tot.withinss-km.out.4$tot.withinss)/(km.out.4$tot.withinss/(n-4)) # Hartigan

km.out.5 <- kmeans(x, 5, nstart = 15)
km.out.5
km.out.5$tot.withinss
(km.out.4$tot.withinss-km.out.5$tot.withinss)/(km.out.5$tot.withinss/(n-5)) # Hartigan

km.out.6 <- kmeans (x,6,nstart=15)
km.out.6
km.out.6$tot.withinss
(km.out.5$tot.withinss-km.out.6$tot.withinss)/(km.out.6$tot.withinss/(n-6)) # Hartigan


cbind(K=c(3,4,5,6), B_VT=c(km.out.3$betweenss/km.out.3$totss, 
                         km.out.4$betweenss/km.out.4$totss, 
                         km.out.5$betweenss/km.out.5$totss,
                         km.out.6$betweenss/km.out.6$totss))

# Usamos k=4.
plot(x, col = km.out.4$cluster, cex = 2, pch = 1, lwd = 2)
# Ya que conocemos el grupo correcto podemos mostrarlo en el grafico.
points(x, col = which, pch = 19)

# matriz de confusiones
table(which, km.out.4$cluster)


##
## Agrupacion jerarquica
##
?hclust
?dist
dist(x[1:8,]) # distancias euclideas entre las 8 primeras observaciones

#Probamos hclust, con diferentes tipos de enlace 
hc.complete = hclust(dist(x), method = "complete")
plot(hc.complete)
names(hc.complete)
hc.complete$merge # orden en que se han producido las fusiones. Un valor negativo
                  # indica las observaciones individuales que se fusionan; un valor 
                  # positivo indica que se fusiona con un grupo
hc.complete$height # valor de la distancia en la fusión
hc.complete$order # permutacion de las filas de las observaciones para grafico sin ramas que se crucen


hc.average = hclust(dist(x), method = "average")
plot(hc.average)

hc.single = hclust(dist(x), method = "single")
plot(hc.single)

hc.centroid = hclust(dist(x), method = "centroid")
plot(hc.centroid) # vemos aparecer "inversiones"

hc.ward = hclust(dist(x), method = "ward")
plot(hc.ward)

# Ya que conocemos el grupo correcto podemos comprobar que tipo de enlace funciona mejor.
?cutree
hc.cut = cutree(hc.average, 4)
hc.cut
table(hc.cut, which)
# dentrograma con la respuesta correcta. 
plot(hc.average, labels = which)

# con el metodo "complete"
hc.cut = cutree(hc.complete, 4)
table(hc.cut, which)
plot(hc.complete, labels = which)

# con el metodo "ward"
hc.cut = cutree(hc.ward, 4)
table(hc.cut, which)
plot(hc.ward, labels = which)

#Y comprobamos k-media clustering tambien.
table(km.out.4$cluster, which)

#
# Coeficiente aglomerativo
#
require(cluster)
agnes(dist(x), method = "average")$ac
agnes(dist(x), method = "complete")$ac
agnes(dist(x), method = "single")$ac
agnes(dist(x), method = "ward")$ac

#
# Disimilitud en correlaciones entre observaciones (min 3 variables)
#
xx <- matrix(rnorm (30*3), ncol = 3)
dd <- as.dist(1-cor(t(xx)))
plot(hclust(dd, method = "complete"), main="Correlation-Based Distance", xlab="", sub ="")





