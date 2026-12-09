rm(list = ls())
dat <- read.table("MODIS2010.txt", header=TRUE)

# Data de Modis basado en imagenes de satelite. data from Ulianópolis, on the 
#     North-Eastern part of the state of Pará, Legal Amazon
# vcf: Vegetation Continuous Fields. Target variable. Percentage of tree cover
# ndvi: measures the density of green vegetation. The values of NDVI are 
#       restricted between -1 and 1. Negative values of NDVI correspond to 
#       water, values close to zero mean barren areas of rock, low positive 
#       values represent shrub and grassland, while high positive values 
#       correspond to tropical rainforests 
# leaf: Leaf area index is defined as one-sided green leaf area per unit ground 
#       area in broadleaf canopies. Dimensionless measure 
# albedo: dimensionless ratio of the radiant energy scattered away by a surface 
#       to that received

summary(dat) # tienen varianzas muy diferentes
y <- scale(dat[,1])
x1 <- scale(dat[,2])
x2 <- scale(dat[,3])
x3 <- scale(dat[,4])

plot(dat)
# Con las imagenes de satelite es dificil distinguir dos grupos. 
x <- matrix(c(x1, x2, x3), nrow=length(x1))
summary(x)

plot(x2, y)
help(spline)
help(smooth.spline)
# Usamos smoothing spline para estudiar la relacion entre vcf y leaf.
fit <- smooth.spline(x2, y, df = 22)
fit <- smooth.spline(x2, y, cv = TRUE)
lines(fit, col = "red", lwd = 2)
# Aparece un tramo con derivada negativa; no hay comportamiento monótono
# Da la impression que debe haber dos funciones diferentes para dos grupos diferentes.
# Vamos a intentar separar los grupos y permetir dos funciones. 

km.out <- kmeans(x, 2, nstart = 15)
km.out
plot(x1, x2, col = km.out$cluster, cex = 1, pch = 1, lwd = 1)
# No hemos conseguido separar los grupos correctamente.
plot(x2, y, col= km.out$cluster, cex = 1, pch = 1, lwd = 1)

# Seguimos intentando...
hc.complete <- hclust(dist(x), method = "complete")
hc.cut <- cutree(hc.complete, 2)
plot(x, col = hc.cut, cex = 1, pch = 1, lwd = 1)
plot(x2, y, col= hc.cut, cex = 1, pch = 1, lwd = 1)

hc.single <- hclust(dist(x), method = "single")
hc.cut <- cutree(hc.single, 2)
plot(x, col = hc.cut, cex = 1, pch = 1, lwd = 1)
plot(x2, y, col= hc.cut, cex = 1, pch = 1, lwd = 1)

hc.average <- hclust(dist(x), method = "average")
hc.cut <- cutree(hc.average, 2)
plot(x, col = hc.cut, cex = 1, pch = 1, lwd = 1)
plot(x2, y, col= hc.cut, cex = 1, pch = 1, lwd = 1)

hc.centroid <- hclust(dist(x), method = "centroid")
hc.cut <- cutree(hc.centroid, 2)
plot(x, col = hc.cut, cex = 1, pch = 1, lwd = 1)
plot(x2, y, col= hc.cut, cex = 1, pch = 1, lwd = 1)

hc.ward <- hclust(dist(x), method = "ward")
hc.cut <- cutree(hc.ward, 2)
plot(x, col = hc.cut, cex = 1, pch = 1, lwd = 1)
plot(x2, y, col= hc.cut, cex = 1, pch = 1, lwd = 1)

hc.median <- hclust(dist(x), method = "median")
hc.cut <- cutree(hc.median, 2)
plot(x, col = hc.cut, cex = 1, pch = 1, lwd = 1)
plot(x2, y, col= hc.cut, cex = 1, pch = 1, lwd = 1)

dd <- as.dist(1-cor(t(x)))
hc.corr <- hclust(dd, method = "average")
hc.cut <- cutree(hc.corr, 2)
plot(x, col = hc.cut, cex = 1, pch = 1, lwd = 1)
plot(x2, y, col= hc.cut, cex = 1, pch = 1, lwd = 1)

# Sin exito...!

# Spectral clustering 1.
# source("https://bioconductor.org/biocLite.R")
# biocLite("SamSPECTRAL")

"https://bioconductor.org/install/"

if (!requireNamespace("BiocManager", quietly = TRUE))
  install.packages("BiocManager")
BiocManager::install()
BiocManager::install(c("SamSPECTRAL"))

library(SamSPECTRAL)
set.seed(123)

?SamSPECTRAL
# Output <- SamSPECTRAL(full,dimension=c(1,2,3),normal.sigma = 200,separation.factor = 0.6)
# plot(full, pch='.', col= Output)

Output <- SamSPECTRAL(x,dimension=c(1,2,3),normal.sigma =200,separation.factor = 0.5)
plot(x, pch='.', col= Output)
# Requiere un poco de tiempo...
#... pero el resultado parece mucho mejor. 
plot(x1, x2, col= Output, cex = 1, pch = 1, lwd = 1)
plot(x2, y, col= Output, cex = 1, pch = 1, lwd = 1)
#Hay algunos parametros que se pueden cambiar...
Output <- SamSPECTRAL(x,dimension=c(1,2,3),number.of.clusters = 2,normal.sigma = 200,separation.factor = 0.7)
plot(x, pch='.', col= Output)
plot(x2, y, col= Output, cex = 1, pch = '.', lwd = 1)
summary(Output)

# Vamos a comparar los modelos...
fit0 = smooth.spline(x2, y, cv = TRUE)
plot(x2, y)
lines(fit0, col = "green", lwd = 2)
# Separamos los grupos que hemos encontrado con spectral clustering.
xsub1 <- subset(x2, Output == 1)
ysub1 <- subset(y, Output == 1)
fit1 = smooth.spline(xsub1, ysub1, cv = TRUE)

# Aqui tenemos uno de los grupos...
plot(xsub1, ysub1)
lines(fit1, col = "blue", lwd = 2)

xsub2 <- subset(x2, Output == 2)
ysub2 <- subset(y, Output == 2)
fit2 = smooth.spline(xsub2, ysub2, cv = TRUE)
#Aqui tenemos el otro de los grupos...
plot(xsub2, ysub2)
lines(fit2, col = "red", lwd = 2)

# Aqui tenemos todo en el mismo grafico...
plot(x2, y)
lines(fit1, col = "blue", lwd = 2)
lines(fit2, col = "red", lwd = 2)
lines(fit0, col = "green", lwd = 2)
# Separar los grupos muestra que la parte con derivada negativa en la funcion 
# provenia de que habiamos identificado los dos grupos


# Spectral clustering 2.
library(kernlab)
sc <- specc(x, centers = 2) # muy lento
plot(x2, y, col = sc@.Data, cex = 1, pch = 1, lwd = 1)
