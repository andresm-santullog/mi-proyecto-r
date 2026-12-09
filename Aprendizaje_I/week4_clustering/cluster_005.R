library(kernlab)
data(spirals)
summary(spirals)

hc.average = hclust(dist(spirals), method = "average")
plot(hc.average)
hc.cut = cutree(hc.average, 2)
plot(spirals, col = hc.cut, cex = 1, pch = 1, lwd = 1)

?specc
sc <- specc(spirals, centers = 2)
plot(spirals, pch = (23-2*sc))
