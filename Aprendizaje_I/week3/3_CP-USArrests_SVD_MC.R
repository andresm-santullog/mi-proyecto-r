## Componentes princpipales:
##    Despomposicion espectral y SVD
##    Reconstruccion matriz X

rm(list = ls())
USArrests
states <- row.names(USArrests)
x <- as.matrix(USArrests)
m <- as.matrix(apply(USArrests, 2, mean))
apply(USArrests, 2, sd)
cor(USArrests)

# estandarizando
x.sd <- as.data.frame(lapply(USArrests, function(x) (x - mean(x))/(sd(x))))
row.names(x.sd) <- row.names(USArrests)
S.sd <- t(as.matrix(x.sd))%*%as.matrix(x.sd)/nrow(as.matrix(x.sd))
colMeans(x.sd)
cp <- eigen(S.sd) 
cp   # valores y vectores propios

cp.r <- prcomp(x, scale. = T)  # funcion de R para CP
cp.r$rotation
cp.r$sdev^2

z1 <- as.matrix(x.sd)%*%as.matrix(cp$vectors[,1])
z1[1:10]
cp.r$x[1:10,1]

# sin estandarizar
S <- t(x)%*%x/nrow(x)-m%*%t(m)  
eigen(S) 


# SVD
svd.x.sd <- svd(data.matrix(scale(USArrests)))
names(svd.x.sd)
(as.matrix(svd.x.sd$u)%*%diag(svd.x.sd$d,ncol=4,nrow=4)%*%t(svd.x.sd$v))[1:5,]
x.sd[1:5,]
round(svd.x.sd$v, 3) # vectores singulares por la derecha coinciden con matríz de cargas
round(cp$vectors, 3)
round(cp$values, 3)
round((svd.x.sd$d)^2/50, 3) # recumeramos valores propios a partir de los singulares
# para los scores
(svd.x.sd$u*svd.x.sd$d)[1:10] #  vectores singulares por la izquierda "estandarizados" 
                      # coinciden con scores
cp.r$x[1:10]



# reconstrucción de la matriz de datos (estandarizada)
x.sd.r <- as.matrix(cp.r$x)%*%as.matrix(t(cp.r$rotation))
x.sd.r[1:10,]
x.sd[1:10,] # originales estandarizados
   # sin estandarizar
x.sd.r%*%diag(cp.r$scale) + matrix(cp.r$center,ncol=4,nrow=1)%x%matrix(1,ncol=1,nrow=50)
USArrests

m <- 1 # reteniendo 1 dimension
x.sd.r <- as.matrix(cp.r$x[,1:m])%*%as.matrix(t(cp.r$rotation[,1:m]))
x.sd.r[1:10,]
x.sd[1:10,]

m <- 2 # reteniendo 2 dimensiones
x.sd.r <- as.matrix(cp.r$x[,1:m])%*%as.matrix(t(cp.r$rotation[,1:m]))
x.sd.r[1:10,]
x.sd[1:10,]
cor(x.sd.r, x.sd)

m <- 3 # reteniendo 3 dimensiones
x.sd.r <- as.matrix(cp.r$x[,1:m])%*%as.matrix(t(cp.r$rotation[,1:m]))
x.sd.r[1:10,]
x.sd[1:10,]
cor(x.sd.r, x.sd)

# funcion para reconstruir matriz X
fit.svd <- function(x, m = 1) {
  svdob <- svd(x)
  x.r <- with(svdob, u[, 1:m, drop = FALSE] %*%
         (d[1:m] * t(v[, 1:m, drop = FALSE]))
  )
  return(x.r)
}

fit.svd(x, m = 2)
  
###############################
# estimacion de valores missing
###############################
# creamos missing
nomit <- 10 
set.seed(15)
ina <- sample(seq(50), nomit)
inb <- sample(1:4, nomit, replace = TRUE)
Xna <- x
index.na <- cbind(ina, inb)
Xna[index.na] <- NA
Xna
# incicializamos algoritmo
thresh <- 1e-7
rel_err <- 1
iter <- 0
ismiss <- is.na(Xna)
ismiss
Xhat <- Xna
xbar <- colMeans(Xna, na.rm = TRUE)
Xhat[index.na] <- xbar[inb]
Xhat
mssold <- mean((scale(Xna, xbar, FALSE)[!ismiss])^2) # error cuadratico inicial
mss0 <- mean(Xna[!ismiss]^2) # para que criterio de convergencia sea en terminos erlativos
m <- 2
# iteramos hasta converger
while(rel_err > thresh) {
  iter <- iter + 1
  # Step 2(a)
  Xapp <- fit.svd(Xhat, m = m)
  # Step 2(b)
  Xhat[ismiss] <- Xapp[ismiss]
  # Step 2(c)
  mss <- mean(((Xna - Xapp)[!ismiss])^2)
  rel_err <- (mssold - mss) / mss0
  mssold <- mss
  cat("Iter:", iter, "MSS:", mss,
      "Rel. Err:", rel_err, "\n")
}

cor(Xapp[ismiss], x[ismiss])

cbind(Xapp[ismiss],x[ismiss])






# alternativa para reconstruir matriz
recons.x <- function(x, m = 1) {
  cp <- prcomp(x, scale. = T)
  x.sd.r <- as.matrix(cp$x[,1:m])%*%as.matrix(t(cp$rotation[,1:m]))
  # reescalamos
  x.r <- x.sd.r%*%diag(cp.r$scale) +
    matrix(cp$center,ncol=4,nrow=1)%x%matrix(1,ncol=1,nrow=50)
  return(x.r)
}
recons.x(x, m = 2)
fit.svd(x, m = 2)