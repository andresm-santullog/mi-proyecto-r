###############################################################
# K-MEANS CLUSTERING
# Segmentación mediante aprendizaje no supervisado
###############################################################

# ============================================================
# OBJETIVO DE APRENDIZAJE
# ============================================================

# En muchos problemas empresariales no existe una variable
# objetivo que queramos predecir.
#
# El objetivo es descubrir grupos homogéneos de observaciones
# con características similares.
#
# K-means es uno de los algoritmos de clustering más utilizados.
#
# En este script veremos:
#
# 1. K-means con una variable (1D)
# 2. K-means con dos variables (2D)
# 3. K-means con variables numéricas y categóricas

###############################################################
# PREPARACIÓN DEL ENTORNO
###############################################################

cat("\014") #clear console
rm(list = ls()) # clear environment

library(ggplot2)

###############################################################
# EJEMPLO 1: K-MEANS CON UNA VARIABLE (1D)
###############################################################

# ============================================================
# PROBLEMA
# ============================================================

# Una empresa dispone únicamente de la altura de sus empleados
# y sospecha que existen dos perfiles diferenciados.

set.seed(123)

# Simulamos unos datos en una dimensión, es decir, una variable
# usando la función rnorm()

# ============================================================
# FUNCIÓN rnorm()
# ============================================================

# Sintaxis:
#
# rnorm(n, mean, sd)
#
# n:
# Número de observaciones.
#
# mean:
# Media de la distribución.
#
# sd:
# Desviación típica.

x <- c(
  rnorm(60, mean = 160, sd = 4),
  rnorm(40, mean = 175, sd = 5)
)

df1 <- data.frame(x = x)

str(df1)

# ============================================================
# EXPLORACIÓN DE LOS DATOS
# ============================================================

# ============================================================
# FUNCIÓN ggplot()
# ============================================================

# ggplot(data, aes(...))
#
# data:
# Dataset utilizado.
#
# aes():
# Variables que queremos representar.

ggplot(df1, aes(x = x)) +
  
  # ==========================================================
# FUNCIÓN geom_histogram()
# ==========================================================

# bins:
# Número de barras.
#
# fill:
# Color interior.
#
# color:
# Color del borde.

geom_histogram(
  bins = 20,
  fill = "black",
  color = "white"
) +
  
  labs(
    title = "Distribución de alturas",
    x = "Altura (cm)",
    y = "Frecuencia"
  ) +
  
  theme_minimal()

# ============================================================
# MÉTODO
# ============================================================

# K-means:
#
# 1. Selecciona K centroides iniciales.
# 2. Asigna cada observación al centro más cercano.
# 3. Recalcula los centroides.
# 4. Repite el proceso hasta converger.
#
# El objetivo es minimizar la variabilidad dentro de los grupos.

# ============================================================
# FUNCIÓN kmeans()
# ============================================================

# Sintaxis:
#
# kmeans(x, centers, nstart)
#
# x:
# Datos utilizados.
#
# centers:
# Número de clusters.
#
# nstart:
# Número de inicializaciones aleatorias.
#
# Valores altos suelen producir soluciones más robustas.

k2_1d <- kmeans(
  x = df1$x,
  centers = 2,
  nstart = 25
)

# ============================================================
# RESULTADOS DE K-MEANS
# ============================================================

# Cluster asignado a cada observación

k2_1d$cluster

# Posición de los centroides

k2_1d$centers

# Tamaño de cada cluster

k2_1d$size

# Variabilidad interna total

k2_1d$tot.withinss

df1$cluster <- factor(k2_1d$cluster)

# ============================================================
# MÉTODO DEL CODO
# CÁLCULO PASO A PASO
# ============================================================

# Queremos evaluar distintos valores de K.
#
# WSS = Within Sum of Squares
#
# Cuanto menor es el WSS, más homogéneos son los grupos.

wss_1 <- kmeans(df1$x, centers = 1, nstart = 25)$tot.withinss
wss_2 <- kmeans(df1$x, centers = 2, nstart = 25)$tot.withinss
wss_3 <- kmeans(df1$x, centers = 3, nstart = 25)$tot.withinss
wss_4 <- kmeans(df1$x, centers = 4, nstart = 25)$tot.withinss
wss_5 <- kmeans(df1$x, centers = 5, nstart = 25)$tot.withinss
wss_6 <- kmeans(df1$x, centers = 6, nstart = 25)$tot.withinss
wss_7 <- kmeans(df1$x, centers = 7, nstart = 25)$tot.withinss
wss_8 <- kmeans(df1$x, centers = 8, nstart = 25)$tot.withinss

# ============================================================
# FUNCIÓN data.frame()
# ============================================================

# Permite crear tablas de datos organizadas por columnas.

wss_df <- data.frame(
  K = 1:8,
  WSS = c(
    wss_1, wss_2, wss_3, wss_4,
    wss_5, wss_6, wss_7, wss_8
  )
)

wss_df

# ============================================================
# GRÁFICO DEL CODO (MANUAL)
# ============================================================

ggplot(
  wss_df,
  aes(x = K,
      y = WSS)
) +
  geom_point(size = 2) +
  geom_line() +
  labs(
    title = "Método del codo (cálculo manual)",
    x = "Número de clusters (K)",
    y = "WSS"
  ) +
  theme_minimal()

# ============================================================
# AUTOMATIZACIÓN DEL PROCESO
# ============================================================

# El cálculo anterior genera mucho código repetido.
#
# Podemos automatizar el procedimiento.

# ============================================================
# FUNCIÓN sapply()
# ============================================================

# sapply(X, FUN)
#
# X:
# Elementos sobre los que iterar.
#
# FUN:
# Función que se ejecuta para cada elemento.

ks <- 1:8

wss_para_codo <- function(k){
  
  kmeans(
    df1$x,
    centers = k,
    nstart = 25
  )$tot.withinss
  
}

wss <- sapply(
  ks,
  wss_para_codo
)

df_codo_1d <- data.frame(
  K = ks,
  WSS = wss
)

ggplot(
  df_codo_1d,
  aes(
    x = K,
    y = WSS
  )
) +
  geom_point() +
  geom_line() +
  labs(
    title = "Método del codo (automatizado)",
    x = "Número de clusters",
    y = "WSS"
  ) +
  theme_minimal()

# ============================================================
# VISUALIZACIÓN DE LOS CLUSTERS
# ============================================================

ggplot(df1,
       aes(x = x,
           y = 1,
           color = cluster)) +
  
  geom_point(
    alpha = 0.5,
    size = 3
  ) +
  
  geom_point(
    data = data.frame(x = k2_1d$centers),
    aes(x = x, y = 1),
    shape = 4,
    size = 5,
    color = "black"
  ) +
  
  labs(
    title = "K-means en 1D (K = 2)",
    x = "Altura",
    y = NULL,
    color = "Cluster"
  ) +
  
  theme_minimal() +
  
  theme(
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank()
  )

# ============================================================
# INTERPRETACIÓN
# ============================================================

# El algoritmo detecta automáticamente dos grupos con
# perfiles de altura diferentes.

###############################################################
# EJEMPLO 2: K-MEANS CON DOS VARIABLES (2D)
###############################################################

# ============================================================
# PROBLEMA
# ============================================================

# Queremos segmentar clientes usando dos características.

# Simulamos datos en dos dimensiones, es decir, dos variables.

set.seed(2)

X <- rbind(
  
  cbind(
    rnorm(50, 0, 0.4),
    rnorm(50, 0, 0.4)
  ),
  
  cbind(
    rnorm(50, 3, 0.5),
    rnorm(50, 3, 0.5)
  ),
  
  cbind(
    rnorm(50, 0, 0.5),
    rnorm(50, 3, 0.4)
  )
  
)

df2 <- data.frame(
  x1 = X[,1],
  x2 = X[,2]
)

ggplot(df2,
       aes(x = x1,
           y = x2)) +
  geom_point(
    color = "grey40",
    alpha = 0.8
  ) +
  labs(
    title = "Datos simulados (2D)",
    x = "x1",
    y = "x2"
  ) +
  theme_minimal()

# ============================================================
# K-MEANS
# ============================================================

k3 <- kmeans(
  df2,
  centers = 3,
  nstart = 50
)

df2$cluster <- factor(k3$cluster)

k3$centers
k3$size

# ============================================================
# MÉTODO DEL CODO
# ============================================================

# Utilizamos una versión automatizada porque ya hemos
# entendido el procedimiento manual.

ks <- 1:10

wss_2d <- sapply(
  ks,
  function(k){
    
    kmeans(
      df2,
      centers = k,
      nstart = 25
    )$tot.withinss
    
  }
)

df_codo_2d <- data.frame(
  K = ks,
  WSS = wss_2d
)

ggplot(df_codo_2d,
       aes(K, WSS)) +
  geom_point() +
  geom_line() +
  labs(
    title = "Método del codo (2D)",
    x = "Número de clusters",
    y = "WSS"
  ) +
  theme_minimal()

# ============================================================
# VISUALIZACIÓN
# ============================================================

centros_2d <- as.data.frame(k3$centers)

centros_2d$cluster <- factor(
  1:nrow(centros_2d)
)

ggplot(df2,
       aes(x1,
           x2,
           color = cluster)) +
  
  geom_point(alpha = 0.85) +
  
  geom_point(
    data = centros_2d,
    aes(x1, x2),
    color = "black",
    shape = 8,
    size = 4
  ) +
  
  labs(
    title = "K-means con K = 3",
    x = "x1",
    y = "x2"
  ) +
  
  theme_minimal()

# ============================================================
# INTERPRETACIÓN
# ============================================================

# Cada cluster representa un posible segmento de clientes
# con comportamientos similares.

###############################################################
# EJEMPLO 3: VARIABLES NUMÉRICAS Y CATEGÓRICAS
###############################################################

# ============================================================
# PROBLEMA
# ============================================================

# Queremos segmentar clientes utilizando:
#
# - ingreso
# - edad
# - segmento comercial (A, B o C)

# Simulamos datos en tres dimensiones.
# ALERTA: Tenemos diferentes clases de variables y diferentes escalas 

set.seed(33)

n <- 80

g1 <- data.frame(
  ingreso = rnorm(n, 40000, 3000),
  edad = rnorm(n, 30, 4),
  segmento = sample(c("A","B","C"),
                    n,
                    replace = TRUE,
                    prob = c(0.95,0.04,0.01))
)

g2 <- data.frame(
  ingreso = rnorm(n, 50000, 2200),
  edad = rnorm(n, 40, 4),
  segmento = sample(c("A","B","C"),
                    n,
                    replace = TRUE,
                    prob = c(0.03,0.94,0.03))
)

g3 <- data.frame(
  ingreso = rnorm(n, 60000, 3500),
  edad = rnorm(n, 50, 5),
  segmento = sample(c("A","B","C"),
                    n,
                    replace = TRUE,
                    prob = c(0.02,0.05,0.93))
)

df3 <- rbind(g1, g2, g3)

# ============================================================
# PREPARACIÓN DE LOS DATOS
# ============================================================

# ============================================================
# FUNCIÓN scale()
# ============================================================

# Estandariza las variables:
#
# media = 0
# desviación típica = 1

num_cols <- c("ingreso", "edad")

X_num_scaled <- scale(
  df3[, num_cols]
)

# ============================================================
# FUNCIÓN model.matrix()
# ============================================================

# Convierte variables categóricas en variables dummy.

X_cat_dum <- model.matrix(
  ~ segmento - 1,
  data = df3
)

head(X_cat_dum)

# ============================================================
# MATRIZ FINAL
# ============================================================

X3 <- cbind(
  X_num_scaled,
  X_cat_dum
)

# ============================================================
# MÉTODO DEL CODO
# ============================================================

ks <- 1:8

wss_3v <- sapply(
  ks,
  function(k){
    
    kmeans(
      X3,
      centers = k,
      nstart = 50
    )$tot.withinss
    
  }
)

df_codo_3v <- data.frame(
  K = ks,
  WSS = wss_3v
)

ggplot(df_codo_3v,
       aes(K, WSS)) +
  geom_point(size = 2) +
  geom_line() +
  geom_vline(
    xintercept = 3,
    color = "firebrick",
    linetype = "dashed"
  ) +
  labs(
    title = "Método del codo (datos mixtos)",
    x = "Número de clusters",
    y = "WSS"
  ) +
  theme_minimal()

# ============================================================
# K-MEANS
# ============================================================

k3_mix <- kmeans(
  X3,
  centers = 3,
  nstart = 50
)

df3$cluster <- factor(
  k3_mix$cluster
)

# ============================================================
# INTERPRETACIÓN DE CENTROIDES
# ============================================================

centros <- data.frame(
  k3_mix$centers
)

centros

# ¿Qué significan estos valores? Están transformados!
# Debemos devolver los centroides a su escala original:

centros$ingreso <-
  centros$ingreso * sd(df3$ingreso) +
  mean(df3$ingreso)

centros$edad <-
  centros$edad * sd(df3$edad) +
  mean(df3$edad)

centros

# Proporción media de cada categoría

centros_cat_prop <- centros[
  ,
  colnames(X_cat_dum),
  drop = FALSE
]

centros_resumen <- data.frame(centros_cat_prop)
centros_resumen

table(
  df3$segmento,
  df3$cluster
)

# ============================================================
# PCA PARA VISUALIZAR LOS CLUSTERS (esto lo veremos dentro de unos días)
# ============================================================

# ============================================================
# FUNCIÓN prcomp()
# ============================================================

# Permite realizar un análisis de componentes principales.
#
# Reduce la dimensionalidad de los datos para poder
# representarlos gráficamente.

pca3 <- prcomp(
  X3,
  center = TRUE,
  scale. = FALSE
)

scores <- as.data.frame(
  pca3$x[,1:2]
)

colnames(scores) <- c(
  "PC1",
  "PC2"
)

scores$cluster <- df3$cluster

centros_pca <- as.data.frame(
  predict(
    pca3,
    newdata = k3_mix$centers
  )[,1:2]
)

colnames(centros_pca) <- c(
  "PC1",
  "PC2"
)

ggplot(
  scores,
  aes(
    PC1,
    PC2,
    color = cluster
  )
) +
  
  geom_point(alpha = 0.8) +
  
  geom_point(
    data = centros_pca,
    aes(PC1, PC2),
    color = "black",
    shape = 8,
    size = 4
  ) +
  
  labs(
    title = "K-means: proyección PCA",
    x = "PC1",
    y = "PC2"
  ) +
  
  theme_minimal()

###############################################################
# CONCLUSIONES
###############################################################

# PROBLEMA
# Encontrar grupos homogéneos sin disponer de una variable
# objetivo.

# MÉTODO
# K-means minimiza la variabilidad interna de los clusters.

# IMPLEMENTACIÓN
# - Elegimos un número de clusters K.
# - Escalamos variables numéricas cuando sea necesario.
# - Transformamos variables categóricas mediante dummies.
# - Utilizamos el método del codo para elegir K.

# INTERPRETACIÓN
# Cada cluster representa un segmento potencial de clientes,
# empleados o productos sobre el que pueden diseñarse
# estrategias diferenciadas.

