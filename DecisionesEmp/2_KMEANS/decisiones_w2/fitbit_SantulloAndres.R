#limpieza consola y entorno
rm(list = ls())
cat("\014")


# importamos datos. me tomo la libertad de establecer los id's como caracteres 
# y la fecha en formato Date

library(readr)

act_diaria <- read_csv("dailyActivity_merged.csv",
  col_types = cols(Id = col_character(),
    ActivityDate = col_date(format = "%m/%d/%Y")))

# View(act_diaria)

anyNA(act_diaria) # no hay NAs

summary(act_diaria)
names(act_diaria)

#kmeans columns

datos_kmeans <- scale(act_diaria[, 3:15])

#kmeans

k2_totalsteps <- kmeans(
  x = datos_kmeans[,1],
  centers = 2,
  nstart = 100
)

library(ggplot2)

ggplot(act_diaria, aes(x = TotalSteps)) +
  geom_histogram(bins = 30, fill = "steelblue", color = "white") +
  labs(
    title = "Distribución de pasos diarios",
    x = "Pasos diarios",
    y = "Número de registros"
  ) +
  theme_minimal()
#totalsteps que se vean agrupados
act_diaria$cluster <- factor(k2_totalsteps$cluster)

medias <- aggregate(TotalSteps ~ cluster, act_diaria, mean)

ggplot(act_diaria, aes(x = TotalSteps, y = 1, color = cluster)) +
  geom_point(alpha = 0.5) +
  geom_point(
    data = medias,
    aes(x = TotalSteps, y = 1),
    shape = 4,
    size = 5,
    stroke = 2,
    color = "black"
  ) +
  labs(
    title = "Clusters y medias de pasos diarios",
    x = "Pasos diarios",
    y = NULL,
    color = "Cluster"
  ) +
  theme_minimal() +
  theme(
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank()
  )

#codo con totalsteps

set.seed(67)

pasos <- scale(act_diaria[, "TotalSteps", drop = FALSE])

ks <- 1:8

wss <- sapply(ks, function(k) {
  kmeans(pasos, centers = k, nstart = 25)$tot.withinss
})

df_codo <- data.frame(K = ks, WSS = wss)

#dibujamos codo

ggplot(df_codo, aes(x = K, y = WSS)) +
  geom_point() +
  geom_line() +
  scale_x_continuous(breaks = ks) +
  labs(
    title = "Método del codo: TotalSteps",
    x = "Número de clusters",
    y = "WSS"
  ) +
  theme_minimal()


##### hasta aqui lo vemos en una sola variable, totalsteps. me interesara
# ahora verlo para todas las variables, en accion, a la vez.
# de esa manera veremos si se generan clusters complejos teniendo en cuenta
# todas las variables

modelo_k2 <- kmeans(datos_kmeans, centers = 2, nstart = 100)
modelo_k3 <- kmeans(datos_kmeans, centers = 3, nstart = 100)
modelo_k4 <- kmeans(datos_kmeans, centers = 4, nstart = 100)
modelo_k5 <- kmeans(datos_kmeans, centers = 5, nstart = 100)

ggplot(act_diaria, aes(x = TotalSteps, fill = cluster)) +
  geom_histogram(bins = 30, color = "white") +
  facet_wrap(~ cluster, ncol = 1) +
  labs(
    title = "Pasos diarios por clúster",
    x = "Pasos diarios",
    y = "Número de registros"
  ) +
  theme_minimal()


corr_datos <- cor(datos_kmeans)
corr_datos <- as.data.frame(as.table(corr_datos))

ggplot(corr_datos, aes(x = Var1, y = Var2, fill = Freq)) +
  geom_tile() +
  scale_fill_gradient2(
    low = "blue",
    mid = "white",
    high = "red",
    midpoint = 0,
    limits = c(-1, 1),
    name = "Correlación"
  ) +
  coord_fixed() +
  labs(title = "Matriz de correlación", x = NULL, y = NULL) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, hjust = 1))