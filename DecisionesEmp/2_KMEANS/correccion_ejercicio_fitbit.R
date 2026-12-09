###############################################################
# K-MEANS CLUSTERING
# SEGMENTACIÓN DE USUARIOS FITBIT
###############################################################

# ============================================================
# OBJETIVO DE APRENDIZAJE
# ============================================================

# En muchos problemas empresariales no existe una variable
# objetivo que queramos predecir.
#
# El objetivo consiste en descubrir grupos homogéneos de
# individuos con características similares.
#
# En este caso trabajaremos con datos reales de Fitbit.
#
# Una empresa de wearables desea comprender mejor a sus
# usuarios para diseñar:
#
# - recomendaciones personalizadas
# - programas de fidelización
# - planes de entrenamiento
# - campañas de engagement
#
# Utilizaremos K-means clustering para identificar segmentos
# de comportamiento.

###############################################################
# PREPARACIÓN DEL ENTORNO
###############################################################

rm(list = ls())

library(dplyr)
library(ggplot2)
library(cluster)
library(factoextra)
library(tidyr)
library(corrplot)

###############################################################
# PROBLEMA
###############################################################

# Disponemos de registros diarios procedentes de dispositivos
# Fitbit.
#
# Cada fila representa la actividad de un usuario durante un
# día determinado.
#
# Queremos responder preguntas como:
#
# ¿Existen perfiles de usuarios claramente diferenciados?
#
# ¿Hay usuarios muy activos y otros sedentarios?
#
# ¿Qué estrategias debería diseñar Fitbit para cada segmento?

###############################################################
# CARGA DE DATOS
###############################################################

fitbit <- read.csv("dailyActivity_merged.csv")

###############################################################
# COMPRENSIÓN DEL DATASET
###############################################################

str(fitbit)

summary(fitbit)

names(fitbit)

###############################################################
# DESCRIPCIÓN DE VARIABLES
###############################################################

# Id
# Identificador único del usuario.
#
# ActivityDate
# Fecha de la observación.
#
# TotalSteps
# Número de pasos diarios.
#
# TotalDistance
# Distancia recorrida.
#
# VeryActiveMinutes
# Minutos de actividad intensa.
#
# FairlyActiveMinutes
# Minutos de actividad moderada.
#
# LightlyActiveMinutes
# Minutos de actividad ligera.
#
# SedentaryMinutes
# Minutos sedentarios.
#
# Calories
# Calorías consumidas.

###############################################################
# ANÁLISIS EXPLORATORIO
###############################################################

# Número de registros

nrow(fitbit)

# Número de usuarios

length(unique(fitbit$Id))

###############################################################
# VISUALIZACIONES EXPLORATORIAS
###############################################################

ggplot(
  fitbit,
  aes(TotalSteps)
) +
  geom_histogram(
    bins = 30,
    fill = "steelblue",
    color = "white"
  ) +
  labs(
    title = "Distribución de pasos diarios",
    x = "Pasos",
    y = "Frecuencia"
  ) +
  theme_minimal()

ggplot(
  fitbit,
  aes(
    x = TotalSteps,
    y = Calories
  )
) +
  geom_point(
    alpha = 0.4
  ) +
  labs(
    title = "Relación entre pasos y calorías",
    x = "Pasos diarios",
    y = "Calorías"
  ) +
  theme_minimal()

###############################################################
# REFLEXIÓN METODOLÓGICA
###############################################################

# K-means segmenta observaciones.
#
# Nuestro objetivo es segmentar PERSONAS.
#
# Actualmente las observaciones representan DÍAS.
#
# Por tanto debemos construir una tabla donde cada fila
# represente un usuario.

###############################################################
# CONSTRUCCIÓN DE LA TABLA DE USUARIOS
###############################################################

# K-means segmenta observaciones.
#
# Nuestro objetivo consiste en segmentar personas y no días.
#
# Por tanto construiremos una tabla donde cada fila represente
# un usuario.
#
# En esta fase conservamos todas las variables numéricas que
# podrían resultar útiles.
#
# La selección final se realizará posteriormente.

usuarios <- fitbit %>%
  group_by(Id) %>%
  summarise(
    
    pasos = mean(TotalSteps),
    
    distancia_total = mean(TotalDistance),
    
    distancia_tracker = mean(TrackerDistance),
    
    distancia_registrada = mean(LoggedActivitiesDistance),
    
    distancia_muy_activa = mean(VeryActiveDistance),
    
    distancia_moderada = mean(ModeratelyActiveDistance),
    
    distancia_ligera = mean(LightActiveDistance),
    
    distancia_sedentaria = mean(SedentaryActiveDistance),
    
    minutos_muy_activo = mean(VeryActiveMinutes),
    
    minutos_moderado = mean(FairlyActiveMinutes),
    
    minutos_ligero = mean(LightlyActiveMinutes),
    
    minutos_sedentario = mean(SedentaryMinutes),
    
    calorias = mean(Calories)
    
  )

###############################################################
# EXPLORACIÓN DEL DATASET DE USUARIOS
###############################################################

str(usuarios)

summary(usuarios)

###############################################################
# VISUALIZACIONES EXPLORATORIAS
###############################################################

ggplot(
  usuarios,
  aes(pasos)
) +
  geom_histogram(
    bins = 10,
    fill = "darkorange"
  ) +
  labs(
    title = "Pasos medios por usuario"
  ) +
  theme_minimal()

ggplot(
  usuarios,
  aes(
    pasos,
    calorias
  )
) +
  geom_point(
    size = 3,
    color = "firebrick"
  ) +
  labs(
    title = "Pasos medios y calorías medias"
  ) +
  theme_minimal()

###############################################################
# VALIDACIÓN DE VARIABLES
###############################################################

# Antes de aplicar K-means debemos comprobar si algunas
# variables contienen información redundante.
#
# Esto es especialmente importante porque K-means utiliza
# distancias euclídeas.
#
# Si varias variables miden prácticamente lo mismo,
# esa dimensión tendrá un peso excesivo en el clustering.

###############################################################
# ¿TOTALDISTANCE ES UNA VARIABLE DERIVADA?
###############################################################

# Comprobamos si la distancia total coincide con la suma de
# las distancias observadas en cada nivel de intensidad.

fitbit <- fitbit %>%
  mutate(
    
    distancia_componentes =
      VeryActiveDistance +
      ModeratelyActiveDistance +
      LightActiveDistance +
      SedentaryActiveDistance
    
  )

###############################################################
# COMPROBACIÓN NUMÉRICA
###############################################################

summary(
  fitbit$TotalDistance -
    fitbit$distancia_componentes
)

cor(
  fitbit$TotalDistance,
  fitbit$distancia_componentes,
  use = "complete.obs"
)

###############################################################
# REPRESENTACIÓN GRÁFICA
###############################################################

ggplot(
  fitbit,
  aes(
    x = distancia_componentes,
    y = TotalDistance
  )
) +
  geom_point(
    alpha = 0.4
  ) +
  geom_abline(
    slope = 1,
    intercept = 0,
    colour = "red",
    linewidth = 1
  ) +
  labs(
    title = "TotalDistance frente a la suma de componentes",
    x = "Suma de distancias por intensidad",
    y = "TotalDistance"
  ) +
  theme_minimal()

###############################################################
# INTERPRETACIÓN
###############################################################

# Si observamos diferencias cercanas a cero y una correlación
# próxima a uno, podemos concluir que TotalDistance es
# esencialmente una agregación de otras variables.
#
# Esto indica que algunas medidas de distancia contienen
# información redundante.

###############################################################
# MATRIZ DE CORRELACIONES
###############################################################

# Analizamos ahora la relación entre todas las variables a
# nivel usuario.

correlaciones <- usuarios %>%
  select(-Id) %>%
  cor()

round(
  correlaciones,
  2
)

###############################################################
# VISUALIZACIÓN DE CORRELACIONES
###############################################################

corrplot(
  correlaciones,
  method = "color",
  type = "upper",
  addCoef.col = "black",
  tl.col = "black",
  tl.srt = 45,
  tl.cex = 0.5,
  number.cex = 0.4
)

###############################################################
# REFLEXIÓN METODOLÓGICA
###############################################################

# La matriz de correlaciones muestra:
#
# - Alta correlación entre pasos y distancia_total
#
# - Alta correlación entre las distintas medidas de distancia
#
# - Relación importante entre actividad física y calorías
#
# Estas variables describen aspectos muy similares de un mismo
# fenómeno: el nivel general de actividad física.
#
# Si todas ellas entran simultáneamente en K-means,
# la actividad física recibirá más peso que otras dimensiones.
#
# Nuestro objetivo consiste en representar dimensiones
# diferentes del comportamiento y no repetir varias veces la
# misma información.

###############################################################
# SELECCIÓN DE VARIABLES PARA CLUSTERING
###############################################################

# Tras estudiar las correlaciones decidimos conservar
# variables que representen dimensiones conceptualmente
# distintas.
#
# PASOS
#
# Indicador global de movilidad.
#
# MINUTOS_MUY_ACTIVO
#
# Actividad intensa.
#
# MINUTOS_MODERADO
#
# Actividad moderada.
#
# MINUTOS_LIGERO
#
# Actividad ligera.
#
# Se descartan las variables de distancia porque aportan una
# información muy similar a pasos y a los minutos de actividad.
# 
# Se descarta los minutos sedentario porque está muy 
# determinada por el resto de minutos.
#
# También se descarta calorías porque refleja en gran medida
# el nivel general de actividad física.

X <- usuarios %>%
  select(
    pasos,
    minutos_muy_activo,
    minutos_moderado,
    minutos_ligero
  )

###############################################################
# REFLEXIÓN FINAL
###############################################################

# Obsérvese que la fase más importante del clustering no suele
# ser ejecutar el algoritmo.
#
# Con frecuencia la decisión más importante consiste en
# seleccionar correctamente las variables que describen a los
# individuos.
#
# Variables redundantes pueden producir segmentos artificiales.
#
# Variables que representan dimensiones distintas suelen
# producir clusters más interpretables y más útiles para la
# toma de decisiones.

###############################################################
# REFLEXIÓN FINAL SOBRE LAS VARIABLES
###############################################################

# La calidad de un análisis de clustering depende en gran
# medida de la selección de variables.
#
# Incorporar variables redundantes puede generar segmentos
# artificiales.
#
# Utilizar variables que representen dimensiones distintas
# facilita la interpretación y la toma de decisiones.

###############################################################
# ESCALADO
###############################################################

# K-means utiliza distancia euclídea.
#
# Como las variables están medidas en escalas diferentes,
# debemos estandarizarlas.

X_scaled <- scale(X)

summary(X_scaled)

###############################################################
# MÉTODO DEL CODO
###############################################################

fviz_nbclust(
  X_scaled,
  kmeans,
  method = "wss"
) +
  labs(
    title = "Método del codo"
  ) +
  theme_minimal()

###############################################################
# MÉTODO SILHOUETTE
###############################################################

fviz_nbclust(
  X_scaled,
  kmeans,
  method = "silhouette"
) +
  labs(
    title = "Método Silhouette"
  ) +
  theme_minimal()

###############################################################
# DECISIÓN
###############################################################

# Seleccionaremos K tras analizar conjuntamente
# ambos criterios.

K_optimo <- 4

###############################################################
# MODELO FINAL
###############################################################

set.seed(123)

km_final <- kmeans(
  X_scaled,
  centers = K_optimo,
  nstart = 100
)

usuarios$cluster <- factor(
  km_final$cluster
)

###############################################################
# TAMAÑO DE LOS CLUSTERS
###############################################################

table(
  usuarios$cluster
)

###############################################################
# PERFIL DE LOS SEGMENTOS
###############################################################

perfiles <- aggregate(
  X,
  by = list(
    Cluster = usuarios$cluster
  ),
  mean
)

perfiles

###############################################################
# INTERPRETACIÓN EMPRESARIAL
###############################################################

# Los centroides permiten describir el comportamiento medio
# de cada segmento.
#
# Cada grupo puede requerir recomendaciones, promociones
# y estrategias de engagement diferentes.

###############################################################
# VISUALIZACIÓN DE LOS CLUSTERS
###############################################################

fviz_cluster(
  km_final,
  data = X_scaled,
  ellipse.type = "convex",
  palette = "Dark2",
  geom = "point",
  main = "Segmentación de usuarios Fitbit"
)

###############################################################
# VISUALIZACIÓN DE LOS PERFILES
###############################################################

# Centroides del clustering

centroides <- usuarios %>%
  group_by(cluster) %>%
  summarise(
    pasos = mean(pasos),
    minutos_muy_activo = mean(minutos_muy_activo),
    minutos_moderado = mean(minutos_moderado),
    minutos_ligero = mean(minutos_ligero)
  )

# Estandarizamos para comparar patrones

centroides_std <- centroides %>%
  mutate(
    across(
      -cluster,
      ~ as.numeric(scale(.))
    )
  )

# Formato largo

centroides_long <- centroides_std %>%
  pivot_longer(
    -cluster,
    names_to = "Variable",
    values_to = "Valor"
  )

# Gráfico

ggplot(
  centroides_long,
  aes(
    x = Variable,
    y = Valor,
    group = cluster,
    color = cluster
  )
) +
  
  geom_line(
    linewidth = 1.2
  ) +
  
  geom_point(
    size = 4
  ) +
  
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    colour = "grey50"
  ) +
  
  labs(
    title = "Perfil comparativo de los clusters",
    subtitle = "Valores estandarizados respecto a la media global",
    x = NULL,
    y = "Desviaciones estándar",
    color = "Cluster"
  ) +
  
  theme_minimal(base_size = 13) +
  
  theme(
    axis.text.x = element_text(
      angle = 20,
      hjust = 1
    )
  )

###############################################################
# INTERPRETACIÓN DE LOS PERFILES
###############################################################

# La representación facilita identificar:

# - Usuarios muy activos
# - Usuarios moderadamente activos
# - Usuarios principalmente caminadores
# - Usuarios sedentarios

# Estos segmentos pueden utilizarse para diseñar
# recomendaciones, campañas de fidelización y programas de
# entrenamiento adaptados a cada perfil.