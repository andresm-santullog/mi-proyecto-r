###########################################################
# ANÁLISIS EXPLORATORIO DE DATOS
# AIRBNB MALLORCA
#
# Objetivos:
# - Conocer el dataset
# - Describir variables
# - Detectar valores perdidos
# - Construir gráficos sencillos
# - Extraer conclusiones
###########################################################


###########################################################
# 1. CARGAR LIBRERÍAS
###########################################################

library(ggplot2)


###########################################################
# 2. CARGAR LOS DATOS
###########################################################

airbnb <- read.csv("listings.csv")

# Mostrar las primeras filas

head(airbnb)


###########################################################
# 3. ¿CUÁNTAS OBSERVACIONES HAY?
###########################################################

dim(airbnb)

# La primera cifra indica el número de filas.
# La segunda cifra indica el número de columnas.


###########################################################
# 4. ¿QUÉ VARIABLES TENEMOS?
###########################################################

names(airbnb)


###########################################################
# 5. ESTRUCTURA DEL DATASET
###########################################################

str(airbnb)

# Observa los tipos de variables:
#
# num  -> numérica con decimales
# int  -> numérica entera
# chr  -> texto
# factor -> categoría


###########################################################
# 6. RESUMEN ESTADÍSTICO
###########################################################

summary(airbnb)


###########################################################
# 7. VALORES PERDIDOS (NA)
###########################################################

# Contar cuántos valores perdidos tiene cada variable

colSums(is.na(airbnb))

# Mostrar las variables con más NA

sort(colSums(is.na(airbnb)),
     decreasing = TRUE)


###########################################################
# 8. DESCRIPCIÓN DE LA VARIABLE PRECIO
###########################################################

# Media

mean(airbnb$price,
     na.rm = TRUE)

# Mediana

median(airbnb$price,
       na.rm = TRUE)

# Desviación típica

sd(airbnb$price,
   na.rm = TRUE)

# Valor mínimo y máximo

min(airbnb$price,
    na.rm = TRUE)

max(airbnb$price,
    na.rm = TRUE)


###########################################################
# 9. HISTOGRAMA DEL PRECIO
###########################################################

hist(airbnb$price,
     breaks = 40,
     main = "Distribución del precio",
     xlab = "Precio por noche",
     col = "lightblue")

# Pregunta:
#
# ¿La mayoría de alojamientos tienen precios bajos
# o altos?


###########################################################
# 10. BOXPLOT DEL PRECIO
###########################################################

boxplot(airbnb$price,
        main = "Precio de los alojamientos",
        col = "orange")

# Pregunta:
#
# ¿Existen valores extremos?


###########################################################
# 11. TIPOS DE ALOJAMIENTO
###########################################################

table(airbnb$room_type)

barplot(table(airbnb$room_type),
        col = "lightgreen",
        main = "Tipos de alojamiento")

# Pregunta:
#
# ¿Cuál es el tipo más frecuente?


###########################################################
# 12. PRECIO SEGÚN TIPO DE ALOJAMIENTO
###########################################################

boxplot(price ~ room_type,
        data = airbnb,
        col = "lightblue",
        main = "Precio según tipo de alojamiento",
        xlab = "Tipo",
        ylab = "Precio")

# Pregunta:
#
# ¿Qué tipo parece más caro?


###########################################################
# 13. DISPONIBILIDAD ANUAL
###########################################################

summary(airbnb$availability_365)

hist(airbnb$availability_365,
     breaks = 30,
     col = "pink",
     main = "Disponibilidad anual",
     xlab = "Días disponibles")

# Pregunta:
#
# ¿Hay muchos alojamientos disponibles
# durante todo el año?


###########################################################
# 14. NÚMERO DE RESEÑAS
###########################################################

summary(airbnb$number_of_reviews)

hist(airbnb$number_of_reviews,
     breaks = 40,
     col = "lightyellow",
     main = "Número de reseñas",
     xlab = "Reseñas")

# Pregunta:
#
# ¿La mayoría de alojamientos tienen pocas
# o muchas reseñas?


###########################################################
# 15. PRECIO FRENTE A RESEÑAS
###########################################################

plot(airbnb$number_of_reviews,
     airbnb$price,
     pch = 19,
     col = rgb(0,0,1,0.2),
     xlab = "Número de reseñas",
     ylab = "Precio",
     main = "Precio frente a reseñas")

# Pregunta:
#
# ¿Parece existir alguna relación?


###########################################################
# 16. MUNICIPIOS CON MÁS ALOJAMIENTOS
###########################################################

municipios <- table(airbnb$neighbourhood)

# Mostrar los 10 primeros

sort(municipios,
     decreasing = TRUE)[1:10]

# Gráfico

barplot(sort(municipios,
             decreasing = TRUE)[1:10],
        las = 2,
        col = "lightblue",
        main = "Municipios con más alojamientos")

# Pregunta:
#
# ¿Dónde se concentra la oferta Airbnb?


###########################################################
# 17. CORRELACIONES
###########################################################

variables_numericas <- airbnb[
  ,
  c("price",
    "minimum_nights",
    "number_of_reviews",
    "reviews_per_month",
    "availability_365")
]

cor(variables_numericas,
    use = "pairwise.complete.obs")

# Recuerda:
#
# Correlación cerca de 1:
# relación positiva fuerte
#
# Correlación cerca de -1:
# relación negativa fuerte
#
# Correlación cerca de 0:
# poca relación


###########################################################
# ACTIVIDAD FINAL
###########################################################

###########################################################
# PREGUNTA 1
###########################################################

# ¿Existen diferencias importantes en el precio
# entre los distintos tipos de alojamiento?
#
# Utiliza:
# - medias
# - medianas
# - boxplots
#
# para justificar tu respuesta.


###########################################################
# PREGUNTA 2
###########################################################

# ¿Qué características parecen asociarse con
# alojamientos más caros?
#
# Considera:
#
# - tipo de alojamiento
# - municipio
# - número de reseñas
# - disponibilidad anual
#
# Justifica tu respuesta utilizando gráficos
# y estadísticas descriptivas.


###########################################################
# FIN DE LA PRÁCTICA
###########################################################