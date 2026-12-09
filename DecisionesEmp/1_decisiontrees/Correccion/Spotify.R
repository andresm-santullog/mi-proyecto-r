############################################################
# MAD2
# ÁRBOLES DE DECISIÓN
#
# PROBLEMA DE NEGOCIO
#
# Spotify quiere identificar canciones adecuadas
# para playlists deportivas.
#
# Una canción se considera deportiva cuando presenta
# un nivel elevado de energía.
#
# ¿Podemos predecir si una canción es adecuada para
# una playlist deportiva utilizando otras características
# musicales?
############################################################

############################################################
# 1. CARGAR LIBRERÍAS
############################################################

library(tidyverse)
library(rpart)
library(rpart.plot)

############################################################
# 2. CARGAR DATOS
############################################################

spotify <- read.csv("spotify_sport.csv")

glimpse(spotify)
view(spotify)
############################################################
# 3. EXPLORAR LA VARIABLE OBJETIVO
############################################################

table(spotify$sport)

prop.table(table(spotify$sport))

############################################################
# 4. DEFINIR EL PROBLEMA PREDICTIVO
############################################################

# Variable objetivo:
#
# sport
#
# Categorías:
#
# - Sport
# - NoSport
#
# Queremos construir un árbol que permita predecir
# si una canción es adecuada para una playlist
# deportiva.

spotify$sport <- as.factor(spotify$sport)

############################################################
# 5. CREAR GRUPO DE ESTIMACIÓN Y EVALUACIÓN
############################################################

# Utilizamos:
#
# 70% para construir el árbol
# 30% para evaluarlo

set.seed(123)

train_index <- sample(
  1:nrow(spotify),
  size = 0.7 * nrow(spotify)
)

train <- spotify[train_index, ]

test <- spotify[-train_index, ]

############################################################
# 6. CONSTRUIR EL ÁRBOL
############################################################

tree_model <- rpart(
  sport ~ .,    
  data = train,
  method = "class"
)

tree_model <- rpart(
  sport ~ .,
  data = train,
  method = "class"
  
)

# El árbol intenta predecir "sport" en función de todas las variables
# disponibles, y eso se indica con el punto después del tilde.

############################################################
# 7. VISUALIZAR EL ÁRBOL
############################################################

rpart.plot(tree_model)

############################################################
# 8. INTERPRETAR EL ÁRBOL
############################################################

tree_model

# Nodo raíz
# NoSport: es la clase predicha en ese nodo (la clase mayoritaria).
# 0.50: probabilidad estimada de Sport. Está prácticamente al 50%,
# por lo que el conjunto inicial está muy equilibrado.
# 100%: todas las observaciones empiezan aquí.

# acoustic_cat = Intermedia, MuyAcustica
# La pregunta del nodo es:
# ¿La canción tiene acoustic_cat = Intermedia o MuyAcustica?
# SI:
# El 44% de las canciones tienen una acústica intermedia o muy acústica.
# Solo un 21% pertenecen a Sport.
# Como la mayoría (79%) son NoSport, la hoja predice NoSport.
  
# NO:
# El 56% de las canciones están aquí.
# El 72% son Sport.
# Si las canciones no son acústicas (media o alta), tenemos que
# mirar otra variable:

  # speechiness < 0.03375
  # NO: (rama derecha)
  # Contiene el 48% de todas las observaciones.
  # El 77% pertenecen a Sport, por tanto, la hora predice Sport
  # Es la hoja más grande del árbol, genera confianza.

  # SI: (rama izquierda)
  # Solo el 8% de las observaciones.
  # Está casi equilibrado (47% Sport, 53% NoSport).
  # Necesitamos ver otra variable:
      
    # valence < 0.4065  (0 = triste, melancólica; 1 = alegre, optimista)
    # SI: (rama izquierda)
    # Solo 3% de las canciones.
    # 28% Sport, 72% NoSport. La hoja clasifica NoSport

    # NO: (rama derecha)
    # 5% de las observaciones.
    # 60% Sport. La hora clasifica Sport.


############################################################
# 9. REALIZAR PREDICCIONES
############################################################

pred_train <- predict(
  tree_model,
  train,
  type = "class"
)

pred_test <- predict(
  tree_model,
  test,
  type = "class"
)

############################################################
# 10. EVALUAR EL MODELO
############################################################

# Accuracy en estimación

mean(
  pred_train == train$sport
)

# Accuracy en evaluación

mean(
  pred_test == test$sport
)

# Si las "predicciones" en el grupo de estimación son 
# mucho mejores que que en el grupo de evaluación, entonces
# hay sobreajuste.

############################################################
# 11. MATRIZ DE CONFUSIÓN
############################################################

table(
  Real = test$sport,
  Predicho = pred_test
)

# En este caso, los errores de clasificación son simétricos.
# Predicir Sport cuando no lo es, es equivalente a predecir NoSport
# cuando no lo es. Pero esto no siempre es así. ¿Es equivalente un falso
# positivo y un falso negativo en una mamografía? La matriz de confusión
# es clave en estos casos.

############################################################
# 12. PREGUNTAS PARA DISCUSIÓN
############################################################

# 1. ¿Qué variable aparece en la raíz del árbol?
# La variable en la raíz es acoustic_cat.
# Esto indica que el nivel de acústica es el predictor más
# importante para separar inicialmente las canciones Sport
# y NoSport.

# 2. ¿Qué significa esa primera división?
# La primera división separa las canciones según su nivel
# de acústica:

# - acoustic_cat = Intermedia o MuyAcustica  --> NoSport
# - acoustic_cat distinta de esas categorías --> Sport

# Por tanto, las canciones más acústicas tienden a ser
# clasificadas como NoSport, mientras que las menos acústicas
# presentan una mayor probabilidad de pertenecer a la clase
# Sport.

# 3. ¿Qué características tienen las canciones clasificadas
#    como Sport?
# Las canciones Sport se caracterizan principalmente por:
# - Ser poco acústicas.
# - Tener speechiness relativamente alto (>= 0.034).
# - Cuando speechiness es muy bajo (< 0.034), presentar
#   valores de valence relativamente altos (>= 0.41).

# En general, las canciones deportivas tienden a ser menos
# acústicas, algo más cercanas al habla (rap, voz marcada)
# y con una valencia positiva.

# 4. ¿Qué características tienen las canciones clasificadas
#    como NoSport?
#
# Las canciones NoSport suelen presentar:
#
# - Un nivel de acústica intermedio o alto.
# - O bien ser poco acústicas pero tener:
#     * speechiness muy bajo (< 0.034)
#     * valence bajo (< 0.41)
#
# En términos generales, son canciones más acústicas,
# más melódicas y menos positivas emocionalmente.

# 5. ¿Qué variables parecen más importantes para identificar
#    canciones deportivas?
#
# Según el orden en el árbol, la importancia aparente de las
# variables es:
#
# 1. acoustic_cat
# 2. speechiness
# 3. valence
#
# La variable más relevante es claramente acoustic_cat,
# ya que realiza la primera división y separa una gran
# proporción de observaciones.

# 6. Compare el accuracy en estimación y evaluación.
#    ¿Existe evidencia de sobreajuste?
#
# Matriz de confusión en test:
#
#            Predicho
# Real      NoSport Sport
# NoSport    12607   4465
# Sport       3428  13700
#
# Accuracy de evaluación:
#
# accuracy = (12607 + 13700) / 34200
# accuracy = 0.7692
#
# accuracy = 76.92%
#
# Para determinar si existe sobreajuste es necesario comparar
# este valor con el accuracy obtenido en entrenamiento.
#
# - Si ambos accuracies son similares, no existe evidencia
# importante de sobreajuste.
#
# - Si el accuracy de entrenamiento es mucho mayor que el
# accuracy de test, entonces sí existiría evidencia de
# sobreajuste.
#
# Dado que el árbol es pequeño y relativamente simple,
# no parece haber una evidencia clara de sobreajuste,
# siempre que el accuracy de entrenamiento sea parecido
# al 76.9% observado en el conjunto de evaluación.
#
############################################################