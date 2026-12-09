cat("\014")          # Limpia la consola
rm(list = ls())      # Borra las variables del Environment
setwd("C:/Users/andre/Documents/Coding/UIB/DecisionesEmp/week1_spotify")

#librerias
library(rpart)
# install.packages("rpart.plot") -  no lo tenia
library(rpart.plot)
# install.packages("caret") - no lo tenia
library(caret)
library(readr)

#llamamos a la database y aplicamos el cambio a factor
spotify <- read_csv("spotify_sport.csv")
View(spotify)

spotify$sport <- as.factor(spotify$sport)
spotify$acoustic_cat <- as.factor(spotify$acoustic_cat)
spotify$tempo_cat <- as.factor(spotify$tempo_cat)
spotify$dance_cat <- as.factor(spotify$dance_cat)
spotify$explicit <- as.factor(spotify$explicit)

table(spotify$sport)
prop.table(table(spotify$sport))

colSums(is.na(spotify))

#miramos si los NAs son negligibles para poder quitarlos

sum(!complete.cases(spotify)) #pocos nas, afuera

spotify <- spotify[complete.cases(spotify), ]

#dividir en entrenamiento y evaluacion

set.seed(67)

train_index <- sample(
  1:nrow(spotify),
  size = 0.7 * nrow(spotify)
)

train <- spotify[train_index, ]
test <- spotify[-train_index, ]

#creamos arbol


arbol <- rpart(
  
  sport ~
    acoustic_cat +
    tempo_cat +
    dance_cat +
    explicit +
    speechiness +
    instrumentalness +
    liveness +
    valence +
    duration_ms,
  
  data = train,
  
  method = "class",
  
  control = rpart.control(
    cp = 0,
    minsplit = 1,
    minbucket = 1,
    maxdepth = 30
  )
)

#visualizamos arbol


rpart.plot(
  arbol,
  type = 2,
  extra = 104,
  fallen.leaves = FALSE
)
#aqui al tardar una eternidad le doy al Esc y que me de algo de referencia,
# creo que este me daba unas 10.000 hojas

sum(arbol$frame$var == "<leaf>")

#podamos porque tarda veinte años

arbol_podado <- rpart(
  sport ~
    acoustic_cat +
    tempo_cat +
    dance_cat +
    explicit +
    speechiness +
    instrumentalness +
    liveness +
    valence +
    duration_ms,
  
  data = train,
  
  method = "class"
)

rpart.plot(
  arbol_podado,
  type = 2,
  extra = 104,
  fallen.leaves = TRUE
)

# nos da un arbol mas o menos legible. chatgpt me da otro codigo para poder verlo mejor en pdf
# lo añado comentado a continuacion

# pdf("arbol_spotify.pdf", width = 12, height = 8)
# 
# rpart.plot(
#   arbol_podado,
#   type = 2,
#   extra = 104,
#   fallen.leaves = TRUE,
#   faclen = 0,
#   varlen = 0,
#   yesno = 2,
#   cex = 0.9
# )
# dev.off()

# este extracto no es muy complicado de entender pero me habria llevado mucho tiempo
# toquetearlo para que se viera bien, me ahorro un rato

#estructura
#el arbol resultante enseña que la hoja final que está más a la derecha tiene mayor prob. de ser 
# de tipo Sport, y viceversa. Vemos que si es pocoacustica, necesitamos hacer dos preguntas más
# para discriminar por speechiness y valencia, ya que si se supera un umbral de speechiness y luego de valencia
# veremos que es mas probable no ser de tipo Sport.

#Bueno. Volviendo a la evaluación, generamos clases predichas.

pred_train <- predict(
  arbol_podado,
  train,
  type = "class"
)

pred_test <- predict(
  arbol_podado,
  test,
  type = "class"
)

#construimos matrices de confusión

cm_train <- confusionMatrix(
  data = pred_train,
  reference = train$sport,
  positive = "Sport"
)

cm_test <- confusionMatrix(
  data = pred_test,
  reference = test$sport,
  positive = "Sport"
)

cm_train$overall["Accuracy"]
cm_test$overall["Accuracy"]

#evaluamos arbol completo
pred_train_completo <- predict(arbol, train, type = "class")
pred_test_completo <- predict(arbol, test, type = "class")

cm_train_completo <- confusionMatrix(
  data = pred_train_completo,
  reference = train$sport,
  positive = "Sport"
)

cm_test_completo <- confusionMatrix(
  data = pred_test_completo,
  reference = test$sport,
  positive = "Sport"
)
#reuniendo todos los resultados, podados o no
comparacion <- data.frame(
  Modelo = c("Completo", "Podado"),
  Accuracy_train = c(
    cm_train_completo$overall["Accuracy"],
    cm_train$overall["Accuracy"]
  ),
  Accuracy_test = c(
    cm_test_completo$overall["Accuracy"],
    cm_test$overall["Accuracy"]
  )
)

comparacion

#aqui vemos que la caida de accuracy entre el entrenado y el test es mayor en el arbol completo
#es interesante ver que la poda hace que el modelo entrenado tenga un performance
# similar con los datos de prueba, ya que parece no sobreajustar.

#ahora tocaría mirar la importancia de las variables









