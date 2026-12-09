###############################################################
# MÉTODO k-NEAREST NEIGHBOURS (k-NN)
# Decisions Empresarials Basades en Dades
#
# PROBLEMA
# Una academia desea recomendar a un estudiante el curso
# más adecuado (Introductorio o Avanzado) a partir de sus
# conocimientos de Matemáticas y Programación.
#
# MÉTODO
# Utilizaremos k-Nearest Neighbours (k-NN), uno de los métodos
# de clasificación más intuitivos del aprendizaje automático.
#
# IMPLEMENTACIÓN
# Construiremos un modelo que aprenderá a partir de estudiantes
# anteriores y utilizará esa información para clasificar
# nuevos estudiantes.
#
# INTERPRETACIÓN EMPRESARIAL
# El sistema recomendará el curso más adecuado observando
# estudiantes similares del pasado.
###############################################################


###############################################################
# 1. LIMPIAR EL ENTORNO
###############################################################

# Eliminamos todos los objetos de la sesión para evitar que
# resultados anteriores interfieran con este ejercicio.

rm(list = ls())


###############################################################
# 2. CARGAR LIBRERÍAS
###############################################################

# install.packages("class")
library(class)

# Esta librería contiene la función knn(), que implementa
# el algoritmo k-nearest neighbours.


###############################################################
# 3. EJEMPLO PEQUEÑO PARA ENTENDER CÓMO FUNCIONA k-NN
###############################################################

# Antes de entrenar un modelo completo vamos a entender la
# lógica interna del algoritmo.
#
# Creamos cuatro estudiantes ficticios.
#
# Matemáticas | Programación | Curso
# -----------------------------------
#      3      |      2       | Introductorio
#      4      |      5       | Introductorio
#      8      |      6       | Avanzado
#      9      |      8       | Avanzado

demo <- data.frame(
  matematicas  = c(3, 4, 8, 9),
  programacion = c(2, 5, 6, 8),
  curso = factor(c(
    "Introductorio",
    "Introductorio",
    "Avanzado",
    "Avanzado"
  ))
)

demo


###############################################################
# NUEVO ESTUDIANTE A CLASIFICAR
###############################################################

# Supongamos que aparece un estudiante con:

punto <- data.frame(
  matematicas = 5,
  programacion = 5
)

punto


###############################################################
# ¿CÓMO DECIDE k-NN?
###############################################################

# El algoritmo:
#
# 1. Calcula la distancia entre el nuevo estudiante y todos
#    los estudiantes conocidos.
#
# 2. Selecciona los k vecinos más cercanos.
#
# 3. Realiza una votación.
#
# 4. Asigna la categoría mayoritaria.
#
# Utilizaremos k = 2 para simplificar la explicación.


pred_demo <- knn(
  
  train = demo[, c("matematicas",
                   "programacion")],
  
  test = punto,
  
  cl = demo$curso,
  
  k = 2,
  
  use.all = TRUE
  
)

pred_demo


###############################################################
# INTERPRETACIÓN
###############################################################

# El algoritmo busca los dos estudiantes más parecidos al nuevo
# alumno.
#
# La decisión se toma observando qué curso siguieron esos
# vecinos más cercanos.
#
# Esta idea de "aprender por similitud" es precisamente la base
# del método k-nearest neighbours.


###############################################################
# 4. CREACIÓN DEL CONJUNTO DE DATOS
###############################################################

# Ahora construiremos un conjunto de datos más realista para
# entrenar un modelo de clasificación.

set.seed(123)

# Grupo de estudiantes con conocimientos básicos-medios

mat_basico <- round(runif(50, 3, 8), 1)

prog_basico <- round(runif(50, 1, 7), 1)

# Grupo de estudiantes con conocimientos medios-altos

mat_fuerte <- round(runif(50, 4, 9), 1)

prog_fuerte <- round(runif(50, 2, 8), 1)

# Unimos ambos grupos

matematicas <- c(mat_basico,
                 mat_fuerte)

programacion <- c(prog_basico,
                  prog_fuerte)


###############################################################
# CREAR VARIABLE OBJETIVO
###############################################################

# Definimos una regla sencilla:
#
# Si Matemáticas + Programación >= 12
#         → Avanzado
#
# Si Matemáticas + Programación < 12
#         → Introductorio

curso <- ifelse(
  matematicas + programacion >= 12,
  "Avanzado",
  "Introductorio"
)

curso <- factor(curso)


###############################################################
# CONSTRUIR EL DATASET FINAL
###############################################################

datos <- data.frame(
  matematicas,
  programacion,
  curso
)

head(datos)


###############################################################
# LIMPIAR OBJETOS TEMPORALES
###############################################################

rm(
  mat_basico,
  prog_basico,
  mat_fuerte,
  prog_fuerte,
  matematicas,
  programacion,
  curso,
  demo,
  pred_demo
)


###############################################################
# 5. DIVISIÓN ENTRENAMIENTO / PRUEBA
###############################################################

# Como ya sabemos, nunca debemos evaluar un modelo utilizando
# los mismos datos que empleamos para entrenarlo.
#
# Dividiremos:
#
# 70% Entrenamiento
# 30% Prueba

set.seed(67)

idx_train <- sample(
  seq_len(nrow(datos)),
  size = round(0.7 * nrow(datos))
)

train <- datos[idx_train, ]

test <- datos[-idx_train, ]

rm(idx_train)


###############################################################
# 6. NORMALIZACIÓN
###############################################################

# k-NN trabaja calculando distancias.
#
# Cuando las variables tienen escalas diferentes, una variable
# puede dominar las distancias y distorsionar los resultados.
#
# Por este motivo normalizamos.
#
# Fórmula:
#
# z = (x - media) / desviación típica
#
# Realizaremos el cálculo manualmente para comprender mejor el
# proceso.


###############################################################
# NORMALIZAR DATOS DE ENTRENAMIENTO
###############################################################

train_x <- data.frame(
  
  matematicas =
    (train$matematicas -
       mean(train$matematicas)) /
    sd(train$matematicas),
  
  programacion =
    (train$programacion -
       mean(train$programacion)) /
    sd(train$programacion)
  
)

train_y <- train$curso

# O bien:
# train_x <- data.frame(scale(
#   train[, c("matematicas", "programacion")]
# ))

###############################################################
# NORMALIZAR DATOS DE PRUEBA
###############################################################

# IMPORTANTE:
#
# Debemos utilizar la media y la desviación típica calculadas
# sobre el conjunto de entrenamiento.
#
# Si utilizamos información del conjunto de prueba estaríamos
# cometiendo una "fuga de información" (data leakage).

test_x <- data.frame(
  
  matematicas =
    (test$matematicas -
       mean(train$matematicas)) /
    sd(train$matematicas),
  
  programacion =
    (test$programacion -
       mean(train$programacion)) /
    sd(train$programacion)
  
)

test_y <- test$curso


###############################################################
# 7. PROBAR DISTINTOS VALORES DE k
###############################################################

# No existe un valor óptimo universal para k.
#
# Probaremos varios candidatos.

valores_k <- c(1, 3, 5, 7, 9, 11)

# Data frame donde almacenaremos los resultados

resultados <- data.frame(
  k = integer(),
  accuracy = numeric(),
  stringsAsFactors = FALSE
)

# Lista para guardar matrices de confusión

matrices_conf <- list()


###############################################################
# BUCLE DE EVALUACIÓN
###############################################################

for(k in valores_k){
  
  #############################################################
  # CLASIFICACIÓN
  #############################################################
  
  pred <- knn(
    train = train_x,
    test = test_x,
    cl = train_y,
    k = k
  )
  
  #############################################################
  # MATRIZ DE CONFUSIÓN
  #############################################################
  
  cm <- table(
    Real = test_y,
    Predicho = pred
  )
  
  matrices_conf[[paste0("k=", k)]] <- cm
  
  
  #############################################################
  # ACCURACY
  #############################################################
  
  # Accuracy = aciertos / total
  
  acc <- sum(diag(cm)) / sum(cm)
  
  
  resultados <- rbind(
    resultados,
    data.frame(
      k = k,
      accuracy = acc
    )
  )
  
}


###############################################################
# RESULTADOS
###############################################################

resultados


###############################################################
# MATRICES DE CONFUSIÓN
###############################################################

matrices_conf


###############################################################
# 8. SELECCIÓN DEL MEJOR VALOR DE k
###############################################################

# Una vez evaluados los distintos modelos, necesitamos decidir
# cuál utilizaremos para realizar predicciones futuras.
#
# Recordemos:
#
# k = número de vecinos que participan en la votación.
#
# Este parámetro controla la complejidad del modelo.


###############################################################
# ¿QUÉ OCURRE SI k ES MUY PEQUEÑO?
###############################################################

# Supongamos:
#
# k = 1
#
# El algoritmo clasifica utilizando únicamente el vecino más
# cercano.
#
# Ventajas:
# - Captura detalles muy locales.
# - Se adapta mucho a los datos.
#
# Inconvenientes:
# - Muy sensible al ruido.
# - Muy sensible a valores atípicos.
# - Riesgo elevado de sobreajuste (overfitting).


###############################################################
# ¿QUÉ OCURRE SI k ES MUY GRANDE?
###############################################################

# Si aumentamos mucho el valor de k:
#
# Ventajas:
# - Decisiones más estables.
# - Menor influencia de observaciones atípicas.
#
# Inconvenientes:
# - Puede ignorar patrones interesantes.
# - Clasificaciones demasiado generales.
# - Riesgo de subajuste (underfitting).


###############################################################
# COMPROMISO ENTRE AMBOS EXTREMOS
###############################################################

# Nuestro objetivo es encontrar un equilibrio entre:
#
# k pequeño → modelo muy flexible
#
# k grande → modelo muy rígido
#
# No existe un valor universalmente óptimo.
#
# El mejor valor depende de:
#
# - Tamaño de la muestra.
# - Cantidad de ruido.
# - Número de variables.
# - Complejidad de los datos.
#
# Por este motivo evaluamos diferentes alternativas.


###############################################################
# SELECCIONAR EL k CON MAYOR ACCURACY
###############################################################

# Accuracy =
#
# Número de clasificaciones correctas
# -----------------------------------
# Número total de observaciones

mejor_k <- resultados$k[
  which.max(resultados$accuracy)
]

mejor_acc <- max(resultados$accuracy)

mejor_k  # o, en este caso, mejor_k=9
mejor_acc


###############################################################
# INTERPRETAR RESULTADOS
###############################################################

# Podemos inspeccionar la tabla completa.

resultados

# El valor de k seleccionado será aquel que consiga la mejor
# capacidad predictiva sobre observaciones que el modelo nunca
# ha visto durante el entrenamiento.


###############################################################
# VISUALIZACIÓN OPCIONAL
###############################################################

plot(
  resultados$k,
  resultados$accuracy,
  type = "b",
  pch = 19,
  col = "blue",
  xlab = "Número de vecinos (k)",
  ylab = "Accuracy",
  main = "Selección del mejor valor de k"
)

abline(
  v = mejor_k,
  col = "red",
  lty = 2,
  lwd = 2
)

# La línea roja identifica el valor finalmente seleccionado.


###############################################################
# 9. CLASIFICAR UN NUEVO ESTUDIANTE
###############################################################

# Supongamos que llega un nuevo candidato con las siguientes
# características.

nuevo <- data.frame(
  matematicas = 7.5,
  programacion = 6.0
)

nuevo


###############################################################
# NORMALIZACIÓN DEL NUEVO ESTUDIANTE
###############################################################

# Debemos utilizar exactamente las mismas estadísticas
# calculadas sobre el conjunto de entrenamiento.

nuevo_norm <- data.frame(
  
  matematicas =
    (nuevo$matematicas -
       mean(train$matematicas)) /
    sd(train$matematicas),
  
  programacion =
    (nuevo$programacion -
       mean(train$programacion)) /
    sd(train$programacion)
  
)


###############################################################
# PREDICCIÓN FINAL
###############################################################

recomendacion <- knn(
  train = train_x,
  test = nuevo_norm,
  cl = train_y,
  k = mejor_k
)

recomendacion


###############################################################
# INTERPRETACIÓN EMPRESARIAL
###############################################################

# El modelo busca estudiantes parecidos dentro del histórico.
#
# Después analiza qué curso siguieron esos estudiantes y utiliza
# esa experiencia para tomar una decisión.
#
# Si la mayoría de vecinos similares cursó el programa
# Avanzado, la recomendación será Avanzado.
#
# Si la mayoría cursó el programa Introductorio, la
# recomendación será Introductorio.
#
# k-NN es uno de los clasificadores más intuitivos porque toma
# decisiones de una forma muy parecida a como razonan las
# personas:
#
# "Busquemos casos parecidos del pasado y observemos qué ocurrió."
#
###############################################################

