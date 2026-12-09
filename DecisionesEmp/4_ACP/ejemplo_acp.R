# ============================================================
# ANÁLISIS DE COMPONENTES PRINCIPALES (PCA)
# ============================================================
#
# OBJETIVO
# --------
# Supongamos que queremos analizar el rendimiento global de un
# grupo de alumnos evaluados en distintas habilidades:
#
# - Matemáticas
# - Lectura
# - Programación
# - Comunicación
# - Creatividad
#
# Estas variables están probablemente relacionadas entre sí.
# Por ejemplo, un alumno con buenos resultados en Matemáticas
# podría también tener buenos resultados en Programación.
#
# El PCA (Principal Component Analysis) nos ayuda a:
#
# 1. Reducir la dimensionalidad del problema.
# 2. Detectar patrones de rendimiento.
# 3. Sintetizar varias variables en pocos indicadores.
# 4. Visualizar mejor los individuos.
#
# ============================================================


# ============================================================
# 1. LIMPIAR EL ENTORNO DE TRABAJO
# ============================================================

# Eliminamos todos los objetos existentes en memoria para
# garantizar la reproducibilidad del ejercicio.

rm(list = ls())


# ============================================================
# 2. CARGAR LIBRERÍAS
# ============================================================

# ggplot2 se utilizará para generar visualizaciones.

library(ggplot2)


# ============================================================
# 3. CREAR EL CONJUNTO DE DATOS
# ============================================================

# Cada fila representa un alumno.
# Cada columna representa una habilidad evaluada.
#
# Las puntuaciones están expresadas sobre una escala común
# (0-100).

datos <- data.frame(
  Matematicas = c(90, 85, 78, 92, 88, 76, 95, 89, 84, 91),
  Lectura     = c(80, 75, 70, 85, 78, 72, 88, 82, 76, 83),
  Programacion= c(95, 90, 85, 98, 92, 80, 99, 94, 88, 96),
  Comunicacion= c(70, 65, 60, 75, 68, 62, 78, 72, 66, 74),
  Creatividad = c(85, 80, 75, 88, 82, 78, 90, 86, 79, 87)
)

# Visualizamos los datos

datos


# ============================================================
# 4. APLICAR PCA
# ============================================================

# Utilizamos la función prcomp().
#
# center = TRUE
# Restamos la media a cada variable para centrar los datos.
#
# scale. = TRUE
# Estandarizamos las variables para que todas tengan
# desviación típica igual a 1.
#
# Esta opción es especialmente recomendable cuando:
#
# - Las variables tienen unidades diferentes.
# - Las escalas de medida son distintas.
# - Queremos evitar que una variable domine al resto.

pca_resultado <- prcomp(
  datos,
  center = TRUE,
  scale. = TRUE
)


# ============================================================
# 5. EXAMINAR LA VARIANZA EXPLICADA
# ============================================================

# Una de las primeras preguntas que debemos responder es:
#
# ¿Cuánta información conserva cada componente principal?
#
# PCA construye nuevos ejes (PC1, PC2, PC3, ...)
# que capturan progresivamente la máxima variabilidad
# posible de los datos.

summary(pca_resultado)

# Interpretación:
#
# - PC1 es el componente más importante.
# - PC2 explica la máxima varianza restante.
# - Y así sucesivamente.
#
# Normalmente nos interesa comprobar si los primeros
# componentes concentran una gran parte de la información.
#
# Por ejemplo:
# Si PC1 explica el 80% y PC2 el 15%,
# entonces ambos componentes resumen el 95% de la información
# original.


# ============================================================
# 6. ANALIZAR LOS LOADINGS
# ============================================================

# Los loadings indican cuánto contribuye cada variable
# original a cada componente principal.
#
# Son equivalentes a los coeficientes utilizados para
# construir cada componente.

pca_resultado$rotation

# Interpretación:
#
# Valores altos en valor absoluto indican una contribución
# importante de esa variable.
#
# Que un loading sea negativo no significa que la variable
# sea "mala" ni que tenga una relación negativa con el fenómeno estudiado.
# En PCA, el signo es arbitrario.
#
# Por ejemplo:
#
# PC1 = -0.45·Matemáticas +
#       -0.45·Lectura +
#       -0.44·Programación +
#       ...
#
# Todas las cargas son similares,
# PC1 es claramente una medida de rendimiento global del alumno.
#
# Si aparecen signos opuestos,
# el componente podría estar reflejando un contraste
# entre distintas habilidades.
#
# PC2 es un contraste de mates y programación contra comunicación
# y creatividad: Un alumno con PC2 alto es fuerte en mates y programación
# y relativamente más flojo en comunicación y creatividad
#
#
# ============================================================
# 7. SCREE PLOT
# ============================================================

# Extraemos la proporción de varianza explicada.

varianza_explicada <- summary(pca_resultado)$importance[2,]

varianza_explicada

# Construimos un data frame para la visualización.

df_scree <- data.frame(
  Componente = paste0("PC", 1:length(varianza_explicada)),
  VarianzaExplicada = varianza_explicada
)

# Generamos el Scree Plot.

ggplot(df_scree,
       aes(x = Componente,
           y = VarianzaExplicada)) +
  
  geom_bar(
    stat = "identity",
    fill = "steelblue"
  ) +
  
  labs(
    title = "Scree Plot",
    subtitle = "Varianza explicada por cada componente principal",
    x = "Componente Principal",
    y = "Proporción de varianza explicada"
  ) +
  
  theme_minimal()

# Interpretación:
#
# Buscamos identificar cuántos componentes merece la pena
# conservar.
#
# Una situación habitual es que los dos primeros componentes
# expliquen la mayor parte de la información.
#
# Si los componentes posteriores aportan muy poca varianza,
# pueden descartarse sin perder demasiada información.


# ============================================================
# 8. OBTENER LAS COORDENADAS DE LOS ALUMNOS
# ============================================================

# pca_resultado$x contiene las coordenadas de cada alumno
# en el nuevo sistema de referencia definido por los
# componentes principales.

df_scores <- data.frame(
  pca_resultado$x[, 1:2]
)

# Creamos etiquetas para identificar cada alumno.

df_scores$Alumno <- paste0(
  "Alumno",
  1:nrow(df_scores)
)

head(df_scores)

# Cada alumno queda representado mediante:
#
# - Una coordenada en PC1
# - Una coordenada en PC2
#
# Estas coordenadas sustituyen a las cinco variables
# originales para la representación gráfica.


# ============================================================
# 9. PORCENTAJE DE VARIANZA DE PC1 Y PC2
# ============================================================

# Lo utilizaremos para etiquetar los ejes del gráfico.

var_exp <- summary(pca_resultado)$importance[2, 1:2] * 100

var_exp <- round(var_exp, 2)

var_exp


# ============================================================
# 10. REPRESENTAR LOS ALUMNOS EN EL ESPACIO PCA
# ============================================================

ggplot(
  df_scores,
  aes(
    x = PC1,
    y = PC2,
    label = Alumno
  )
) +
  
  geom_point(
    color = "blue",
    size = 3
  ) +
  
  geom_text(
    vjust = -0.5
  ) +
  
  labs(
    title = "Representación de los alumnos en el espacio PCA",
    x = paste0("PC1 (", var_exp[1], "%)"),
    y = paste0("PC2 (", var_exp[2], "%)")
  ) +
  
  theme_minimal()

# Interpretación:
#
# Alumnos cercanos:
# -> presentan perfiles similares.
#
# Alumnos alejados:
# -> presentan perfiles diferentes.
#
# Agrupaciones:
# -> pueden indicar perfiles de rendimiento parecidos.
#
# Valores altos en PC1:
# -> suelen corresponder a alumnos con mayor puntuación
#    en las variables que más contribuyen a ese componente.


# ============================================================
# 11. BIPLOT
# ============================================================

# El biplot combina simultáneamente:
#
# - Los individuos (alumnos)
# - Las variables (habilidades)
#
# en un mismo gráfico.

biplot(
  pca_resultado,
  scale = 0
)

# ============================================================
# INTERPRETACIÓN DEL BIPLOT
# ============================================================
#
# FLECHAS (VARIABLES)
# -------------------
#
# Cada flecha representa una habilidad.
#
# La dirección indica hacia dónde aumentan los valores
# de la variable.
#
# La longitud indica cuánto contribuye la variable a los
# componentes representados.
#
#
# ÁNGULO ENTRE FLECHAS
# --------------------
#
# Ángulo pequeño:
# -> correlación positiva alta.
#
# Flechas en direcciones opuestas:
# -> correlación negativa.
#
# Flechas aproximadamente perpendiculares:
# -> escasa o nula correlación.
#
#
# POSICIÓN DE LOS ALUMNOS
# -----------------------
#
# Un alumno situado en la dirección de una flecha suele tener
# un valor elevado en esa variable.
#
# Por ejemplo:
#
# Si un alumno aparece cerca de la flecha de Programación,
# probablemente obtenga una puntuación alta en Programación.
#
#
# CONCLUSIÓN EMPRESARIAL / ANALÍTICA
# ----------------------------------
#
# PCA permite transformar un conjunto amplio de variables
# correlacionadas en unos pocos indicadores sintéticos.
#
# Esto facilita:
#
# - Segmentar individuos.
# - Detectar perfiles.
# - Visualizar patrones ocultos.
# - Reducir la complejidad del análisis.
#
# En contextos empresariales se emplea frecuentemente para:
#
# - Segmentación de clientes.
# - Análisis de competencias.
# - Construcción de índices compuestos.
# - Reducción de variables antes de clustering o modelos
#   predictivos.
#
# ============================================================