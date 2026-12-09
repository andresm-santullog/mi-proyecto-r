####################################################################################################
### Análisis de Componentes Principales ###
####################################################################################################
rm(list=ls()) ## limpia la base de datos del R
cat("\014") ## limpia la pantalla del R
## Define el directorio del archivo ##
setwd("C:/Users/usuario/Escritorio")

####################################################################################################
### Ej. 1 - Crímenes en EE.UU.###
####################################################################################################
# Carga la library "graphics"
library(graphics)
# Se utilizarán los datos "USArrests" de detenciones por cada 100,000 habitantes por asalto, 
# asesinato y violación en cada uno de los 50 estados de EE.UU en 1973.
# También se da el porcentaje de la población que vive en áreas urbanas.
# Vamos a estimar un modelo de componentes principales para estas cuatro variables
# mediante el comando "prcomp":

prcomp(USArrests)  # poco adecuado
## Las varianzas de los datos cambian por orden de magnitud, por lo que es importante
## estandarizar las variables

# Vamos a nombrar este comando de "acp" para guardar los resultados

# Vamos a poner el símbolo "$" después de la variable para ver cuáles son los
# cálculos que hace el comando "prcomp()". 

#"acp$sdev" recoge las desviaciones # típicas de los C.P.s 
# (la raíz cuadrada de los valores propios), mientras que acp$rotation
# recoge la matriz de coeficientes de las variables (cuyos vectores columnas son
# los valores propios).
# Recoge los valores propios de los coeficientes principales. Según la regla del 
# valor medio, ¿cuántos C.P.s elegimos?

# Vamos a utilizar el comando "summary()" en el comando "prcomp", y luego
# guardaremos el resultado nombrándolo como "res":


# Recoge solo la tercera fila de "res$importance", que corresponde a la proporción acumulada
# de la varianza explicada.


# Vamos a hacer el gráfico de sedimentación de los valores propios de los C.P.
screeplot(acp, type = "l", main = "Varianzas de los Componentes Principales",
          col = "blue", cex.main = 0.8)
# Vamos a hacer una línea horizontal en "y=1" para aplicar la regla del valor medio

legend("topright", legend=c("Valor propio= 1"),
       col=c("red"), lty=5, cex=0.6)
# Puesto que se ha elegido 2 C.P., calcula las comunalidades de los 2 C.P.:
## (1) Obtén la matriz de coeficientes de PC1 y PC2:

## (2) Calcula las comunalidades:


# Haz un diagrama de los C.P.s ("scale=0" asegura que los vectores están estandarizados para
# representar los coeficientes)


# Los CPs son únicos hasta un cambio de signo, así que haremos los siguientes cambios:
acp$rotation=-acp$rotation
acp$x=-acp$x
biplot(acp, scale=0)
# También se puede calcular la proporción de la varianza explicada (pve):

# Vamos a hacer el gráfico de la pve:
plot(pve, xlab="Número de Componentes Principales ", ylab="Proporción de la Varianza Explicada", 
     ylim=c(0,1), col = "blue", type="o")
plot(cumsum(pve), xlab="Número de Componentes Principales ", ylab="Proporción de la Varianza Explicada", 
     ylim=c(0,1), col = "blue", type="o")

####################################################################################################
### Ej. 2 - PC1Test###
####################################################################################################
rm(list=ls()) ## limpia la base de datos del R
cat("\014") ## limpia la pantalla del R
## Define el directorio del archivo ##
setwd("C:/Users/usuario/Escritorio")
# Carga los datos
load("pc1test.RData")
# (1) Haz una matriz de correlación de las variables

# (2) Haz un análisis de CPs. Presenta el gráfico de sedimentación de las varianzas y la
# tabla de la varianza explicada


screeplot(acp, type = "l", main = "Varianzas de los Componentes Principales",
          col = "blue", cex.main = 0.8)
abline(h = 1, lty=5,col="red")
legend("topright", legend=c("Valor propio= 1"),
       col=c("red"), lty=5, cex=0.6)
# (3) Basándose en los resultados arriba, ¿cuántos componentes utilizarías? Presenta la 
# matriz de los componentes seleccionados. Comente los resultados.

# (4) Calcule las comunalidades. Comente los resultados.


# (5) Calcule la matriz de correlación entre los componentes y las variables.
##Interprete los componentes obtenidos y la representatividad de las variables en los mismos.
# Nómbrala de "corr_cpvar"
corr_cpvar = matrix(data = NA, nrow = 6, ncol = 3)



##Loop#
# https://www.youtube.com/watch?v=wxds6MAtUQ0&ab_channel=Codecademy


# Asigna los nombres de las columnas de "corr_cpvar" mediante el comando "colnames"
colnames(corr_cpvar) <- c("CP1", "CP2", "CP3")
##########################################################################
## Exportación de los resultados al Excel ##
##########################################################################
# (6) Crea una matriz de varianza explicada de los C.P. con las siguientes 
# columnas: (i) Varianza del C.P.; (ii) % de la Varianza Total; y
# (iii) % Acumulado de la Varianza Total. Nómbrala de "V"
resumen <- summary(acp)



# (7) Asigna los nombres de las columnas de "V" mediante el comando "colnames"

# (8) Crea una matriz con la correlación de los C.P.s en la primera columna y 
# sus comunalidades en la última columna. Nómbrala de "PC"


# (9) Exporta los resultados a un archivo de Excel. Carga la library "openxlsx" y 
# agrupa los siguientes conjuntos de resultados mediante el comando "list()": 
#  (i) Matriz de correlaciones ("sheet1"); 
# (ii) Matriz de Varianza Total "V" ("sheet2"); y 
# (ii) Matriz de Componentes Principales "PC" ("sheet3").
# A continuación, guarda el archivo en Excel por medio del comando "write.xlsx".
# Nombra el archivo en Excel de "Resultados_EJ2.xlsx".
library(openxlsx)


####################################################################################################
### Ej. 3 - Polución###
####################################################################################################
rm(list=ls()) ## limpia la base de datos del R
cat("\014") ## limpia la pantalla del R
## Define el directorio del archivo ##
setwd("C:/Users/usuario/Escritorio")
# Carga los datos
load("polucion.RData")
# (1) Edita los datos. Crea una base de datos con el nombre "datos" que incluya 
# solo datos numéricos. Calcula la matriz de correlación.

# (2) Haz un análisis de CPs. Presenta el gráfico de sedimentación de las varianzas y la
# tabla de la varianza explicada





# (3) Basándose en los resultados arriba, ¿cuántos componentes utilizarías? Presenta la 
# matriz de los componentes seleccionados. Comente los resultados.

# (4) Calcule las comunalidades. Comente los resultados.


# (5) Calcule la matriz de correlación entre los componentes y las variables.
##Interprete los componentes obtenidos y la representatividad de las variables en los mismos.
# Nómbrala de "corr_cpvar"
corr_cpvar = matrix(data = NA, nrow = 6, ncol = 2)

# Asigna los nombres de las columnas de "corr_cpvar" mediante el comando "colnames"

# (6) ¿Compare las comunalidades de 3 y 4 C.P.s con la de 2 C.P.s.
# ¿Convendría añadir más componentes principales?


# (7) Crea una matriz de varianza explicada de los C.P. con las siguientes 
# columnas: (i) Varianza del C.P.; (ii) % de la Varianza Total; y
# (iii) % Acumulado de la Varianza Total. Nómbrala de "V"




# Asigna los nombres de las columnas de "V" mediante el comando "colnames"


# (8) Crea una matriz con la correlación de los C.P.s en la primera columna y 
# sus comunalidades en la última columna. Nómbrala de "PC"


# (9) Exporta los resultados a un archivo de Excel. Nombra el archivo en Excel de 
# "Resultados_EJ3.xlsx".
library(openxlsx)


####################################################################################################
### Ej. 4 - Satisfacción###
####################################################################################################
rm(list=ls()) ## limpia la base de datos del R
cat("\014") ## limpia la pantalla del R
## Define el directorio del archivo ##
setwd("C:/Users/usuario/Escritorio")
# Carga los datos
load("satisfaccion.RData")
# (1) Calcula la matriz de correlación. ¿Por qué hay muchos NAs? Modifica algún parámetro de
# la función "cor()" para corregir este problema.
datos = pcegt_satisfaccion


# if use has the value "pairwise.complete.obs" then the correlation between each pair of 
# variables is computed using all complete pairs of observations on those variables.

# (2) Usa la función "summary()" en la matriz de correlación para extraer información
# de la correlación entre las variables.

# (3) Haz un análisis de CPs. ¿Por qué sale un error? Usa el comando "na.omit" para corregir el error.
# Presenta el gráfico de sedimentación de las varianzas y la tabla de la varianza explicada







# (4) Basándose en los resultados arriba, ¿cuántos componentes utilizarías? Presenta la 
# matriz de los componentes seleccionados. Comente los resultados.

# (5) Calcule la matriz de correlación entre los componentes y las variables.
# Nómbrala de "corr_cpvar". 
corr_cpvar = matrix(data = NA, nrow = 28, ncol = 8)
##Loop#


# Asigna los nombres de las columnas de "corr_cpvar" mediante el comando "colnames"
colnames(corr_cpvar) <- c("CP1", "CP2", "CP3", "CP4", "CP5", "CP6", "CP7", "CP8")
# Asigna los nombres de las filas de "corr_cpvar" mediante el comando "rownames"

# (6) Calcule las comunalidades. Comente los resultados.
# ¿Convendría añadir más componentes principales?



# (7) Crea una matriz de varianza explicada de los C.P. con las siguientes 
# columnas: (i) Varianza del C.P.; (ii) % de la Varianza Total; y
# (iii) % Acumulado de la Varianza Total. Nómbrala de "V"




# (8) Crea una matriz con la correlación de los C.P.s en la primera columna y 
# sus comunalidades en la última columna. Nómbrala de "PC"


# (9) Exporta los resultados a un archivo de Excel. Nombra el archivo en Excel de 
# "Resultados_EJ4.xlsx".
library(openxlsx)

