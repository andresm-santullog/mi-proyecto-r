# apuntes de fonaments
# a falta de cuaderno hare la stats aqui



#9a) Es insesgado, porque el valor esperado de X1 va a ser el valor esperado de
#la poblacion. esto no esta tan claro

#9b) la varianza de x1 siempre es la misma, impepinablemente; es solo un dato y
#solo consideramos un numero, y por lo tanto aumentar el n no afecta a la
#dispersion posible de ese dato.

# 9.c) media de x es un estimador consistente si el limite del error Cuadratico
# medio tiende a cero cuando las observaciones tienden a infinito. esto es una
# propiedad asintótica, ya que tenemos que usar un límite a infinito. Otros no
# son propiedades asintoticas porque no necesitan hacer el limite de n a numeros
# indeterminados.

# pregunta; un estimador sesgado puede ser consistente?

# respuesta: tomando una distribucion, su centro (media), asumiendo normalidad,
# veremos que no coincide con el centro del estimador. la consistencia aquí es
# imposible de reducirla a cero no? bueno. algo tiene que suceder. el sesgo debe
# depender negativamente (en denominador) de n, para que se vaya reduciendo. en
# otras palabras la idea de consistencia es que la dispersion tienda a cero y el
# sesgo tienda a cero. que el estimador sea <<accurate>>. Very important!

# efectivamente el error cuadratico medio seria el sesgo generado al cuadrado
# sumado a la varianza. castigamos más el sesgo que la varianza, aunque bueno la
# varianza ya estaba al cuadrado.

#consistencia es igual a que en el limite, el estimador debe tener un valor
#esperado igual al valor esperado poblacional en el limite, y que su varianza
#debe converger a cero en el limite

#10.

# a)

#R: son insesgados ya que el estimador de la media de dos datos aleatorios, seria algo como

# 1/2*E(y1)+1/2*E(y2) = mu
# E(y1) = mu
# E(y2) = mu

# por lo tanto la suma de ambos da mu. como mu es igual a y gorrito, el
# estimador es insesgado. Todos comparten la misma caracteristica, solo
# tendriamos que sumar los quebrados multiplcado por mu que es resultado de
# aplicar el valor esperado del dato aleatorio (sacado de la normal) que da mu
# siempre y te suman 1 en cada caso. sumar 1.

#b) R: aqui basicamente lo que tendriamos que hacer es mirar cual de los 3
#generan una varianza mayor, aqui mirariamos si al sacar de la varianza los
#parametros quebrados al cuadrado generarian numeros mas pequeños. veremos que
#el primero tiene menor varianza, nos quedamos con ese!

# c) Como los tres son insesgados, escogeriamos el mas eficiente. es decir, y gorrito.


# 11.

# Intervalos de confianza.

# con los 3 intervalos de confianza mirariamos como de seguros estamos de que
# obtendremos datos dentro de un segmento; el asunto trata de que menos seguros
# estamos de conseguir un dato entre dos valores cuanto menor sea ese intervalo.
# pero cuanto mayor es el segmento, mas nivel de confianza tenemos.

# con una normal estandar (datos estandarizados) podremos calcular valores [-z]
# y [z] que nos valgan de limite, esos z tienen que tener dentro de la
# distribucion, un 95%. que seria el nivel de confianza que estamos buscando. el
# 95% es arbitrario, es un nivel que gusta.

# a veces 90, 95, 99 %. Si aplicamos algunas cosillas que hemos visto en la
# Distr normal estandar, podemos obtener el Z. esto daría 1.96, si no recuerdo
# mal.


#12 

media <- 165
s <- 45    # desviación típica muestral
n <- 71   # tamaño de la muestra

t_critico <- qt(0.95, df = n - 1)
margen <- t_critico * s / sqrt(n)

c(inferior = media - margen, superior = media + margen)

#13

media <- 242
s <- 23^(1/2)    # desviación típica muestral
n <- 101   # tamaño de la muestra

t_critico <- qt(0.95, df = n - 1)
margen <- t_critico * s / sqrt(n)

c(inferior = media - margen, superior = media + margen)
margen

#deberia tener razon con un nivel de significancia de 5 %, ya que el margen de
#la muestra nos da de 240 a 243. menores a 250.

#esto seria usar contraste de hipotesis. hipotesis nula, hipotesis alternativa.

#H_0
#### mu NO es menor a 250 euros [mu >= 250] ----- da igual si es igual o no...
#H_a
#### mu es menor a 250 euros [mu < 250] #la que se quiere mirar.

#el contraste de igualdad ha de ser SIEMPRE incluido en H_0 por tanto  vemos si
#se rechaza o no con grados de significancia. vemos los pvalores entonces no?


# alpha es la probabilidad de error realmente, pero es un error de tipo,
# rechazar la H_0 cuando es nula. este es un error de falso positivo, es decir
# TYPE I ERROR

# mientras que el falso negativo es afirmar la alternativa cuando esta es falsa,
# TYPE II ERROR

#el alpha en este caso es la probabilidad de obtener un error de tipo I. para
#errores tipo II se le llama beta, o potencia del contraste. este es mas turbio.

#el tema esta que no podemos controlar los dos a la vez. si empequeñecemos uno
#aumentamos el otro. por eso fijamos el tipo I.

###
#BUENO.

#para el contraste de hipotesis, una vez sabemos cual es la nula y cual es la
#alternativa, tenemos que ver que estamos usado para comparar. que queremos
#saber? en este caso la media poblacional. pero conocemos la muestral, y usamos
#el estimador de la media muestral para inferir sobre poblacion. aqui el asunto
#es, cual es el estadistico de contraste del estimador que estamos usando para
#saber una propiedad de los datos poblacionales? en este caso queremos inferir
#sobre la media poblacional, luego usamos la media muestral, luego como usamos
#el estimador de la media muestral, tenemos que pensar QUE ESTADISTICO DE
#CONTRASTE tiene asociado este estimador? por tanto aqui, para la media
#muestral, hemos de ir a buscar el estadistico que usa la t de student al tener
#dentro de sus intervalos una varianza muestral que es chi cuadrado y la media
#muestral que sigue una distribucion normal. por tanto usamos la t de student.

#Al final lo que sucede es que tenemos que comparar el estadistico de contraste
#con la distribucion t de student. Aqui la t de student nos va a decir si el
#estadistico es OK y la nula es falsa o viceversa, a ver que tiene que pasar
#para que se rechace o no la nula.

#all in all, en el caso de que tenemos q usar t de student, estaremos mirando si
#el estadistico SIGUE esa distribucion. Entonces que está ocurriendo?

#si la nula es cierta, la distribucion del estadistico se parece a t de student
#en n-1 grados de libertad (ese es 95% de confianza)

# si no es cierta, la distribucion del estadistico NO SE PARECE. El error viene
# cuando la distribucion le pasa algo. que algo?

#se parecera todo bastante a mirar las probabilidades de las cosas que caen en
#intervalos de una normal, pero esta vez la distr es t de student. el calculo
#del numero de t student en 5% de confianza no se cual es. en la normal era
#1.96, pero aqui era otra cosa.

#toda esta explicacion era para ver si efectivamente era 250 la media.

#lo suyo seria mirar que, ya que es para saber si está por un lado de la cola
#(porque no es un igual), tenemos que hacer el t de student con otra cosa

#aqui el alpha se acumula en un de las dos colas y el calculo del t de student
#ya no se hace con 1-alpha /2 sino por 1-alpha directos, y nos da un numero mas
#cercano a la media.





