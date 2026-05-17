#===============================================================
#Taller #4
#Alina Elizondo Sánchez
#===============================================================

#********************************************************
#Ejercicio 1. Estructura báscia de la serie Ideaths
#cargar la serei Ideaths y estructura: clase, frecuencia, inicio finalDefaultMethod(analizar sumary)
#Cargar el dataset
data("ldeaths")
ldeaths

class(ldeaths) #class

frequency (ldeaths) #frecuencia

start (ldeaths) #inicio

end (ldeaths) #fin

summary(ldeaths) #resumen

#Interpteción:
cat("Mediante la carga del dataset ldeaths se puede trabajar series temporales
    de forma general, como por dos grupos(masculinos y femeninos. Con la función 
    class, se puede conocer la estructura de los datos, en este caso es un ts
    (un objeto). Seguidamente, la función frequency, permite observar la 
    frecuencia, en este caso es 12. Mientras, que start y end, muestran el
    comienzo y final temporal de la serie, en este caso comienzan desde enero de
    1974 y finalizan en diciembre de 1979. Por último, summary permite crea un
    resumen estadístico integrado por el mínimo,  el primer cuartil,la mediana,
    el promedio, el tercer cuartil y el máximo.
    En este caso la menor cantidad de muertes presentadas en un año fueron 1300 
    y la cantidad mayor de muertes fue de 3891. El primer cuartil es de  1552 y 
    el tercero es de 2552. Por último, la mediana 1870 y el promedio es 2057. 
    Esto quiere decir que se presentan valores extremos que alteran el promedio,
    ya que este supera la mediana")


#*********************************************************
#Ejercicio 2. Totales anuales y gráfico de barras
#Calcular el total anual de muertes por 
#enfermedades y representarlo con un gráfico de barras
#¿Cuál sería el verano con más muertes y con menos muertes?

#Totales anuales
total_muertes <-aggregate(ldeaths, nfrecuency =1, FUN=sum)
total_muertes

#Grafico
grafico <- barplot(as.vector(total_muertes),
        names.arg = time(total_muertes),
        xlab = "Año",
        ylab = "N° muertes anuales",
        main = "Total de muertes anuales", col = "purple")

#Etiquetas
text(x = grafico,
     y = as.vector(total_muertes),
     labels = as.vector(total_muertes),
     col = "black",
     pos = 1,
     cex = 1) #tamanño de fuente

#Interpretación:
cat("El año 1974 fue el que mayor muertes registro. Mientras que, 
    el año que tuvo menos muertes fue 1977.")



#********************************************************
#Ejercicio 3. Comparación de series por sexo (mdeaths vs fdeaths)
#Enunciado: Combinar mdeaths y fdeaths en un data frame largo y generar
#un gráfico de líneas comparando las series por sexo.
#Resultado esperado: Gráfico con dos líneas:
#  Hombres: valores más altos
#Mujeres: valores más bajos

#Grafico
data_serie <- data.frame(mujeres = fdeaths, hombres = mdeaths)
ts.plot(fdeaths,mdeaths, col= c ("purple", "blue"), lty = 1,
xlab = "Año",
ylab = "Muertes mensuales",
main = "Comparación de series por sexo")

#legend ("topright", legend = c("Mujeres","Hombres"),
#col= c("purple", "blue"), lty =1, lwd = 2)

#Interpretación
cat("Ambos sexos presentan comportamientos similares en cuanto patrones
estacionales que suben y bajan de forma constante. No obstante, los hombres
(en azul) presentan valores más altos en comparación con
las mujeres(en morado). Es decir, existen más fallecimientos en masculinos")



#********************************************************
#Ejercicio 4. Promedios móviles (3, 6 y 12 meses)
#Enunciado Aplicar promedios móviles de 3, 6 y 12 meses a ldeaths y 
#graficar la serie original junto a las versiones suavizadas.
#Describa los resultados según Promedio Móviles con 3, 6 y 12.
if (!require("zoo")) install.packages("zoo")
library(zoo)
# Calcular promedio móvil 3 
serie <-zoo(ldeaths)
media_movil_3 <- rollmean(ldeaths, k = 3,
                          fill = NA, align = "center")
# Calcular promedio móvil6 
media_movil_6 <- rollmean(ldeaths, k = 6, 
                          fill = NA, align = "center")
# Calcular promedio móvil 12
media_movil_12 <- rollmean(ldeaths, k = 12,
                           fill = NA, align = "center")

# Graficar
ts.plot(serie,
        xlab="Año",
        ylab="Muertes totales",
        main= "Suavización con promedio móvil en ldeaths")
points(serie)
lines(media_movil_3, 
      col="red",
      lwd=2)
lines(media_movil_6, 
      col="yellow",
      lwd=2)
lines(media_movil_12, 
      col="blue",
      lwd=2)
# Interpretación:
cat("En este caso se presentan tres ventanas(3, 6 y 12). Cabe mencionar que
una ventana más amplia produce un suavizamiento más fuerte y que una estrecha 
suaviza menos, pero guarda más detalles. En cada una de ellas, se pueden ver 
tendencias o ciclos de largo plazo.En el gráfico, la línea (negra) ilustra la
serie original. En base a esto se observa la ventana 3 (rojo),al ser una ventana
pequeña, el suavizamiento es leve, por lo que se muestra muy similar a la 
original. En ambas se puede notar, una tendencia decreciente y creciente, ya que 
se puede asimilar que en ciertas épocas el pico de muertes es muy alto y en otras
es bajo. Por otro lado, la ventana 6(amarilla), reduce un poco esos picos, 
mostrándolos menos significativos en comparación con la ventana 3, esto es porque
se ha reducido el ruido. Por último, la ventana 12(azul), ha suavizado demasiado
    la serie, está a quedado sin ruido y se han eliminado detalles de la original,
    tanto así, que la tendencia no es ni creciente no decreciente")



#********************************************************
#Ejercicio 5. Desarrolle el método de suavización exponencial simple,
#exponencial doble y exponencial triple (Holt-Winters),
#siguiendo los aspectos siguientes:
#Aplicar suavización exponencial simple a ldeaths 
#y comparar la curva suavizada con la serie original.
#Ajustar un modelo de suavización exponencial de Holt
#(nivel + tendencia) a ldeaths y evaluar la tendencia.
#Ajustar un modelo Holt-Winters (aditivo) a ldeaths 
#y observar nivel, tendencia y estacionalidad.

#Cargar librería
library (forecast)

# Método de suavización exponencial simple (SES)

metodo_ses <- ses(ldeaths, alpha= 0.3, initial = "simple")

alpha <- 0.2
Y <- ldeaths [1:12]
S <- numeric (length(Y))
S [1]<- Y [1]
for(t in 2:length(Y))
  S[t] <- alpha * Y[t] + (1-alpha)*S[t-1]

round(cbind(Y,S),1)

# Gráfico modelo exponencial simple contra serie original
plot(ldeaths, col = "gray", main = "Modelo exponencial simple & Valores originales")
lines(fitted(metodo_ses), col = "red", lwd = 2)
legend ("topright", 
        legend = c("Observado", "Modelo simple"),
        col = c("gray", "red"),
        lty = 1, lwd = 2)


#Modelo exponencial doble
holt_model <- HoltWinters(ldeaths, beta=NULL, gamma= FALSE)
modelo_doble <- holt(ldeaths, beta=0.2, initial ="optimal")

# Gráfico modelo exponencial doble contra serie original
plot(ldeaths, col = "gray", main = "Modelo exponencial doble & Valores originales")
lines(fitted(modelo_doble), col = "blue", lwd = 2)
legend ("topright", 
        legend = c("Observado", "Modelo doble"),
        col = c("gray", "blue"),
        lty = 1, lwd = 2)

#Modelo exponencial triple
modelo_triple <- HoltWinters(ldeaths, seasonal ="additive")
modelo_triple$alpha; modelo_triple$beta; modelo_triple$gamma #parámetros de suavización

Ideaths_fitted <- modelo_triple$fitted[,"xhat"]

#Gráfico modelo exponencial triple contra serie original
plot(ldeaths, col = "gray", main = "Modelo exponencial triple & Valores originales")
lines(modelo_triple$fitted[,"xhat"], col = "green", lwd = 2)
legend ("topright", 
        legend = c("Observado", "Modelo triple"),
        col = c("gray", "green"),
                lty = 1, lwd = 2)

#Gráfico comparativo de los tres tipos de modelos exponenciales
library(forecast)
library(ggplot2)

# Ajustes
metodo_ses <- ses(ldeaths)
modelo_doble <- holt(ldeaths)
modelo_triple <- HoltWinters(ldeaths, seasonal="additive")

# Extraer fitted del Holt-Winters (solo la columna xhat)
fitted_hw <- ts(modelo_triple$fitted[,"xhat"], start=start(ldeaths), frequency=frequency(ldeaths))

# Graficar
autoplot(ldeaths) +
  autolayer(fitted(metodo_ses), series="SES", color="red") +
  autolayer(fitted(modelo_doble), series="Holt", color="blue") +
  autolayer(fitted_hw, series="HW aditivo", color="green") +
  labs(title="Comparación de métodos exponenciales de suavización",
       y="Muertes", x="Tiempo") +
  theme_minimal()

# Interpretación:
cat("La línea en negro representa la serie original, la línea roja la serie por 
    el método de suavización exponencial simple, la línea azul el método de 
    suavización exponecial doble y la línea verde el método de suavización 
    exponecial triple. Entonces conocido eso se puede ver que tanto la 
    exponencial simple como siguen el mismo patrón que la serie orginal,
    esto es porque la simple, no lleva ni tendencia ni estacionalidad, sino
    que se encarga de seguir el mismo nivel de la original. Por su parte, la
    doble  incluye el nivel y la tendencia.Mientras que la exponecial triple, difiere 
    de algunos picos de la serie original, esto es porque incluye nivel, 
    tendencia y estacionalidad. Cada uno tiene su propia según el o los
    elementos que tenga una serie estudiada, en este caso el dataset ldeaths, 
    posee nivel, tendencia y estacinalidad, por lo que el método de 
    suavizamiento más adecuado es el triple")