##********************************Taller2********************************************** 
#################################Alina Elizondo Sánchez#################################



##********************************Ejercicio1********************************************** 
#1) Condicionales anidadas: triege de temperatura
#Datos generados
set.seed(123)

#rnorm
temperaturas <- round(rnorm(20, mean = 37, sd= 0.8), 2)

clasificar_temp <- function(temp){
  if (temp < 36){
    return ("Hipotermia")
  }else if(temp<=37.5){
    return ("Normal")
  }else{
    return ("Fiebre")
  }
}

#factor
clasifica <- factor(sapply( temperaturas,clasificar_temp), levels = c("Hipotermia", "Normal", "Fiebre"), ordered = TRUE)

#Dataframe
dataframe <- data.frame(temperaturas, clasifica)
print (dataframe)

cat("En este ejercicio se muestra una triada de 20 temperaturas, donde predominan 
    las temperaturas normales, con 13 registros, seguida por la fiebre con 5 y la hipotermia
    con 2 registros 
    ")

##********************************Ejercicio2********************************************** 
## Función 
clasificarIMC <- function(imc){
  if (imc < 18.5){
    return ("Bajo Peso")
  }else if(imc<25){
    return ("Normal")
  }else if(imc<30){
    return ("Sobrepeso") 
  }else{
    return ("Obesidad")
  }
}

##Vector sapply
sapply (c(17, 23,27,31), clasificarIMC)

##Mostrar con columnas
dataframe <- data.frame(IMC = imc_sapply, Clasificacion = clasificacion )
dataframe

cat("En este ejercicio nos proprorcionan  4 imc, los cuales se clasifican de 
    la siguiente forma: 
IMC Clasificacion
1  17     Bajo Peso
2  23        Normal
3  27     Sobrepeso
4  31      Obesidad")

#**********************************************Ejercicio 3**********************************************
#Simulador de datos
set.seed(123)

edad <- sample (40:85, 12, replace= TRUE)
pas <- round(rnorm(12, mean = 135, sd = 18), 1)
glucosa <- round(rnorm(12, mean = 115, sd = 20), 1)

#Dataframe
datafram <- data.frame(ID = 1:12, Edad= edad, Pas= pas, Glucosa = glucosa, BanderaRiesgo = NA)

#for
for (i in 1:nrow(datafram)) {
  if (datafram$Edad[i] > 65 && datafram$Pas[i] > 150 && datafram$Glucosa[i] > 150)
    {      datafram$BanderaRiesgo[i] <- "TRUE"
 } else {
      datafram$BanderaRiesgo[i] <- "FALSE"
 }
  
}

print (datafram)#mostrar resultado en datafram

cat("En este ejercicio se muestran 12 pacientes, de los cuales se toma en cuenta
    su Edad, Pas y  Glucosa. Para luego, hacer una evaluación sobre si se encuentran 
    en BanderaRiesgo. En este caso si la persona cumple con todas las siguientes 
    condiciones: es mayar de 65, posee un PAS de 140 y una glucosa de 140, se
    clasifica como en riesgo.De acuerdo, con lo obtenido, los
    12  pacientes están fuera de riesgo, porque no cuentan con las tres condiciones propuestas")


#**********************************************Ejercicio 4**********************************************
#*************************************Factores y tabla de frecuencia************************************
##Datos simulados
set.seed(123)

##Factor de diagnósticos
diagnosticos <- c("Gripe", "Dengue", "COVID-19", "ASMA")

##Factor de probabilidades
probabilidades <- c(0.45, 0.2, 0.25, 0.1)

##Simulados
simulados<- sample(diagnosticos,40, replace = TRUE, prob = probabilidades) #simular 40 diagnosticos

##Convertirlo a factor y calcular frecuencias
table(factor(simulados))

cat ("En este ejercicio, mediante datos simulados se toman en cuenta cuatro diagnósticos
     y cuatro probalilidades, con el proposito de calcular la frecuencia de cada enfermedad
     las cuales se obtienen los resultados mediante la siguiente tabla
     
    ASMA COVID-19   Dengue    Gripe 
       6       13        8       13  "
     )


#**********************************************Ejercicio 5**********************************************
#*************************************Regresión lineal simple (edad->PAS)***************************************
#Datos simulados de 120 pacientes
set.seed(123) # reproductividad
edad <- sample (20:80, 120, replace = TRUE) #Edades entre 20 y 80 años #120 pacientes
PAS <- 95 + 0.5 * edad + rnorm (120, mean = 50, sd = 10) # PAS = 95 + 0.5 * edad +N(0,10) 120 pacientes

#Creación de dataframe
datos <- data.frame(Edad = edad, Pas = PAS)

#Ajustar el modelo de regresion lineal
modelo <- lm(Pas ~ Edad, data = datos)
coef(modelo)

#Resumen del modelo ajustado
summary(modelo)

#Predecir con una edad especifica de 30 años
predict (modelo, newdata = data.frame(Edad = 30 ))

#Gráfica dispersión + recta de regresión
plot(datos$Edad, datos$Pas, 
     main = "Edad vs. PAS",
     xlab = "Edad", ylab = "PAS")
abline (modelo, col = "salmon") #uso de abline(modelo) para mostrar la recta

cat("Interpretación BI:En este caso el coeficiente de regresión Edad es
positivo(0.49633), lo cual indica una relación directa. 
    Es decir entre más años cumplidos, la presión sistólica aumenta en un 0,49633~ 0,50")

cat("Interpretación R^2:El coeficiente de determinación R^2 es 0.4037, no es ni un modelo 
     alto ni bajo es termino medio. Es decir refleja un 40% de variablidad a causa de la
    variable dependiente observada. Mientras el 60%, es por otras factores 
    no incluidos por el modelo o por ruido")












