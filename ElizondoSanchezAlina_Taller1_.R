#Ejercicio 1. Promedio de temperatura
#Obtenga la temperatura promedio de los pacientes y redondeado 1 un decimal. 
#Utilice datos de 6 pacientes con datos diferentes

#Simulador de datos ( 6 pacientes)
set.seed(1)
temperaturas <- runif(6, 36, 40)

#Temperatura promedio y redondeado a un decimal
promedio_temp <- mean(temperaturas, digits = 1 )

promedio_redondeo <- round(promedio_temp, digits = 1)

#Mostrar datos
#Lista de temperaturas
round(temperaturas, digits = 1)
#Promedio de temperaturas
promedio_redondeo

#Interpretación
cat("En base a la temperatura de cada uno de los 6 pacientes, se 
    obtuvo que la temperatura promedio de esta observación es de 38.1.")
   
#Ejercicio 2. Función para la glucosa

#Generar datos aleatorios utilizando seed(7) para 10 medidas de glucosa
set.seed(7)

#Obtener promedio glucosa dentro de un rango normal. 
glucosa <- rnorm(10,15,100)

#Redondear a un decimal.
promedio_glucosa <- mean (glucosa)
promedio_redondeo <-round(promedio_glucosa, digits = 1)

#Mostrar dato
promedio_redondeo

#Interpretación
cat("El promedio es de", promedio_redondeo, "para las 10 medidas de glucosa que se 
    encontraban entre 15 y 100")

#Ejercicio 3. Matriz de presion arterial
#Simulador de datos
set.seed(6)

# Uso de sample
datos <- sample(100:150, 12)
presion <- matrix(datos, nrow =4, ncol =3, byrow =TRUE)

#Promedio general
cat("Promedio general")
mean(presion)

#Nombre de filas y columnas
rownames (presion)<-c("Paciente 1","Paciente 2","Paciente 3","Paciente 4")
colnames (presion)<-c("Sistolica", "Diastolica", "Media")

#Promedio directo en la media 
presion[,"Media"]<-rowMeans(presion[,c ("Sistolica", "Diastolica")])
print (presion)

#Falta agregar el promedio de cada una por filas y columnas
cat("Promedio por filas")
promedios_pacientes <- rowMeans(presion)
print(promedios_pacientes)

cat("Promedio por columnas")
promedios_presion <- colMeans(presion)
print(promedios_presion)

#Interpretacion
cat("El promedio general de todas las presiones observadas es de" , mean(presion))
cat("El primer paciente, posee una sistólica 109 y diastólica de 144,
con una media de 126.5.")
cat ("El segundo  paciente, posee una sistólica 135 y diastólica de 102,
con una media de 118.5.") 
cat("El tercer paciente, posee una sistolica 145 y una diastolica de 133
con una media de 139.0")
cat("Y el cuarto paciente, posee una sistolica 126 y una diastolica de 146
con una media de 136.0")
cat("Por otra parte,el promedio en las columnas. Es decir, 
    el promedio total de la sistolica es de 128.75 y el de la diastólica es de 131.25")


#Ejercicio 4. Uso del factor para determinar la escala de dolor
#Leve, moderado, severo
# sample (21)

#Escala de dolor
set.seed(6)
dolor <- sample (c("Leve", "Moderado", "Severo"), size= 21, replace = TRUE)

#Niveles
f_dolor <-factor(dolor, levels = c("Leve", "Moderado", "Severo"), ordered = TRUE)

#Tabla 
table(f_dolor)

#Asignar a un dataframe 
dataframe_dolor <- data.frame(dol = f_dolor)

#Mostrar resultado el grafico de barras
#Llamar librería
library(ggplot2)
#Crear gráfico de barras
ggplot(dataframe_dolor, aes(x=dol ))+
  geom_bar(fill = "green")+
  labs(title = "Escala del dolor", x = "Grado", y = "N° casos")

#Interpretación
cat("El comportamiento de la escala de dolor es la siguiente:", "\n",
"En el nivel leve se identificaron 6 casos,
en el nivel moderado  10 casos
y en el nivel severo  5 casos.
Tomando en cuenta lo anterior, el nivel moderado es el que 
cuenta con más casos, reportando un total de 10. Mientras que
el nivel severo es el que tiene menor casos con un reporte de 5.")

#Ejercicio 5.Grafico de diagnosticos
#Usar ggplot para generar un grafico de diagnosticos
library(ggplot2)

#Usar set.seed(9)
set.seed(9)

#Usar sample(30)
#Tres tipos de resultado(COVID-19, DENGUE, GRIPE)
diagnosticos <- sample (c("COVID-19", "DENGUE", "GRIPE"), 30, replace = TRUE)

#Asignar a un dataframe los 30 casos
diagnostico <- data.frame(diag = diagnosticos)

#Resultado observar la frecuencia de casos por diagnostico
diagnostico$diag <-factor(diagnostico$diag,
levels = names(sort(table(diagnostico$diag), decreasing = TRUE)))

#Etiquetas
etiquetas <- as.data.frame (table(diagnostico$diag))
names(etiquetas)<- c("diag", "freq")

#Generar un grafico de barras, pintarlas de rojo, titulo Diagnósticos
ggplot(diagnostico, aes(x = diag)) +
  geom_bar(fill = "red") +
  geom_text(data = etiquetas, aes(x = diag, y = freq, label = freq), vjust = -0.5) +
  labs(title = "Diagnósticos", x = "Diagnósticos", y = "Frecuencia") +
  theme_minimal()

#Interpretación
cat("En el gráfico se pueden apreciar tres categorías o enfermedades. 
    Analizando su comportamiento, el dengue predomina con más de 13 casos, 
    seguido de la gripe con 9 casos y luego de cerca le sigue el COVID-19 con 8 casos")