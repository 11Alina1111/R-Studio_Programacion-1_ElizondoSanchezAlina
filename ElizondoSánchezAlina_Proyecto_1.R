#PROYECTO 1_ALINA ELIZONDO SANCHEZ
#PROYECTO 1: ANÁLISIS DE DATOS ESTADÍSTICOS HOSPITALARIOS
#DE PACIENTES DE DIFERENTES REGIONES DE COSTA RICA 
#SEGÚN ENFERMEDADES  

#semilla inicial de datos 
set.seed(123) 
# Paquetes ( deberá instalar) 
#install.packages(c("dplyr","ggplot2","lubridate","broom")) 
#install.packages("zoo") 

library(dplyr) 
library(ggplot2) 
library(lubridate) 
library(broom) 
library(zoo) 
# ------------------------------ 
# 0) Generación de datos simulados que usará el estudiante. 
# ------------------------------ 
n <- 200 
sexo <- sample(c("F","M"), n, replace = TRUE, prob = c(0.55, 0.45)) 
edad <- pmin(pmax(round(rnorm(n, mean = 45, sd = 18)), 18), 90) 
talla_m <- pmin(pmax(round(rnorm(n, 1.65, 0.10),2), 1.45), 1.95) 
peso_kg <- pmin(pmax(round(rnorm(n, 70, 15),1), 45), 140) 
imc <- round(peso_kg/(talla_m^2),1) 
pas <- pmin(pmax(round(rnorm(n, 125, 15)),90),200)        
pad <- pmin(pmax(round(rnorm(n, 80, 10)),50),120)          
# sistólica 
# diastólica 
glucosa_mgdl <- pmin(pmax(round(rnorm(n, 95, 25),1),60),250) 
colesterol_mgdl <- pmin(pmax(round(rnorm(n, 190, 40),1),100),320) 
temperatura_c <- pmin(pmax(round(rnorm(n, 36.8, 0.4),1),35.5),40.0) 
diagnostico <- sample(c("Gripe","COVID-19","Dengue","Otra"), n, TRUE, 
                      prob=c(0.3,0.25,0.2,0.25)) 
hospital <- sample(c("Hospital A","Hospital B","Hospital C"), n, TRUE, 
                   prob=c(0.4,0.35,0.25)) 
region <- sample(c("Chorotega","Central","Pacífico Central","Huetar 
Atlántica","Huetar Norte","Brunca"), n, TRUE) 
especialidad <- sample(c("Medicina 
General","Pediatría","Ginecología","Emergencias"), n, TRUE) 
# gravedad según temperatura y PAS (sencillo) 
score <- 0.5*(temperatura_c-36.8) + 0.01*(pas-120) 
gravedad <- ifelse(score < 0, "Leve", ifelse(score < 1, "Moderado", "Severo")) 
# Fechas (enero-agosto 2025) 
fechas <- sample(seq.Date(as.Date("2025-01-01"), as.Date("2025-08-31"), 
                          by="day"), n, TRUE) 
# Diabetes/HTA con prevalencia realista (modelo logístico simple) 
invlogit <- function(x) 1/(1+exp(-x)) 
p_diab <- invlogit(-3.2 + 0.05*imc + 0.01*edad)     # ~20-25% 
diab <- rbinom(n, 1, p_diab) == 1 
p_hta <- invlogit(-4 + 0.05*edad + 0.02*(imc-25))   # ~15-20% 
hta <- rbinom(n, 1, p_hta) == 1 
#Dataframe final para trabajar los ejercicios requeridos 
pacientes <- data.frame( 
  id = 1:n, sexo, edad, talla_m, peso_kg, imc, pas, pad, 
  glucosa_mgdl, colesterol_mgdl, temperatura_c, diab, hta, 
  diagnostico, hospital, region, especialidad, gravedad, 
  fecha_consulta = fechas, stringsAsFactors = FALSE 
)


#*******************************************************************************
#DESARROLLO DE EJERCICIOS
#EJERCICIO 1. Inspección inicial rápida del dataset
set.seed(123) 
##Mostrar estructura del dataset
str(pacientes) #resumen de la estructura(verifica los tipos de cada columna)

##Interpretación
cat("Mediante esta función, se genera un resumen de la estructura(verifica 
    los tipos de cada columna). En este caso se encuentran los valores id, 
    sexo, edad, entre otras, que conforman los datos denominados pacientes")

##Primeras 5 filas de los registros
head(pacientes, 5) #carga los primeros registros

##Funcionalidades de resumen
###Resumen total estadístico
summary(pacientes)

##Mostrar alguna variable específica
#Tablas de frecuencia
table(pacientes$diagnostico)
table(pacientes$sexo)

cat("El promedio de edad de los pacientes es de", mean(pacientes$edad))
cat("La media del imc de los pacientes es de", median(pacientes$imc))
cat("La desviación estándar de la glusosa es de", sd(pacientes$glucosa_mgdl))
cat("El registro de colesterol más elevado es de", max(pacientes$colesterol_mgdl))
cat("La temperatura más baja resgistrada dentro del grupo de los pacientes es de", min(pacientes$temperatura_c))
cat("El número  de filas es de", nrow(pacientes))
cat("El número  de columnas es de", ncol(pacientes))
cat("Por lo tanto, la dimensión es de",dim(pacientes))

##Interpretación
cat("A partir de este ejercicio se puede conocer la estructura y los tipos de 
    datos que conforman la Data de pacientes, las primeras 5 filas de los
    registros y variables especificas, entre otras funcionalidades")


#*******************************************************************************
#EJERCICIO 2. Variables categóricas (factores) y tablas de frecuencia.
set.seed(123) 
table(pacientes$diagnostico) #tabla de frecuencia de la variable diagnóstico
##Interpretación
cat("Mediante la tabla de frecuencia de la variable diagnóstico, se conoce que
la gripe predomina con  57 casos, seguidos de otras enfermedades con un 
de 53 casos. Posteriormente, el COVID-19 se encuentra en la tercera posición con 
50 casos y más abajo se encuentra el dengue con 40 casos ")

table(pacientes$gravedad) #tabla de frecuencia de la variable gravedad

cat("Para la tabla de frecuencia de gravedad se consideran tres categorías: 
    leve, moderada y severa. No obstante, conociendo los registros se revela que 
    74 casos leves y 126 moderados que suman un total de 200 casos. Es decir, no
    se registraron casos severos")

#Búsqueda de todos los casos según categoría de gravedad
gravedad <- c(pacientes$gravedad)
factor_gravedad <-factor(gravedad, levels = c("Leve", "Moderado", "Severo") , ordered= TRUE)
factor_gravedad

unique(pacientes$gravedad)

gravedad <- table(pacientes$gravedad)
gravedad

#*******************************************************************************
#EJERCICIO 3. Estadística descriptiva básica
set.seed(123) 

##Muestra un resumen de la media,  minimo, maximo, promedio, mediana, suma, varianza y desviación estándar
###Para variable edad
dplyr::summarise(pacientes,mediana = median(edad),  minimo = min(edad), max = max(edad), promedio= mean(edad), mediana = median(edad), suma= sum(edad),varianza = var(edad), desv_estandar = sd(edad))

###Para variable imc
dplyr::summarise(pacientes, minimo = min(imc), max = max(imc), promedio= mean(imc), mediana = median(imc), suma= sum(imc),varianza = var(imc), desv_estandar = sd(imc))

##Calcula las frecuencias para dos variables(edad y imc)
pacientes %>% 
  group_by(edad) %>%
  summarise(IMC_media= mean(imc), IMC_sd= sd(imc))

##Interpretación
cat("Muestra la edad del paciente junto con el  promedio y la desviación
    estándar del IMC de cada paciente")



#*******************************************************************************
#EJERCICIO 4. Contingencia y chi-cuadrado (Diabetes vs Sexo) 
set.seed(123) 
##Tabla de contingencia 
Tabla_Contingencia <-table(pacientes$diab,pacientes$sexo)
print(Tabla_Contingencia) #muestra pacientes sin y con diabetes por sexo
cat("Tomando en cuenta la información suministrada de los 200 pacientes,
111 son mujeres y 89 hombres. En base a la tabla, existen 90 de 111 femeninas 
sin diabetes y 21 de 111 con diabetes. Por su parte, en los masculinos 79 de 89 
no presenta diabetes y 10/89 presentan diabetes.")

##Prueba de chi-cuadrado
chisq_resultado <-chisq.test (Tabla_Contingencia)
(chisq_resultado)

##Interpretación
cat("Se obtuvo un valor calculado de χ² de 1.6782,los grados de libertad
    (df) = 1 y un  p-value de= 0.1952. Al realizar la comparación
    de p-value = 0.1952. contra el nivel se significancia del 5%, ((0.1952. > 0.05)).
    Se concluye que no han suficinete evidencia para rechazar la hipótesis 
    nula. Es decir, no hay evidencia estadísticamente significativa de 
    asociación entre el sexo y la diabetes")


#*******************************************************************************
#EJERCICIO 5. Graficación
set.seed(123) 
#Usar ggplot para generar un grafico de diagnosticos
library(ggplot2)
library(dplyr)

#Calcular frecuencias de diagnostico por sexo
frec_diag <- pacientes %>%
  count(diagnostico, sexo)

#Convertir a factor odernado por frecuencia
frec_diag$diagnostico <- factor(frec_diag$diagnostico, levels = names(sort(table(frec_diag$diagnostico), decreasing = TRUE)))

#Etiquetas
etiquetas <- frec_diag
#Generar gráfico de barras: según diagnósticos por sexo 

ggplot(frec_diag, aes(x = diagnostico, y=n, fill= sexo)) +
  geom_bar(stat = "identity", position = "dodge", color = "purple") +
  geom_text(data = etiquetas, aes(label = n), position = position_dodge(0.9), vjust = -0.5) +
  labs(title = "Diagnóstico por sexo de datos simulados", x = "Sexo", y = "Frecuencia") +
  scale_fill_manual(values = c("red", "yellow"))+
  theme_minimal()

#Interpretación
cat("En el gráfico se puede visualizar el diagnostico por sexo. 
    En este caso se puede visualizar que existen 26 casos de COVID-19
    en mujeres y 24 casos de COVID en hombres. Para el diagnóstico del dengue
    existen 18 casos en mujeres y 22 en hombre. Lo cual sugiere que en estos
    diagnósticos no hay diferencias significativas en cuanto al diagnostico 
    por sexo. Consecutivamente, para la gripe si se observa una diferencia 
    un poco más significativa, donde se registran 34 casos en mujeres y 23 en 
    hombres. Así como en otras enfermedades no específicadas donde el registro
    muestran 33 casos en mujeres y 20 en hombres")


#*******************************************************************************
#EJERCICIO 6. GRAFICACIÓN DIAGRAMA DE BIGOTES
set.seed(123) 
##Boxplot de IMC por condición de diabetes + medias por grupo
##Boxplot base
boxplot(imc ~ diab, col =c ("orange", "lightgreen"),
        main = "IMC por condición de diabetes + medias por grupo",
        xlab = "Diabetes", ylab = "IMC")
cat("Interpretación: En esta caja de bigotes se muestra el IMC por condición de 
    diabetes + medias por grupo. En color naranja se encuentra el grupo de 
    personas no diabéticas y en el verde las personas diabéticas.La línea negra 
    dentro de la caja es la mediana, los bordes inferior y superior de la caja 
    son Q1 y Q3 respectivamente. Teniendo eso claro se pueden visualizar dos 
    puntos atípicos (◆) en el grupo de no diabéticos por encima de un imc de 43, 
    lo cual indica sobrepeso.")

#####Otra forma#####
##Llamado de librería
library(ggplot2)

##Crear un dataframe de pacientes y sus dos variables imc y diagnostico
pacientes_1 <- data.frame(IMC = imc, Diabetes = diab)

ggplot (pacientes_1, aes(x= IMC, y = Diabetes ))+
  geom_boxplot(fill = "blue")+
  geom_jitter(width = 0.2, alpha= 0.5)+
  labs(title = "IMC por condición de diabetes (con puntos) + medias por grupo",
       x= "IMC", y= " Diabetes")

##Interpretación
cat("Diagrama de caja del nivel del IMC por condición de diabetes (con puntos) + 
medias por grupo). Cada caja permite conocer la cantidad de  pacientes hay en
    cada grupo y la distribuciónde la densidad y dispersión por grupo.")


#*******************************************************************************
#EJERCICIO 7. Correlación entre variables:
set.seed(123) 
##Muestre la correlación entre PAS ~ IMC con el método por default Pearson
round(cor(pacientes$pas, pacientes$imc, method = "pearson"), 2)


cat("La correlación entre PAS ~ IMC es -0.06. 
    Entonces, este valor se interpreta como una correlación negativa o
    una relación inversa. Se podría decir  que a mayor presión sistólica,
    menos IMC, pero al ser la correlación tan baja no hay relación 
    significativa. " )

##Covarianza
round(cov(pacientes$pas, pacientes$imc), 2)
cat("La correlación entre PAS ~ IMC es de",round(cov(pacientes$pas, pacientes$imc), 2) )

##Diagrama de dispersión (scatter plot)
#Correlación original
cor_original <- cor(pacientes$pas, pacientes$imc)
pas <- c(pacientes$pas)
imc <-c(pacientes$imc)

##Gráfico sin outlier
plot(pas, imc, main =paste ("Presión Arterial Sistólica vs(r=", round(cor_original, 2),")"),
     xlab = "PAS", ylab = "IMC", pch = 19)

cat("Por medio de este gráfico se puede observar la relación entre la presión
arterial y el IMC. Asimismo, se observa una correlación moderada.")

#Gráfico con outlier
plot(pas, imc, main =paste ("Presión Arterial Sistólica vs
                            (r=", round(cor_original, 2),")","(Con Outlier)"),
     xlab = "PAS", ylab = "IMC", pch = 19, col = c(rep("black", 30), "red"))

##Interpretación
cat("Por medio de los outliers se puede percibir si hay valores extremos que
    alteran la correlación. En este caso, alrededor de 6 valores extremos
    (puntos de color rojo), que pueden estar incidiendo en la correlación")


#*******************************************************************************
#EJERCICIO 8. Outliers
set.seed(123) 
#Desarrolle el método de “Outliers” en glucosa usando regla IQR, e imprima 
#los resultados usando los datos base siguientes: 


##Regla IQR de Tukey
vals <-pacientes$glucosa_mgdl
Q1 <- quantile(pacientes$glucosa_mgdl, 0.25) 
Q3 <- quantile(pacientes$glucosa_mgdl, 0.75)
IQR <- Q3 - Q1
limites <-c(Q1 - 1.5 * IQR, Q3 + 1.5 * IQR)
which(vals < limites[1]|vals > limites[2])


##Interpretación
cat("El indice de vals que son outlier de acuerdo con Tukey  es de ", 
    which(vals < limites[1]|vals > limites[2]), ".Esa cantidad de valores tan
    altos pueden distorsionar los demás valores")

#Función que retorna directamente los valores atípicos
boxplot.stats(vals)$out


##Interpretación
cat("De acuerdo con la función, el valor atípico más extremo es"
    ,boxplot.stats(vals)$out,"mgdl.Es decir,", max(pacientes$glucosa_mgdl), "es 
    el valor máximo registrado. Este puede estar alterando la prueba, ya que el
    promedio de la glucosa se encuentra en",
    round(mean(pacientes$glucosa_mgdl),2), "mgdl.")


#*******************************************************************************
#EJERCICIO 9. Agregación
set.seed(123) 
#Manejo de fechas: genere e imprima una agregación mensual de consultas 
#de los pacientes.
#Crear una nueva columna mes_consulta
pacientes$mes_consulta <- format(pacientes$fecha_consulta, "Mes-%m")

#Conteo de consultas mensuales
cuenta_mes <-table(pacientes$mes_consulta)

#Mostrar el resultado
print(cuenta_mes)


###Otra forma
## Obtener el año y mes consultado
pacientes %>% #operador pipe
  mutate(mes_consulta = floor_date(fecha_consulta, unit = "month")) %>%
  group_by(mes_consulta) %>% #Agrupa para crear operaciones mensuales
  summarise(total_consultas = n()) %>% 
  #count(mes_consulta)%>%
  arrange(mes_consulta) %>% #ordenar
  print()

# Gráfico de agregación mensual
pacientes %>%
  mutate(mes_consulta = floor_date(fecha_consulta, unit = "month")) %>%
  count(mes_consulta) %>%
  ggplot(aes(x = mes_consulta, y = n)) +
  geom_line(color = "green") +
  geom_point(color = "red") +
  labs(title = "Consultas mensuales de pacientes",
       x = "Mes",
       y = "Número de consultas") +
  theme_minimal()


cat("Mediante esta gráfica se puede visualizar mejor las agregaciones mensuales
    en consulta. De enero a febrero hubo una baja en consultas, que en el mes 
    de marzo incrementarían las consultas, pero para abril volvería a bajar.
    Es decir, entre enero y julio se mantendría un crecimiento y decrecimiento 
    constante en cada mes. No obstante, para el mes de agosto hubo se 
    dispararon las consultas, al doble de lo que se venía registrando.  ")

#Fecha
Sys.Date()

#fecha/hora
Sys.time()

#Dia/fecha/hora
date()
cat( "La fecha del día de hoy es",  date())


#*******************************************************************************
#EJERCICIO 10. Regresión lineal 
set.seed(123) 
##Ajustar el modelo de regresión lineal
modelo <-lm(pas ~ edad + imc + sexo, data= pacientes)

##Resumen del modelo ajustado
summary(modelo)

##Interpretación
cat("El modelo es una regresión lineal múltiple y se expresa así: 
y =133.65 -0.03 - 0.14 -4.81. ")


#*******************************************************************************
#EJERCICIO 11. Regresión Logística
set.seed(123) 
##Ajustar el modelo de regresión logístico
modelo <-glm(diab ~ edad + imc + sexo , data= pacientes, family = binomial)

##Resumen del modelo logístico
summary(modelo)

cat("La ecuación del modelo ajustado es:
Diabetes= -3.135768 + 0.008218 (edad) + 0.069972   (imc) -0.387573(sexo).
Los coeficientes de la diabetes son:
Edad(0.008218):El coeficiente es positivo.Es decir, a mayor edad hay mayor
    probabilidad de presentar diabetes. Aunque, 0.37928, no es estadisticamente
    significativo, es decir, no hay mucha influencia.

imc(-0.387573):El coeficiente es positivo.Es decir, a mayor imc hay mayor
    probabilidad de presentar diabetes.Es significativo,p= 0.01201 es 
    estadisticamente significativo, es decir, es relevante.

sexo(-0.449740): El coeficiente es negativo, lo que quiere decir que
no es estadisticamente significativo p=  0.26357, no hay mayor influencia.
")

##Incluir odds ratios con intervalos de confianza
exp(cbind(OR = coef(modelo), confint(modelo)))
cat("Se dice que si el odd radio es menor que 1, reduce las probabilidades
    del evento. En este caso, el IMC es mayor a 1 (1.06), así que se dice que a 
    mayor IMC más probabilidades de que la persona presente diabetes.Es decir,
    es significativo.
    Para la edad y el sexo, se presenta que sus intervalos incluyen 1. Por lo que,
    no es estadsiticamente significativo"
)

#Probabilidades predichas
prob <- predict (modelo, type= "response")

#Clasificación con umbral 0.5
pred_class <- ifelse(prob > 0.5, 1, 0)

#Matriz de confunsión
table(Predicción = pred_class, Real =pacientes$diab)

##Interpretación
cat("Existen 148 verdaderos negativos, 1 falso positivo, 51 falsos negativos y 
    0 verdaderos positivos.
    Esto indica que existen 148 pacientes sin diabetes y que hubo un caso donde
    una persona sin diabetes la diagnosticaron con dicha enfermedad. No 
    obstante, queda la incertidumbre si esos 51 falsos negativos, no fueron 
    detectados de forma correcta, ya que es extraño que en verdaderos positivos
    no se detecto ningún caso.
    ")


#*******************************************************************************

#EJERCICIO 12. ANÁLISIS ANOVA
set.seed(123) 
##Crear un dataframe de pacientes y sus dos variables imc y diagnostico
pacientes <- data.frame(pacientes$imc, pacientes$diagnostico)

##Realizar ANOVA de un factor
modelo_aov <- aov(imc ~diagnostico, data= pacientes)

##Resumen de ANOVA
summary(modelo_aov)

##Interpretación
cat("La suma de cuadrados entre grupos es de 400 y la suma de cuadrados residual
    es de 6611.  El F value es de 3.956 y el p-value asociado (Pr(>F)) es de 
    0.00901 < 0.05, lo cual es menor que el nivel de significancia, por lo cual
     existe suficiente evidencia para rechazar la hipótesis nula de que los dos 
    grupos tienen medias iguales. Es decir, hay evidencia suficiente para indicar
    que uno de los grupos tiene medias diferentes")

##Conocer si existe alguna diferencia
TukeyHSD(modelo_aov)

##Interpretación
cat("Grupo Dengue vs COVID-19: diff = 3.98: Es decir, la media 
del Dengue es ~3.98. mayor que la del COVID-19. El intervalo de confianza 
ajustado al 95% para esa diferencia va de 0.90 a 7.07, y el p-ajustado es 
~0.0054, lo cual indica que hay diferencias significativas entre al menos 
dos grupos. Entonces se  confirma que el Dengue significativa en comparación al 
COVID-19. De hecho de todos los grupos es el más relevante estadísticamente
    porque el Dengue presenta una media mayor que el COVID-19")