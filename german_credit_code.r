library(class)
library(ggplot2)
library(randomForest)
library(rpart)
library(rpart.plot)
library(caret)
library(mice)
library(magrittr)
library(dplyr)

csv="german_credit_data.csv"

leer_dataset <- function(nombre_archivo) {
  dataset <- read.csv(nombre_archivo, sep = ",")
  return(dataset)
}

# Limpieza
limpiar_dataset <- function(dataset) {
  # Eliminar la columna row
  df <- dataset[, 2:11]
  return(df)
}

df<-leer_dataset(csv)
df<-limpiar_dataset(df)

#Ver caracteristicas originales de mis datos
#View(df)
#print(str(df)) #Numero de columnas y observaciones, nombre de las columnas y tipo de dato que contienen.
#print(colSums(is.na(Df)))# Ubicacion de los Na, y cuantos Na tengo. Como tengo Na en saving y en checking y son categorias los voy a excluir.
#print(summary(Df)) #tipo de variables, minimos, maximos, percentiles, mediana.

#Precondicion es recibir un dataframe, 
#Post condicion es que devuelve un dataframe con factores en vez de caracteres y te dice quienes son binarias
factorizar_categoricas <- function(df) {
  # Recorrer todas las columnas del dataframe
  for (col in names(df)) {
    # Si la columna es de tipo chr (caracter), factorizarla
    if (is.character(df[[col]])) {
      df[[col]] <- factor(df[[col]])
    }
    # Si la columna es de tipo factor y tiene dos niveles, imprimir su nombre
    if (is.factor(df[[col]]) && nlevels(df[[col]]) == 2) {
      cat("La columna", col, "es binaria.\n")
    }
  }
  return(df)
}

data<-factorizar_categoricas(df)

#Transformaciones manuales:
#Precondicion es que existan dos variables categoricas para modificar
#Post condicion que se modifiquen luego de la transformacion
data$Sex <- as.factor(ifelse(data$Sex == "male", 0 ,1)) #Male 0, female 1.
data$Risk <- as.factor(ifelse(data$Risk == "bad", 0 ,1)) #Bad es 0, good es 1.

Credit.amount.log <- log(data$Credit.amount)

#Imputar los valores faltantes usando el método pmm
#Pre condicion: Que el dataframe tenga valores faltantes
#Post condicion: La funcion retorna un dataframe sin Nas.
new_values <- function(data) {
  imp <- mice(data, method = "pmm", m = 5, seed = 123)
  completed_data <- complete(imp)
  return(completed_data)
}
completed_data<-new_values(data)
#View(completed_data)
#View(head(completed_data))

#Analisis exploratorio:

#Boxplot de credito y duracion.
png(file = "Credito_Duracion_box.png", width = 800, height = 600, units = "px", res = 100)
par(mfrow = c(1, 2)) # Dividir la ventana gráfica en una fila y dos columnas
boxplot(Credit.amount.log,Credit.amount.log[completed_data$Risk==0],Credit.amount.log[completed_data$Risk==1], main = "Boxplot de crédito (logarítmico)", ylab = "Logaritmo de la cantidad de crédito", xlab = "Clasificacion", names = c("All","Bad", "Good")) # Primer boxplot con la cantidad de crédito logarítmica
boxplot(completed_data$Duration,completed_data$Duration[completed_data$Risk==0],completed_data$Duration[completed_data$Risk==1], main = "Boxplot de la duración", ylab = "Duración", xlab = "Clasificación", names = c("All","Bad", "Good")) # Segundo boxplot con la duración
dev.off()

#Boxplot de Edad.
png(file = "Edad_box.png", width = 800, height = 600, units = "px", res = 100)
boxplot(completed_data$Age,completed_data$Age[completed_data$Risk==0],completed_data$Age[completed_data$Risk==1], main = "Boxplot de la edad", ylab = "Edad", xlab = "Clasificacion", names = c("All","Bad", "Good"))
dev.off()

#png(file = "Edad_box2.png", width = 800, height = 600, units = "px", res = 100)
#boxplot(completed_data$Age, main = "Boxplot de la edad", ylab = "Edad", xlab = "Clasificacion")
#dev.off()
#Histograma de Sexo.

png(file = "Sexo_histograma.png", width = 800, height = 600, units = "px", res = 100)
gg<-ggplot(completed_data, aes(x = Sex, fill = Risk)) +
  geom_bar(position = "dodge") +
  labs(title = "Histograma de frecuencias de malos y buenos pagadores por sexo",
       x = "Sexo",
       y = "Frecuencia")
  print(gg)
  dev.off()


pagadores <- completed_data %>%
  group_by(Sex, Risk) %>%
  summarise(n = n()) %>%
  mutate(pct = n / sum(n))

# Cambiar el orden de los niveles del factor riesgo
pagadores$Risk <- factor(pagadores$Risk, levels = c(1, 0))

# Crear un gráfico de barras con los porcentajes
png(file = "Sexo_histograma2.png", width = 800, height = 600, units = "px", res = 100)
gg2<-ggplot(pagadores, aes(x = Sex, y = pct, fill = Risk)) +
  geom_bar(stat = "identity", position = "stack") +
  labs(title = "Porcentaje de malos y buenos pagadores por sexo",
       x = "Sexo",
       y = "Porcentaje") +
  scale_y_continuous(limits = c(0, 1))+
  scale_fill_manual(values = c("0" = "#eb6f6f", "1" = "#8484e9"))
print(gg2)
dev.off()



#Histograma de edad:
png(file = "Edad_histograma.png", width = 800, height = 600, units = "px", res = 100)
gg3<-ggplot(completed_data, aes(x = Age)) +
  geom_histogram(bins = 20, fill = "lightblue", color = "black") +
  facet_wrap(~ Risk) +
  labs(title = "Histograma de la edad por riesgo", x = "Edad", y = "Frecuencia") +
  theme_bw()
  print(gg3)
dev.off()

#Primeras observaciones: Las mujeres son peores pagadoras que los hombres por poco, es insignificante.
#La gran parte de los prestarios son adultos de entre 25 a 35 años.
#Hay una relacion entre el credito y la duracion en base a los malos pagadores, los prestamos a la larga tienden a ser malos pagadores
#En cuanto a la edad, tanto los mayores defaulteadores como los mejores pagadores se encuentran en el mismo intervalo.
#Desbalanceo de datos 70/30, dos formas simples de balancearlo: Oversampling, undersampling.


#Sin ajuste de balanceo: RESULTADOS: 0   1
                        #0          18   78
                        #1          17   187
                        #Accuracy : 0.6833
                        #Sensitivity : 0.1875
                        #Specificity : 0.9167
                        #Auc del 0.62

#Tratado del desbalanceo de datos:
completed_data<-new_values(data)

#Oversampling:
#Pre condicion: Que el dataset tenga datos desbalanceados
#Post condicion: Que se encuentren balanceados.
oversampling <- function(data) {
  library(caret)
  set.seed(123)
  balanced_data <- upSample(data,data$Risk)
  return(balanced_data)
}

balanced_data<- oversampling(completed_data)

#Los datos ahora estan balanceados 50/50.


#Separación de los datos en test y train

#Pre condicion: Los datos deben encontrarse balanceados
#Post condicion: Devuelve los datos en dos grupos con distintas proporciones elegidos aleatoriamente.
set.seed(123)
train_idx <- sample(nrow(balanced_data), 0.7 * nrow(balanced_data))
train <- balanced_data[train_idx, ]
test <- balanced_data[-train_idx, ]

#ARBOL DE DESICION

library(stats)

#La precondicion es recibir los datos balanceados spliteados y la variable target.
#La post condicion es retornar: El training y test filtrado, el modelo, las predicciones y la matriz de confusion.

chisq_results <- c()
for (col in names(train[, -ncol(train)])) {
  chisq_results[col] <- chisq.test(train[[col]], train$Risk, simulate.p.value = TRUE)$statistic
}

# Imprimir los resultados del Chi-cuadrado con los nombres de las columnas
chisq_results<-(sort(chisq_results, decreasing = TRUE))

#Elegir las primeras 4 caracteristicas(excluyendo a Risk)
new_features<-(head(names(chisq_results), n = 5))

#Datos filtrados
train_filtered <- subset(train, select = new_features)
test_filtered <- subset(test, select = new_features)

#Grafico del arbol
model_tree <- rpart(Risk ~ ., data = train_filtered, method = "class")
rpart.plot(model_tree, type = 4, extra = 2)

#Predicciones y Matriz
predicts <- predict(model_tree, newdata = test_filtered, type = "class")
Confusion<-confusionMatrix(predicts, test_filtered$Risk)
print(Confusion)



#Curva Roc

#Pre condicion: Debe recibir al modelo de arbol y a test.
#Post condicion: Debe calcular la Auc y crear un png con el grafico de la curva roc.

# Obtener las probabilidades de cada clase con datos numericos
predicciones <- predict(model_tree, newdata = test, type = "prob")

# Seleccionar la columna de la clase positiva
prob_positiva <- predicciones[, 2]

# Calculo y grafico de la curva ROC
png(file = "Curva_Roc_bal.png", width = 800, height = 600, units = "px", res = 100)
library(pROC) 
curva <- roc(test$Risk,prob_positiva)  
axc <- auc(curva)
cat("auc: " ,axc, "\n")
plot(curva, main = "ROC" )
dev.off()



#MODELO PROBABILISTICO
#usado para compararlo contra el rendimiento del arbol logico
#Misma feature selection que el arbol

#Pre condicion: Recibe como parametro a train y test filtrados y la variable target
#Post condicion: El codigo devuelve una matriz de confusion basada en predicciones >0.5.

# Crear el modelo de regresión logística
model_glm <- glm(Risk ~ Credit.amount + Duration + Age+
            Checking.account, family = binomial(link = "logit"), data = train_filtered)


# Obtener las predicciones del modelo sobre el conjunto de prueba
predictions <- predict(model_glm, newdata = test_filtered, type = "response")

# Convertir las predicciones en factores binarios usando un umbral de 0.5
predictions <- factor(ifelse(predictions > 0.5, 1, 0))


conf_matrix <- confusionMatrix(predictions, test_filtered$Risk)
print(conf_matrix)


#Conclusiones: 
#Los malos pagadores son aquellos que mas duracion de credito toman. Esto se verifica con el arbol
#El modelo de arbol es bueno para identificar potenciales clientes riesgosos, sin embargo sacrifica la mayor ganancia.
#Es conservador y asume que si una persona toma un gran credito con una duracion pequeña entonces lo pagara.
#El Glm es mas sensible a los malos casos.
#El modelo para ser practico deberia tener ambas metricas mucho mas alta.
