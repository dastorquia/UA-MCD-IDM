# =============================================================================
# TP CART — Árboles de clasificación aplicados a la supervivencia en el Titanic
# Introducción a Data Mining — Universidad Austral
# Grupo 2 — Integrantes: Arias, Astorquia, Broccolo, Calviño, Magnano
# =============================================================================

## 0. PREPARATIVOS ------------------------------------------------------------
# ---- Paquetes requeridos ----
library(rpart)        # CART
library(rpart.plot)   # gráfico del árbol
library(pROC)         # curva ROC y AUC
library(ggplot2)
library(dplyr)
library(tidyr)
library(knitr)
library(skimr)
library(caret)
library(ROCR)
library(Metrics)

# ---- Semilla global: TODO el trabajo es reproducible a partir de acá ----
semilla <- 222
set.seed(semilla)

# ---- Paleta y tema gráfico comunes ----
C_NO <- "#f47230"; C_SI <- "#257de0"; C_GRIS <- "#CDC9C9"
tema <- theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank(),
        plot.title = element_text(face = "bold", size = 12),
        plot.subtitle = element_text(colour = C_GRIS, size = 10),
        legend.position = "top", legend.title = element_blank())
theme_set(tema)

## 1. EXPLORACIÓN Y PREPARACIÓN DE LOS DATOS ----------------------------------


# -----------------------------------------------------------------------------
# Preparación de la base de datos
# -----------------------------------------------------------------------------
preparar_base <- function(df) {
  df$Title <- ifelse(grepl("Mr\\.", df$Name), "Mr",
                     ifelse(grepl("Mrs\\.|Mme\\.", df$Name), "Mrs",
                            ifelse(grepl("Miss\\.|Mlle\\.|Ms\\.", df$Name), "Miss",
                                   ifelse(grepl("Master\\.", df$Name), "Master",
                                          "Otros"))))
  df$Title <- factor(df$Title, levels = c("Master", "Miss", "Mr", "Mrs", "Otros"))
  
  df$HasCabin <- factor(ifelse(is.na(df$Cabin) | df$Cabin == "", "No", "Si"), 
                        levels = c("No", "Si"))
  return(df)
}

# Un único objeto de trabajo: convierte los tipos y agrega las variables derivadas.
dfTitanic <- titanic %>%
  mutate(Survived = factor(Survived, levels = c(1,0), labels = c("Si","No")),
         Pclass   = factor(Pclass),
         Sex      = factor(Sex),
         Embarked = factor(na_if(Embarked, "")),   # el vacío pasa a NA
         PassengerId = factor(PassengerId)) %>%   
  preparar_base()

skim(dfTitanic)
print(table(dfTitanic$Title))

tabla_sup <- dfTitanic %>%
  count(Survived) %>%
  mutate(Clase = ifelse(Survived == "No", "No sobrevivió", "Sobrevivió"),
         Proporcion = round(n / sum(n), 4)) %>%
  select(Clase, n, Proporcion)
kable(tabla_sup, caption = "Distribución de la variable respuesta (n = 891)")

q <- quantile(dfTitanic$Age, probs = c(0.25, 0.50, 0.75), na.rm = TRUE)

dfTitanic$Edad_cat <- as.numeric(
  cut(dfTitanic$Age, 
      breaks = c(-Inf, q[1], q[2], q[3], Inf), 
      labels = c(1, 2, 3, 4), 
      right = TRUE))

# De los 891 registros, el 61,62% no sobrevivió y el 38,38% restante sí lo hizo.
# Con respecto a las clases, la mayor cantidad de pasajeros se encontraban en la tercera clase (55,1%, n = 491).
# El 20,65% se encontraba en segunda clase (n= 184), y el 24,24% restante en primera clase (n = 216).
# Del total de registros, el 64,75% correspondían a hombres (n = 577). Los pasajeros embarcaron en 
# Southampton (72,27% , n = 644), Cherbourg (18,85%, n = 168), y Queenstown (8,64%, n = 77). De los 891 pasajeros,
# 204 tenían cabina asignada, representando el 22,9%. Con respecto a la edad de los pasajeros, el promedio fue de
# 29.7 años, y el 50% de los pasajeros tenían 28 años o menos (n = 714). El 50% de los pasajeros no tenían hermanos
# ni esposo/a a bordo. Además, el 50% no tenía padres e hijos a bordo. Para finalizar, la distribución del valor 
# de la tarifa es sesgada a la derecha, con una mediana de 14,5 libras esterlinas y un promedio de 32,2 libras
# esterlinas.

# A continuación se calcula la tasa de supervivencia según las categorías consideradas.

tasa_por <- function(df, var) {
  df %>% filter(!is.na(.data[[var]])) %>%
    group_by(nivel = as.factor(.data[[var]])) %>%
    summarise(n = n(), tasa = mean(Survived == "Si"), .groups = "drop") %>%
    mutate(variable = var)
}

tasas <- bind_rows(lapply(c("Sex","Pclass","Edad_cat", "Embarked", "HasCabin"),
                          function(v) tasa_por(dfTitanic, v)))
tasas$variable <- factor(tasas$variable,
                         levels = c("Sex","Pclass","Edad_cat","Embarked", "HasCabin"),
                         labels = c("Sexo","Clase","Grupo etario","Puerto", "Cabina"))

ggplot(tasas, aes(x = nivel, y = tasa)) +
  geom_col(fill = C_SI, width = 0.68) +
  geom_hline(yintercept = mean(dfTitanic$Survived == "Si"),
             linetype = "dashed", colour = C_GRIS) +
  geom_text(aes(label = sprintf("%.0f%%\n(n=%d)", 100*tasa, n)), vjust = -0.18,
            size = 2.9, lineheight = 0.9, colour = "#191919") +
  facet_wrap(~variable, scales = "free_x", nrow = 2) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1),
                     breaks = seq(0, 1, 0.25), limits = c(0, 1.14),
                     expand = expansion(mult = c(0, 0.02))) +
  labs(title = "Tasa de supervivencia por categoría",
       subtitle = "La línea punteada marca la tasa global (38,4 %)",
       x = NULL, y = "Sobrevivientes")

# - Sexo: del total de las mujeres (n = 314), el 74% sobrevivió, mientras que del total de los hombres,
# (n = 577), el 19% sobrevivió.
# - Clase: del total de pasajeros en primera clase (n = 216), el 63% sobrevivió, mientras que del total
# de pasajeros en segunda clase (n = 184), el 47% sobrevivió, y del total de los pasajeros en tercera clase
# (n = 491), el 24% sobrevivió.
# - Grupo etario: el 46% de los pasajeros con a lo sumo 20 años (n = 179), sobrevivió. El 36% de los pasajeros
# mayores a 20 años y a lo sumo 28 años (n = 183), sobrevivió. El 43% de los pasajeros mayores de 28 años y a lo
# sumo 38 años (n = 175), sobrevivó. Por último, el 37% del resto de los pasajeros (n = 177), sobrevivió. Cabe
# mencionar que la tasa global de supervivencia fue de 38,4%.
# - Puerto: el 55% de los pasajeros que embarcaron en el puerto Cherbourg (n = 168), sobrevivió. El 39% de los
# pasajeros que embarcaron en Queenstown (n = 77), sobrevivió, y el 34% de los pasajeros que embarcaron en 
# Southampton (n = 644), sobrevivió.
# - Cabina: el 30% de los pasajeros que no tenían cabina asignada (n = 687), sobrevivió, mientras que el 67%
# de los pasajeros que sí tenían cabina (n = 204), sobrevivió.

# -----------------------------------------------------------------------------
# Análisis de datos faltantes
# -----------------------------------------------------------------------------

faltantes <- data.frame(
  Variable = names(titanic),
  NA_o_vacio = sapply(titanic, function(x) sum(is.na(x) | x == "")),
  row.names = NULL) %>%
  mutate(Porcentaje = round(100 * NA_o_vacio / nrow(titanic), 1)) %>%
  filter(NA_o_vacio > 0)
print(faltantes, row.names = FALSE)

# De los 891 registros, obtenemos valores faltantes para las siguientes variables:
# Age, 177 (19.9%); Cabin, 687 (77.1%); Embarked, 2 (0.2%).

# Se decidió imputar solo los valores faltantes referentes a "Age",
# mientras que no se imputaron los valores faltantes de "Embarked" y de "Cabin". Para no perder
# la información de "Cabin", lo que se hizo fue crear una nueva variable, utilizada para
# reflejar si el pasajero tenía o no cabina ("HasCabin"). Por otro lado, debido a que solo se detectaron dos 
# registros con datos faltantes en "Embarked", se decidió no consideralos en el análisis, por lo cual tampoco
# requieren una imputación. A su vez, al haber muchos datos faltantes en "Age", se decidió crear una nueva variable,
# la cual denominamos "Title", que extrae el título presente en "Name", con el objetivo de poder distinguir 
# distintos grupos y poder imputar los valores faltantes en base a la mediana de cada grupo. 


## 2. PARTICIÓN EN ENTRENAMIENTO Y PRUEBA -------------------------------------

set.seed(semilla)

partition <- createDataPartition(y = dfTitanic$Survived, p = 0.8, list = FALSE)

train <- dfTitanic[partition, ]
test  <- dfTitanic[-partition, ]

caret.control <- trainControl(method = "repeatedcv",
                              number = 10, #10kf
                              repeats = 3) #repetidas 3 veces

# ---- Imputación: parámetros impoutados solo en entrenamiento ----

par_imp <- list(
  edad_por_titulo = tapply(train$Age, train$Title, median, na.rm = TRUE))

train$Age[is.na(train$Age)] <- par_imp$edad_por_titulo[
  train$Title[is.na(train$Age)]]

test$Age[is.na(test$Age)] <- par_imp$edad_por_titulo[
  test$Title[is.na(test$Age)]]

# Chequeo de que no quedaron faltantes y cuáles son los valores imputados

sum(is.na(train$Age))
sum(is.na(test$Age))
aggregate(Age ~ Title, data = train, median) # arreglar porque se borró Title de train

# Chequeo de que la proporción de sobrevivientes sea similar en train y test

summary(train) # 38,37% de sobrevivientes
summary(test) # 38,42% de sobrevivientes

## 3. MODELOS DE REFERENCIA ---------------------------------------------------

str(train)

# Guardar la fórmula para no repetirla
formula_simple <- formula(Survived ~ Pclass + Sex + Age + HasCabin)

knitr::kable(summary(dfTitanic))

train$Survived <- factor(train$Survived,
                         levels = c("Si", "No"))
levels(train$Survived)

set.seed(semilla)
arbol.titanic.simple <- rpart(formula_simple, data = dfTitanic, control = rpart.control(minbucket = 50))
rpart.plot(arbol.titanic.simple) # gráfico del arbol simple

## 4. VALIDACION CRUZADA  ---------------------------------------------------

# Seleccionamos solo las variables que vamos a usar para entrenar el modelo

train <- train[, c("Survived", "Pclass", "Sex", "Age", "Embarked", "HasCabin")]

# Eliminamos los 2 registros que tienen valores faltantes en Embarked

train <- na.omit(train)

caret.control <- trainControl(method = "repeatedcv",
                              number = 10, #10kf
                              repeats = 3) #repetidas 3 veces


arbol_titanic <- rpart(Survived ~ .,
                       data = train,
                       method = "class",
                       control = rpart.control(cp = 0.001, xval = 10))

printcp(arbol_titanic)

#---------------------------------------------------
############# Volvió a dar los valores que modificamos ayer (los agregué entre paréntesis)
#---------------------------------------------------

# Resultados: 
# Root node error: 272/712 = 0.38202. Significa que tenemos 712 observaciones de entrenamiento y que
# si el árbol predijera siempre la clase mayoritaria, cometería 272 errores. Eso resulta en un error 
# inicial del 38,20 %.

# El error relativo de entrenamiento (rel error) disminuye a medida que aumentan las divisiones.
# Sin embargo, el error de validación cruzada (xerror) no disminuye continuamente.

# El árbol con 15 divisiones tiene un xerror = 0.51838 (0.50368), mientras que el árbol con 4 divisiones tiene un
# xerror = 0.49632 (0.50735). Por lo tanto, el árbol con 4 divisiones obtiene el menor error de validación cruzada.

# Justificación del cp elegido

#---------------------------------------------------
#############Chequear estos valores
#---------------------------------------------------

# Mínimo error: el menor error es de 0.49632  que corresponde al cp de 0.0073529 con 4 divisiones.
# Regla 1-SE: xerror mínimo (0.49632) + xstd (0.038454) correspondiente, lo cual resulta en 0.534774. Se 
# busca un arbol cuyo xerror sea menor o igual a 0.534774. El arbol de 15 divisiones también tiene un xerror
# menor a 0.534774, pero se decide seguir con el de 4 divisiones por tener el xerror más bajo.

# Con ambas opciones, se elige el mismo cp de 0.0073529 con 4 divisiones.

plotcp(arbol_titanic, upper = "splits")

# Poda del arbol

modCart_titatic <- prune(arbol_titanic,
                         cp = arbol_titanic$cptable[arbol_titanic$cptable[, 2] == 4, "CP"])

root_err <- min(prop.table(table(train$Survived)))

# Métricas de un árbol sobre un conjunto de datos (clase positiva = "Si")
metricas <- function(modelo, datos) {
  pred <- predict(modelo, newdata = datos, type = "class")
  prob <- predict(modelo, newdata = datos, type = "prob")[, "Si"]
  cm   <- confusionMatrix(pred, datos$Survived, positive = "Si")
  roc_obj <- roc(datos$Survived, prob, levels = c("No", "Si"),
                 direction = "<", quiet = TRUE)
  c(Accuracy      = unname(cm$overall["Accuracy"]),
    Sensibilidad  = unname(cm$byClass["Sensitivity"]),
    Especificidad = unname(cm$byClass["Specificity"]),
    AUC           = as.numeric(auc(roc_obj)))}

# Accuracy de validación cruzada (10-fold de rpart) para un árbol de n_div divisiones
acc_cv <- function(arbol, n_div) {
  fila <- arbol$cptable[arbol$cptable[, "nsplit"] == n_div, ]
  unname(1 - fila["xerror"] * root_err)}

#---------------------------------------------------
############# Hace falta agregar la tabal comparativa de arbol podado vs completo? 
# Para mi con las medidas que calculamos antes (4. Validación cruzada) ya estaría. La función desempeno da error
#---------------------------------------------------

# ---- Tabla comparativa: árbol podado vs. árbol completo ----
n_max <- max(arbol_titanic$cptable[, "nsplit"])

desempeno <- data.frame(
  Modelo   = rep(c("Podado (4 div.)", paste0("Sin podar (", n_max, " div.)")), each = 3),
  Conjunto = rep(c("Entrenamiento", "Validación cruzada", "Prueba"), times = 2),
  Accuracy = c(metricas(modCart_titatic, train)["Accuracy"],
               acc_cv(arbol_titanic, 4),
               metricas(modCart_titatic, test)["Accuracy"],
               metricas(arbol_titanic, train)["Accuracy"],
               acc_cv(arbol_titanic, n_max),
               metricas(arbol_titanic, test)["Accuracy"]))


desempeno$Accuracy <- round(desempeno$Accuracy, 3)
kable(desempeno, caption = "Accuracy en entrenamiento, validación cruzada y prueba")

set.seed(semilla)
rpart.plot(modCart_titatic, yesno = TRUE) #se repite el grafico en 520

# - De las interpretaciones del conjunto de train, el 62% de los pasajeros no sobrevivió.
# - El 26% de las mujeres y el 81% de los hombres no sobrevivieron.
# - El 6% de las mujeres que se encontraba en primera o segunda clase, no sobrevivió. A la vez, el
# 53% de las mujeres que viajaban en tercera clase no sobrevivió. 
# - De las mujeres que viajaban en tercera clase que embarcaron en Queenstown, el 23% no sobrevivió. El 61%
# de las mujeres que embarcaron en Southampton y Cherbourg no sobrevivió. 
# - El 35% de los hombres menores de 10 años no sobrevivió, y el 84% de los mayores de 10 años tampoco sobrevivió.

## 5. EVALUACIÓN DEL MODELO FINAL SOBRE EL CONJUNTO DE PRUEBA -----------------

# Ponemos los niveles de Survived en el mismo orden que en train ("Si" primero)
test$Survived <- factor(test$Survived, levels = c("Si", "No"))

# Matriz de confusión y métricas con umbral 0,5 ------------------------------

# Probabilidad de sobrevivir que el árbol le asigna a cada pasajero de test
prob_test <- predict(modCart_titatic, newdata = test, type = "prob")[, "Si"]

# Interpretación (a partir de los pasajeros del grupo test):
# El pasajero 3 (es mujer, de clase 3 que embarcó en Southampton) al probabilidad de sobrevivir es (1-0.61 = 0.39)
# El pasajero 7 (es hombre, de 54 años) al probabilidad de sobrevivir es (1-0.84 = 0.16)
# El pasajero 29 (es mujer, de clase 3 que embarcó en Queenstown) al probabilidad de sobrevivir es (1-0.23 = 0.77)


# Ahora se aplica la regla de acuerdo a un umbral elegido (en este caso elegimos 0.5)
# Si la probabilidad (obtenida en el paso anterior) es 0,5 o más, predecimos "Si"; si no, "No"
pred_05 <- ifelse(prob_test >= 0.5, "Si", "No")
pred_05 <- factor(pred_05, levels = c("Si", "No"))

# Matriz de confusión (clase positiva = "Si")
cm_05 <- confusionMatrix(pred_05, test$Survived, positive = "Si")
cm_05

#  Confusion Matrix and Statistics

#             Reference
#   Prediction Si No
#           Si 35 11
#           No 33 98

# Accuracy: (35+98)/(35+11+33+98) = 75,14
# Sensibilidad: 35/(35+33) = 51,47
# Especificidad: 98/(98+11) = 89,91

# Tomamos cada métrica de la matriz de confusión
accuracy_05      <- cm_05$overall["Accuracy"]
sensibilidad_05  <- cm_05$byClass["Sensitivity"]
especificidad_05 <- cm_05$byClass["Specificity"]
precision_05     <- cm_05$byClass["Pos Pred Value"]

# AUC (usa las probabilidades, no las clases predichas)
roc_test <- roc(test$Survived, prob_test, levels = c("Si", "No"), direction = ">")
auc_05   <- pROC::auc(roc_test)

# Tabla resumen
tabla_test_05 <- data.frame(
  Metrica = c("Accuracy", "Sensibilidad", "Especificidad", "Precision", "AUC"),
  Valor   = c(accuracy_05, sensibilidad_05, especificidad_05, precision_05, auc_05))
tabla_test_05$Valor <- round(tabla_test_05$Valor, 3)

kable(tabla_test_05, caption = "Desempeño en prueba (umbral 0,5)")

# Curva accuracy
predTest = predict(modCart_titatic, newdata = test, type = "prob")[,1] # 1, predice la primera columna "Si" y 2 predice la segunda columna "No"
plot(performance(prediction(predTest,test$Survived), "acc"))

# - Curva ROC y AUC.

# Variable respuesta binaria - creamos una variable binaria en el conjunto de prueba que toma el valor 1 si 
# Survived = "Si" y 0 si es "No". Esta variable se usa para crear la curva ROC.
obs <- ifelse(test$Survived == "Si", 1, 0)

# Crear objeto de predicción
pred <- prediction(prob_test, obs)

# Esta función crea un objeto de predicción que reúne:
#  - prob_test: las probabilidades estimadas por el modelo para cada individuo.
#  - obs: las categorías realmente observadas, codificadas como 1 (positivo) y 0 (negativo).
# se genera un objeto que contiene la información necesaria para evaluar el desempeño del clasificador.
# El resultado es un objeto de clase performance, que contiene el valor calculado.

# Calcular AUC
auc <- performance(pred, "auc")@y.values[[1]]

# Graficar curva ROC
plot(
  performance(pred, "tpr", "fpr"), # tpr: tasa de verdaderos positivo (accuracy), fpr: tasa de falsos positivos.
  main = paste0("AUC = ", round(auc, 4)),
  col = "blue",
  lwd = 2
)

# Agregar diagonal de referencia
abline(a = 0, b = 1, lty = 2, col = "gray")



# 
# - Si quieren, prueben un umbral distinto de 0,5 y justifiquen cuál eligen. Lu: SUGIERO DEJAR SOLO UMBRAL 0,5
# 
# - x(Variabilidad de la estimación: media y desvío de la métrica entre los folds de la validación cruzada.)
# 
# La estimación mediante validación cruzada se calcula obteniendo la métrica de desempeño 
# (por ejemplo, AUC, Accuracy o F1-score) en cada fold y luego calculando la media y el desvío estándar de esos valores.

# Creamos 5 folds estratificados
set.seed(semilla)

folds <- createFolds(
  train$Survived,
  k = 5,
  list = TRUE
)

# Vectores para almacenar las métricas
auc_folds <- numeric(length(folds))
accuracy_folds <- numeric(length(folds))
sensitivity_folds <- numeric(length(folds))

# Validación cruzada
for (i in seq_along(folds)) {
  
  # Separar entrenamiento y validación
  train_fold <- train[-folds[[i]], ]
  test_fold  <- train[folds[[i]], ]
  
  # Ajustar árbol
  modelo <- rpart(
    Survived ~ .,
    data = train_fold,
    method = "class"
  )
  
  # Probabilidades estimadas
  prob <- predict(
    modelo,
    newdata = test_fold,
    type = "prob"
  )[, "Si"]
  
  # Clases predichas
  pred <- predict(
    modelo,
    newdata = test_fold,
    type = "class"
  )
  
  # Matriz de confusión
  cm <- confusionMatrix(
    data = pred,
    reference = test_fold$Survived,
    positive = "Si"
  )
  
  # Exactitud
  accuracy_folds[i] <- cm$overall["Accuracy"]
  
  # Sensibilidad
  sensitivity_folds[i] <- cm$byClass["Sensitivity"]
  
  # AUC
  roc_fold <- pROC::roc(
    test_fold$Survived,
    prob,
    levels = c("No", "Si"),
    direction = "<",
    quiet = TRUE
  )
  
  auc_folds[i] <- as.numeric(pROC::auc(roc_fold))
}

# Resultados por fold
auc_folds
accuracy_folds
sensitivity_folds

# Media y desvío estándar
mean(auc_folds)
sd(auc_folds)

mean(accuracy_folds)
sd(accuracy_folds)

mean(sensitivity_folds)
sd(sensitivity_folds)


# - El AUC promedio es 0,81 (AUC_desvio = 0.046).
# - La Exactitud promedio es 0,796 (Exactitud_desvio = 0.04).
# - La Sensibilidad promedio es 0,62 (Sensibilidad_desvio = 0.0075).



# 6) Interpretación del árbol final
# 
# - Gráfico del árbol.
# 
# - Describan, en lenguaje llano, las reglas de al menos 3 hojas (por ejemplo: "mujeres de 1ª y 2ª clase: casi todas sobreviven").
# 
# - Importancia de las variables y si es coherente con el contexto histórico ("mujeres y niños primero").
# 
# - Limitaciones: qué grupos clasifica peor y qué sesgos puede tener el dataset.

# AGREGADO: gráfico del árbol final
rpart.plot(modCart_titatic, yesno = 2, extra = 104)

# Para la interpretacion del primer recuadro:
# No           -> clase que predice el árbol para ese grupo
# .38  .62     -> proporción de "Si" y de "No" (sobrevivió / no sobrevivió)
# 100%         -> qué porcentaje del total de pasajeros cae en esa caja

# Arriba de todo: de todos los pasajeros, el 38% sobrevivió y el 62% no. 
# Si no supiéramos nada más, predeciríamos "No".
# Primera pregunta, "¿sex = female?":
# Por la izquierda (mujeres, 35% de los pasajeros), el 74% sobrevivió, así que predice "Si".
# Por la derecha (hombres, 65%), solo el 19% sobrevivió, así que predice "No".

# AGREGADO: reglas de las hojas en lenguaje llano
# - Mujeres de 1ª y 2ª clase: casi todas sobreviven (94%).
# - Mujeres de 3ª clase que embarcaron en Southampton o Cherbourg: la mayoría no sobrevive (61%).
# - Varones menores de 10 años: la mayoría sobrevive (65%).
# - Varones de 10 años o más: casi ninguno sobrevive (84% no sobrevive).

# AGREGADO: importancia de las variables (en %)
round(100 * modCart_titatic$variable.importance / sum(modCart_titatic$variable.importance), 1)

# AGREGADO: el sexo es la variable más importante (59%), seguida por la clase (17%) y la edad (13%).
# Es coherente con "mujeres y niños primero" y con el mejor acceso a los botes de la primer y segunda clase.

pred_test <- predict(
  modCart_titatic,   # antes decía: modelo
  newdata = test,
  type = "class"
)

resultados <- data.frame(
  observado = test$Survived,
  predicho = pred_test,
  sexo = test$Sex,
  edad = test$Age,
  clase = test$Pclass
)

# Exactitud por sexo
aggregate(
  observado == predicho ~ sexo,
  data = resultados,
  FUN = mean
)

resultados$grupo_edad <- ifelse(
  resultados$edad < 10,
  "Menores de 10",
  "10 años o más"
)

# Exactitud de la clasificación de hombres por grupos de edad
aggregate(
  I(observado == predicho) ~ grupo_edad,
  data = subset(resultados, sexo == "male"),
  FUN = mean
)

# Exactitud de la clasificación de mujeres por clase

aggregate(
  I(observado == predicho) ~ clase,
  data = subset(resultados, sexo == "female"),
  FUN = mean
)

# AGREGADO: limitaciones (resultados en el conjunto de prueba)
# - El árbol clasifica peor a las mujeres de 3ª clase (acierta el 48,64%) y a los varones
#   menores de 10 años (acierta el 40%, aunque son solo 10 casos).
# - A todos los varones de 10 años o más los predice "No sobrevive", por lo que no
#   detecta a los que sí sobrevivieron.
# - Sesgos del dataset: no incluye a la tripulación, la edad falta en el 20% de los
#   casos (se imputó), y hay más no sobrevivientes (62%), por lo que el árbol
#   tiende a predecir "No".


# 7) Conclusiones
#
# - Capacidad predictiva: el árbol podado (4 divisiones) clasifica bien al 75% de los
#   pasajeros de prueba (AUC = 0,80), frente al 61,6% que se lograría prediciendo
#   siempre "No sobrevivió". Reconoce muy bien a quienes no sobrevivieron
#   (especificidad 90%), pero solo detecta a la mitad de los sobrevivientes
#   (sensibilidad 51%). En validación cruzada el accuracy fue algo mayor (~0,81),
#   lo que indica que el resultado depende de qué pasajeros caen en cada conjunto.
#
# - ¿Lo usaríamos? Sí, como modelo explicativo: con pocas reglas simples reproduce
#   el criterio histórico de "mujeres y niños primero" y la ventaja de la 1ª y 2ª
#   clase. No lo usaríamos para predecir casos individuales con confianza: con las
#   mujeres de 3ª clase acierta apenas la mitad de las veces, y hay muy pocos niños
#   para sacar conclusiones.
#
# - Mejoras: incorporar más variables (Title, tamaño de la familia, tarifa), probar
#   un umbral menor a 0,5 para detectar más sobrevivientes, repetir la partición con
#   distintas semillas para ver qué tan estable es el resultado. Con otro 
#   umbral: el gráfico no cambia, pero las predicciones sí. Por ejemplo, con 0,3 las
#   mujeres de 3ª clase de Southampton y Cherbourg pasarían a predecirse "Si". Eso 
#   subiría la sensibilidad, a cambio de más falsos positivos.
