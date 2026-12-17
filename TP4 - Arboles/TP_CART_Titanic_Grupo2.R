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

titanic <- read.csv("~/UA-MCD-IDM/TP4 - Arboles/titanic.csv", stringsAsFactors = FALSE)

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
         Embarked = factor(na_if(Embarked, "")),
         PassengerId = factor(PassengerId)) %>%   # el vacío pasa a NA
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
formula <- formula(Survived ~ Pclass + Sex + Age + HasCabin)

knitr::kable(summary(dfTitanic))

train$Survived <- factor(train$Survived,
                         levels = c("Si", "No"))
levels(train$Survived)

arbol.titanic.simple <- rpart(formula, data = dfTitanic, control = rpart.control(minbucket = 50))
rpart.plot(arbol.titanic.simple) # gráfico del arbol simple

## 4. Validación cruzada

# Seleccionamos solo las variables que vamos a usar para entrenar el modelo

train <- train[, c(2, 3, 5, 6, 12, 14)]

# Eliminamos los 2 registros que tienen valores faltantes en Embarked

train <- na.omit(train)

caret.control <- trainControl(method = "repeatedcv",
                              number = 10, #10kf
                              repeats = 3) #repetidas 3 veces

train$Survived = as.factor(train$Survived) # no estaba ya como factor? revisar 

# Arbol de Lu

# arbolcv <- train(Survived ~ ., 
#                   data = train,
#                   method = "rpart",
#                   trControl = caret.control,
#                   tuneLength = 15) #se usan 15 valores distíntos para de CP
#  
# arbolcv 

# Gráfico del mejor modelo, aquel que da cp=0

# prp(arbolcv$finalModel, type = 0, extra = 1, under = TRUE)
# 
# 
# # Probabilidad
# 
# knitr::kable(head(predict(arbolcv$finalModel,newdata = test, type = "prob")))


# printcp(arbolcv)
# 
# plotcp(arbolcv, upper = "splits")

# Construir el árbol de clasificación - Vicky: lo de Lu lo comenté porque de esa manera no podíamos hacer el printcp y plotcp que pide el enunciado

arbol_titanic <- rpart(Survived ~ .,
                       data = train,
                       method = "class",
                       control = rpart.control(cp = 0.001, xval = 10))

printcp(arbol_titanic)

# Resultados: 
# Root node error: 272/712 = 0.38202. Significa que tenemos 712 observaciones de entrenamiento y que
# si el árbol predijera siempre la clase mayoritaria, cometería 272 errores. Eso resulta en un erro 
# inicial del 38,20 %.

# El error relativo de entrenamiento (rel error) disminuye a medida que aumentan las divisiones.
# Sin embargo, el error de validación cruzada (xerror) no disminuye continuamente.

# El árbol con 15 divisiones tiene un xerror = 0.47426, mientras que el árbol con 4 divisiones tiene un
# xerror = 0.46691. Por lo tanto, el árbol con 4 divisiones obtiene el menor error de validación cruzada.

# Justificación del cp elegido

# Mínimo error: el menor error es de 0.46691 que corresponde al cp de 0.0073529 con 4 divisiones.
# Regla 1-SE: xerror mínimo (0.46691) + xstd (0.037555) correspondiente, lo cual resulta en 0.504465. Se 
# busca un arbol cuyo xerror sea menor o igual a 0.504465. El arbol de 15 divisiones también tiene un xerror
# menor a 0.504465, pero se decide seguir con el de 4 divisiones por tener el xerror más bajo.

# Con ambas opciones, se elige el mismo cp de 0.0073529 con 4 divisiones.

plotcp(arbol_titanic, upper = "splits")

# Poda del arbol

modCart_titatic <- prune(arbol_titanic,
                         cp = arbol_titanic$cptable[arbol_titanic$cptable[, 2] == 4, "CP"])

rpart.plot(modCart_titatic, yesno = TRUE)


## 4. VALIDACIÓN CRUZADA, TUNEO Y PODA ----------------------------------------

seccion("4. VALIDACIÓN CRUZADA REPETIDA (5x10), TUNEO Y PODA")

f_derivadas <- update(f_base, . ~ . + Title + FamilySize + IsAlone)
f_completo  <- update(f_derivadas, . ~ . + Deck + HasCabin)
conjuntos <- list(Base = f_base, Derivadas = f_derivadas, Completo = f_completo)

valores_cp <- c(0, 0.0025, 0.005, 0.01, 0.02)
configuraciones <- expand.grid(
  conjunto = names(conjuntos),
  minsplit = c(5, 10, 20, 40),
  maxdepth = c(3, 4, 5, 6, 8),
  split    = c("gini", "information"),
  stringsAsFactors = FALSE)

cat("Grilla:", nrow(configuraciones), "configuraciones de crecimiento x",
    length(valores_cp), "valores de cp =", nrow(configuraciones)*length(valores_cp),
    "combinaciones\n")
cat("  conjunto : Base / Derivadas / Completo\n")
cat("  minsplit : 5, 10, 20, 40\n")
cat("  maxdepth : 3, 4, 5, 6, 8\n")
cat("  criterio : gini, information\n")
cat("  cp       : 0; 0,0025; 0,005; 0,01; 0,02\n\n")

# Truco: en lugar de ajustar un árbol por cada cp, dentro de cada fold se hace
# crecer UN solo árbol con cp = 0 y después se lo poda a cada cp de la grilla.
# El resultado es idéntico (la poda por costo-complejidad es anidada).
K <- 10; REPETICIONES <- 5
n_cfg <- nrow(configuraciones); n_cp <- length(valores_cp)
acc_arr <- array(NA_real_, dim = c(n_cfg, n_cp, REPETICIONES * K))
auc_arr <- acc_arr

cat("Corriendo validación cruzada (puede tardar ~1-2 minutos)...\n")
t_inicio <- Sys.time()
for (r in 1:REPETICIONES) {
  folds_r <- crear_folds(train$Survived, K, SEMILLA * 100 + r)
  for (k in 1:K) {
    tr <- train[folds_r != k, ]; va <- train[folds_r == k, ]
    columna <- (r - 1) * K + k
    for (g in 1:n_cfg) {
      arbol <- rpart(conjuntos[[configuraciones$conjunto[g]]], data = tr, method = "class",
                     parms = list(split = configuraciones$split[g]),
                     control = rpart.control(cp = 0, minsplit = configuraciones$minsplit[g],
                                             maxdepth = configuraciones$maxdepth[g], xval = 0))
      for (ci in 1:n_cp) {
        podado <- prune(arbol, cp = valores_cp[ci])
        p <- predict(podado, va, type = "prob")[, "Si"]
        acc_arr[g, ci, columna] <- mean(ifelse(p >= 0.5, "Si", "No") == va$Survived)
        auc_arr[g, ci, columna] <- auc_rapido(va$Survived, p)
      }
    }
  }
  cat("  repetición", r, "de", REPETICIONES, "completa\n")
}
cat(sprintf("Tiempo de la validación cruzada: %.1f segundos\n",
            as.numeric(difftime(Sys.time(), t_inicio, units = "secs"))))

resultados <- do.call(rbind, lapply(1:n_cfg, function(g) do.call(rbind, lapply(1:n_cp, function(ci)
  data.frame(configuraciones[g, ], cp = valores_cp[ci],
             acc = mean(acc_arr[g, ci, ]), acc_sd = sd(acc_arr[g, ci, ]),
             auc = mean(auc_arr[g, ci, ]), auc_sd = sd(auc_arr[g, ci, ]))))))
resultados <- resultados[order(-resultados$acc), ]

subtitulo("Las 10 mejores configuraciones (accuracy de validación cruzada 5x10)")
print(head(resultados, 10), row.names = FALSE, digits = 4)

subtitulo("Mejor configuración alcanzada por cada conjunto de predictores")
mejor_por_conjunto <- do.call(rbind, lapply(names(conjuntos), function(cn)
  head(resultados[resultados$conjunto == cn, ], 1)))
print(mejor_por_conjunto, row.names = FALSE, digits = 4)

# ---- ¿Aportan las variables derivadas? Comparación pareada fold a fold ----
idx_mejor <- function(cn) which(resultados$conjunto == cn)[1]
fila_cfg <- function(fila) {
  which(configuraciones$conjunto == resultados$conjunto[fila] &
        configuraciones$minsplit == resultados$minsplit[fila] &
        configuraciones$maxdepth == resultados$maxdepth[fila] &
        configuraciones$split    == resultados$split[fila])
}
pos <- sapply(c("Base","Derivadas","Completo"), function(cn) {
  f <- idx_mejor(cn)
  c(g = fila_cfg(f), ci = which(valores_cp == resultados$cp[f]))
})
acc_base <- acc_arr[pos["g","Base"], pos["ci","Base"], ]
acc_comp <- acc_arr[pos["g","Completo"], pos["ci","Completo"], ]
dif <- acc_comp - acc_base
prueba <- t.test(dif)
subtitulo("Comparación pareada Completo vs Base (fold a fold)")
cat(sprintf("Diferencia media = %.4f | IC 95%% = [%.4f, %.4f] | p-valor = %.4f\n",
            mean(dif), prueba$conf.int[1], prueba$conf.int[2], prueba$p.value))
cat("Diferencia positiva y consistente, pero chica: cerca de 1 punto porcentual.\n")

# ---- ¿Convenía imputar Age o dejar que rpart use divisiones sustitutas? ----
f_age_cruda <- Survived ~ Pclass + Sex + Age + SibSp + Parch + Fare + Embarked +
                          Title + FamilySize + IsAlone + Deck + HasCabin
comparar_age <- function(formula) {
  a <- c()
  for (r in 1:REPETICIONES) {
    fr <- crear_folds(train$Survived, K, SEMILLA * 100 + r)
    for (k in 1:K) {
      tr <- train[fr != k, ]; va <- train[fr == k, ]
      fit <- prune(rpart(formula, data = tr, method = "class",
                         control = rpart.control(cp = 0, minsplit = 20, maxdepth = 8, xval = 0)),
                   cp = 0.005)
      a <- c(a, mean(predict(fit, va, type = "class") == va$Survived))
    }
  }
  c(Accuracy = mean(a), sd = sd(a))
}
subtitulo("Imputación de Age frente al manejo nativo de faltantes de rpart")
print(round(rbind("Age imputada por titulo" = comparar_age(f_completo),
                  "Age cruda (surrogates)"  = comparar_age(f_age_cruda)), 4))

# ---- Regla 1-SE aplicada a la grilla ----
mejor <- resultados[1, ]
error_estandar <- mejor$acc_sd / sqrt(REPETICIONES * K)
umbral_1se <- mejor$acc - error_estandar
candidatos <- resultados[resultados$acc >= umbral_1se, ]
subtitulo("Regla 1-SE sobre la grilla")
cat(sprintf("Mejor accuracy CV = %.4f | SE = %.4f | umbral 1-SE = %.4f | dentro de 1 SE: %d de %d\n",
            mejor$acc, error_estandar, umbral_1se, nrow(candidatos), nrow(resultados)))
print(head(candidatos[order(candidatos$maxdepth, -candidatos$cp), ], 5),
      row.names = FALSE, digits = 4)
cat("\nLa superficie de respuesta es muy plana: la elección fina de hiperparámetros\n",
    "importa menos que la decisión de incluir Title y las variables de cabina.\n", sep = "")

# ---- Tabla de cp y poda por costo-complejidad ----
seccion("4b. TABLA DE CP Y PODA POR COSTO-COMPLEJIDAD")

MINSPLIT <- mejor$minsplit; MAXDEPTH <- mejor$maxdepth; CRITERIO <- mejor$split
cat("Configuración elegida: conjunto Completo, minsplit =", MINSPLIT,
    ", maxdepth =", MAXDEPTH, ", criterio =", CRITERIO, "\n")

set.seed(SEMILLA)
arbol_grande <- rpart(f_completo, data = train, method = "class",
                      parms = list(split = CRITERIO),
                      control = rpart.control(cp = 0, minsplit = MINSPLIT,
                                              maxdepth = MAXDEPTH, xval = 10))

# El xerror de rpart depende de la partición aleatoria de su validación cruzada
# interna: se promedia la tabla sobre 25 corridas con semillas distintas.
acumulado <- NULL
for (r in 1:25) {
  set.seed(1000 + r)
  a <- rpart(f_completo, data = train, method = "class", parms = list(split = CRITERIO),
             control = rpart.control(cp = 0, minsplit = MINSPLIT, maxdepth = MAXDEPTH, xval = 10))
  acumulado <- rbind(acumulado, as.data.frame(a$cptable))
}
tabla_cp <- aggregate(cbind(CP, `rel error`, xerror, xstd) ~ nsplit,
                      data = acumulado, FUN = mean)
tabla_cp <- tabla_cp[order(tabla_cp$nsplit), ]
tabla_cp$hojas <- tabla_cp$nsplit + 1

fila_min <- which.min(tabla_cp$xerror)
umbral_cp_1se <- tabla_cp$xerror[fila_min] + tabla_cp$xstd[fila_min]
fila_1se <- min(which(tabla_cp$xerror <= umbral_cp_1se))
cp_min <- tabla_cp$CP[fila_min]
cp_1se <- tabla_cp$CP[fila_1se]

subtitulo("Tabla de costo-complejidad (promedio de 25 validaciones cruzadas internas)")
print(tabla_cp[, c("nsplit","hojas","CP","rel error","xerror","xstd")],
      row.names = FALSE, digits = 5)
cat(sprintf("\nError de la raíz = %.4f\n", mean(train$Survived == "Si")),
    sprintf("cp de minimo xerror : %.5f  (nsplit = %d, %d hojas, xerror = %.4f)\n",
            cp_min, tabla_cp$nsplit[fila_min], tabla_cp$hojas[fila_min], tabla_cp$xerror[fila_min]),
    sprintf("umbral 1-SE = %.4f -> cp 1-SE : %.5f  (nsplit = %d, %d hojas, xerror = %.4f)\n",
            umbral_cp_1se, cp_1se, tabla_cp$nsplit[fila_1se], tabla_cp$hojas[fila_1se],
            tabla_cp$xerror[fila_1se]), sep = "")

g_cp <- ggplot(tabla_cp, aes(nsplit, xerror)) +
  geom_hline(yintercept = umbral_cp_1se, linetype = "dashed", colour = C_NO) +
  geom_errorbar(aes(ymin = xerror - xstd, ymax = xerror + xstd), width = 0.25,
                colour = C_GRIS, linewidth = 0.5) +
  geom_line(colour = C_SI, linewidth = 0.8) +
  geom_point(colour = C_SI, size = 2.4) +
  annotate("text", x = max(tabla_cp$nsplit), y = umbral_cp_1se, vjust = -0.6, hjust = 1,
           label = "umbral 1-SE", colour = C_NO, size = 3.1) +
  annotate("point", x = tabla_cp$nsplit[fila_min], y = tabla_cp$xerror[fila_min],
           shape = 21, size = 5, stroke = 1.1, colour = "#191919", fill = NA) +
  scale_x_continuous(breaks = tabla_cp$nsplit) +
  labs(title = "Error de validación cruzada según el tamaño del árbol",
       subtitle = "El círculo negro marca el mínimo de xerror; barras = ±1 xstd",
       x = "Cantidad de particiones (nsplit)", y = "xerror")
guardar(g_cp, "05_curva_cp.png", 8, 4.2)

# ---- Camino de poda: entrenamiento / validación cruzada / prueba ----
evaluar_poda <- function(cpv) {
  accs <- aucs <- c()
  for (r in 1:REPETICIONES) {
    fr <- crear_folds(train$Survived, K, SEMILLA * 100 + r)
    for (k in 1:K) {
      tr <- train[fr != k, ]; va <- train[fr == k, ]
      fit <- prune(rpart(f_completo, data = tr, method = "class", parms = list(split = CRITERIO),
                         control = rpart.control(cp = 0, minsplit = MINSPLIT,
                                                 maxdepth = MAXDEPTH, xval = 0)), cp = cpv)
      p <- predict(fit, va, type = "prob")[, "Si"]
      accs <- c(accs, mean(ifelse(p >= 0.5, "Si", "No") == va$Survived))
      aucs <- c(aucs, auc_rapido(va$Survived, p))
    }
  }
  ap <- prune(arbol_grande, cp = cpv)
  c(Hojas = sum(ap$frame$var == "<leaf>"),
    Entrenamiento = mean(predict(ap, train, type = "class") == train$Survived),
    CV = mean(accs), CV_sd = sd(accs), CV_AUC = mean(aucs),
    Prueba = mean(predict(ap, test, type = "class") == test$Survived))
}
camino <- as.data.frame(t(sapply(tabla_cp$CP, evaluar_poda)))
camino$cp <- round(tabla_cp$CP, 5)
subtitulo("Camino de poda (la columna de prueba es solo diagnóstico)")
print(camino[, c("cp","Hojas","Entrenamiento","CV","CV_sd","CV_AUC","Prueba")],
      row.names = FALSE, digits = 4)

g_sobre <- camino %>%
  select(Hojas, Entrenamiento, CV, Prueba) %>%
  pivot_longer(-Hojas, names_to = "Conjunto", values_to = "Accuracy") %>%
  mutate(Conjunto = factor(Conjunto, levels = c("Entrenamiento","CV","Prueba"))) %>%
  ggplot(aes(Hojas, Accuracy, colour = Conjunto, linetype = Conjunto)) +
  geom_line(linewidth = 0.8) + geom_point(size = 2) +
  scale_colour_manual(values = c(Entrenamiento = C_NO, CV = C_SI, Prueba = C_GRIS)) +
  scale_linetype_manual(values = c(Entrenamiento = "solid", CV = "solid", Prueba = "dashed")) +
  scale_x_continuous(breaks = camino$Hojas) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1),
                     breaks = seq(0.60, 0.90, 0.05)) +
  labs(title = "Entrenamiento, validación cruzada y prueba según el tamaño del árbol",
       subtitle = "La brecha entre entrenamiento y validación mide el sobreajuste",
       x = "Cantidad de hojas", y = "Accuracy")
guardar(g_sobre, "06_sobreajuste.png", 9, 4.4)

cat("\nDIAGNÓSTICO DE SOBREAJUSTE: la accuracy de entrenamiento crece de forma monótona\n",
    "con el tamaño del árbol mientras la de validación cruzada se estanca en 9 hojas.\n",
    "La brecha pasa de 1,6 puntos (4 hojas) a 3,3 (9 hojas) y 3,9 (sin podar).\n", sep = "")

# ---- Árbol final ----
# Se elige el cp de mínimo xerror porque es el de mejor accuracy y AUC de
# validación cruzada, y el objetivo del TP es maximizar capacidad predictiva.
arbol_final <- prune(arbol_grande, cp = cp_min)
arbol_1se   <- prune(arbol_grande, cp = cp_1se)
cat(sprintf("\nÁrbol final: %d hojas, cp = %.6f\nAlternativa 1-SE: %d hojas, cp = %.6f\n",
            sum(arbol_final$frame$var == "<leaf>"), cp_min,
            sum(arbol_1se$frame$var == "<leaf>"), cp_1se))

## 5. EVALUACIÓN DEL MODELO FINAL SOBRE EL CONJUNTO DE PRUEBA -----------------

seccion("5. EVALUACIÓN DEL MODELO FINAL (CONJUNTO DE PRUEBA)")

prob_test  <- predict(arbol_final, test,  type = "prob")[, "Si"]
prob_train <- predict(arbol_final, train, type = "prob")[, "Si"]
pred_test  <- factor(ifelse(prob_test  >= 0.5, "Si", "No"), levels = c("No","Si"))
pred_train <- factor(ifelse(prob_train >= 0.5, "Si", "No"), levels = c("No","Si"))

subtitulo("Matriz de confusión (prueba)")
matriz <- table(Predicho = pred_test, Real = test$Survived)
print(addmargins(matriz))

subtitulo("Métricas")
tabla_metricas <- rbind(Entrenamiento = metricas(train$Survived, pred_train),
                        Prueba        = metricas(test$Survived,  pred_test))
print(round(tabla_metricas, 4))
cat(sprintf("\nAccuracy de validación cruzada: %.4f\n",
            camino$CV[which.min(abs(camino$cp - cp_min))]))
cat(sprintf("Clasifica correctamente a %d de %d pasajeros (%.1f%%): %d falsos positivos y %d falsos negativos.\n",
            sum(diag(matriz)), sum(matriz), 100*sum(diag(matriz))/sum(matriz),
            matriz["Si","No"], matriz["No","Si"]))

# ---- Curva ROC y AUC ----
roc_test <- roc(test$Survived, prob_test, levels = c("No","Si"), direction = "<", quiet = TRUE)
ic_auc <- as.numeric(ci.auc(roc_test))
subtitulo("ROC y AUC")
cat(sprintf("AUC = %.4f  IC 95%% = [%.4f, %.4f]\n", as.numeric(auc(roc_test)), ic_auc[1], ic_auc[3]))
cat("Probabilidades distintas que el árbol emite sobre la prueba:",
    length(unique(round(prob_test, 4))), "\n")

datos_roc <- data.frame(fpr = 1 - roc_test$specificities, tpr = roc_test$sensitivities)
datos_roc <- datos_roc[order(datos_roc$fpr, datos_roc$tpr), ]
punto_05 <- data.frame(fpr = 1 - metricas(test$Survived, pred_test)["Especificidad"],
                       tpr = metricas(test$Survived, pred_test)["Sensibilidad"])
g_roc <- ggplot(datos_roc, aes(fpr, tpr)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = C_GRIS) +
  geom_line(colour = C_SI, linewidth = 0.9) + geom_point(colour = C_SI, size = 2) +
  geom_point(data = punto_05, shape = 21, size = 5, stroke = 1.2, colour = "#191919", fill = NA) +
  annotate("text", x = punto_05$fpr + 0.03, y = punto_05$tpr - 0.05,
           label = "umbral 0,5", hjust = 0, size = 3.1, colour = "#191919") +
  annotate("text", x = 0.62, y = 0.22,
           label = sprintf("AUC = %.3f\nIC 95%%: [%.3f; %.3f]", as.numeric(auc(roc_test)),
                           ic_auc[1], ic_auc[3]), hjust = 0, size = 3.4, colour = "#191919") +
  coord_equal() +
  scale_x_continuous(labels = scales::percent_format(accuracy = 1)) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  labs(title = "Curva ROC sobre el conjunto de prueba",
       subtitle = "La curva es escalonada: el árbol podado produce pocas probabilidades distintas",
       x = "1 - Especificidad (falsos positivos)", y = "Sensibilidad (verdaderos positivos)")
guardar(g_roc, "07_curva_roc.png", 7.5, 5)

# ---- Elección del umbral sobre predicciones fuera de fold ----
# Nunca se optimiza el umbral contra el test: eso lo convertiría en un segundo
# conjunto de validación y las métricas finales dejarían de ser honestas.
oof <- matrix(NA_real_, nrow(train), REPETICIONES)
accs <- aucs <- c()
for (r in 1:REPETICIONES) {
  fr <- crear_folds(train$Survived, K, SEMILLA * 100 + r)
  for (k in 1:K) {
    tr <- train[fr != k, ]; va <- train[fr == k, ]
    fit <- prune(rpart(f_completo, data = tr, method = "class", parms = list(split = CRITERIO),
                       control = rpart.control(cp = 0, minsplit = MINSPLIT,
                                               maxdepth = MAXDEPTH, xval = 0)), cp = cp_min)
    p <- predict(fit, va, type = "prob")[, "Si"]
    oof[fr == k, r] <- p
    accs <- c(accs, mean(ifelse(p >= 0.5, "Si", "No") == va$Survived))
    aucs <- c(aucs, auc_rapido(va$Survived, p))
  }
}
prob_oof <- rowMeans(oof)

umbrales <- seq(0.25, 0.70, by = 0.05)
tabla_umbral <- t(sapply(umbrales, function(th) {
  m <- metricas(train$Survived, factor(ifelse(prob_oof >= th, "Si", "No"), levels = c("No","Si")))
  c(Umbral = th, m[c("Accuracy","Sensibilidad","Especificidad","F1")],
    Youden = unname(m["Sensibilidad"] + m["Especificidad"] - 1))
}))
subtitulo("Umbrales evaluados sobre predicciones fuera de fold del entrenamiento")
print(round(tabla_umbral, 4))
th_youden <- umbrales[which.max(tabla_umbral[, "Youden"])]
cat(sprintf("\nUmbral que maximiza el índice de Youden fuera de fold: %.2f\n", th_youden))

subtitulo("Efecto del umbral sobre el conjunto de prueba")
print(round(rbind(`Umbral 0,50` = metricas(test$Survived, pred_test),
                  `Umbral 0,30` = metricas(test$Survived,
                     factor(ifelse(prob_test >= 0.30, "Si", "No"), levels = c("No","Si")))), 4))
cat("\nNos quedamos en 0,50: cualquier umbral entre 0,35 y 0,60 produce las mismas\n",
    "predicciones porque el árbol no emite ninguna probabilidad en ese rango.\n", sep = "")

# ---- Variabilidad de la estimación entre folds ----
subtitulo("Variabilidad entre los 50 folds (10 folds x 5 repeticiones)")
resumen_var <- data.frame(
  Metrica = c("Accuracy", "AUC"),
  Media   = c(mean(accs), mean(aucs)),
  Desvio  = c(sd(accs), sd(aucs)),
  Minimo  = c(min(accs), min(aucs)),
  Maximo  = c(max(accs), max(aucs)),
  Error_estandar = c(sd(accs), sd(aucs)) / sqrt(length(accs)))
print(resumen_var, row.names = FALSE, digits = 4)

g_var <- ggplot(data.frame(acc = accs), aes(acc)) +
  geom_histogram(bins = 14, fill = C_SI, colour = "white", linewidth = 0.4) +
  geom_vline(xintercept = mean(accs), colour = "#191919", linewidth = 0.7) +
  geom_vline(xintercept = mean(test$Survived == pred_test), colour = C_NO,
             linetype = "dashed", linewidth = 0.7) +
  annotate("text", x = mean(accs), y = Inf, vjust = 1.6, hjust = -0.08,
           label = sprintf("media CV = %.3f", mean(accs)), size = 3.1, colour = "#191919") +
  annotate("text", x = mean(test$Survived == pred_test), y = Inf, vjust = 3.2, hjust = 1.08,
           label = sprintf("prueba = %.3f", mean(test$Survived == pred_test)),
           size = 3.1, colour = C_NO) +
  scale_x_continuous(labels = scales::percent_format(accuracy = 1)) +
  labs(title = "Distribución de la accuracy entre folds",
       subtitle = "Cada observación es uno de los 50 folds de validación",
       x = "Accuracy del fold", y = "Frecuencia")
guardar(g_var, "08_variabilidad_folds.png", 8, 4)

## 6. INTERPRETACIÓN DEL ÁRBOL FINAL ------------------------------------------

seccion("6. INTERPRETACIÓN DEL ÁRBOL FINAL")

dibujar_arbol <- function(arbol, titulo, archivo, w = 11, h = 7) {
  dibujo <- function() rpart.plot(arbol, type = 2, extra = 106, under = TRUE,
    fallen.leaves = TRUE, box.palette = list("#fbe3d5", "#d8e6fa"),
    branch.lty = 1, branch.col = "#9c9c9c", shadow.col = NA,
    split.cex = 0.95, cex = NULL, main = titulo)
  dibujo()
  if (GUARDAR_GRAFICOS) {
    png(file.path(DIR_GRAFICOS, archivo), width = w*150, height = h*150, res = 150)
    dibujo(); dev.off()
  }
}
dibujar_arbol(arbol_final, "Árbol final podado", "09_arbol_final.png")

subtitulo("Estructura del árbol")
print(arbol_final)

subtitulo("Reglas de decisión")
print(rpart.rules(arbol_final, cover = TRUE, nn = TRUE, roundint = FALSE))

subtitulo("Hojas del árbol final, ordenadas por probabilidad de supervivencia")
hojas <- arbol_final$frame[arbol_final$frame$var == "<leaf>", ]
tabla_hojas <- data.frame(
  Nodo = rownames(hojas),
  n_entrenamiento = hojas$n,
  Prob_supervivencia = round(hojas$yval2[, 5], 3),
  Clase_predicha = ifelse(hojas$yval == 2, "Sobrevive", "No sobrevive"),
  Mal_clasificados = hojas$dev)
print(tabla_hojas[order(-tabla_hojas$Prob_supervivencia), ], row.names = FALSE)

cat("\nLECTURA EN LENGUAJE LLANO DE LAS HOJAS PRINCIPALES\n",
"1) 'Varones adultos sin cabina de cubierta alta: casi todos mueren.'\n",
"   Title Mr u Otros y cubierta distinta de A, D o E. 343 pasajeros (55 % del\n",
"   entrenamiento) con apenas 12 % de supervivencia: una sola regla resuelve\n",
"   más de la mitad del problema.\n",
"2) 'Mujeres y niños de 1ra y 2da clase: casi todas sobreviven.'\n",
"   132 pasajeros (21 %) con 94 % de supervivencia y solo 8 errores. Es la\n",
"   traducción literal de 'mujeres y niños primero' entre los pasajeros de pago alto.\n",
"3) 'Mujeres de 3ra clase con pasaje caro: mueren.' 33 pasajeros, 9 % de\n",
"   supervivencia. En 3ra clase el Fare es el total del grupo familiar, no el\n",
"   precio individual: una tarifa alta identifica familias numerosas, que no\n",
"   lograron evacuar juntas.\n",
"4) 'Niñas y niños de 3ra clase con pasaje barato: sobreviven.' 17 pasajeros,\n",
"   94 % de supervivencia: el criterio 'niños primero' también operó en 3ra clase.\n",
"5) 'Varones de cubiertas A, D o E menores de 43 años: sobreviven.' 17 pasajeros,\n",
"   71 %, frente al 31 % de sus pares mayores. Son las hojas más frágiles: 30 casos\n",
"   en total y apoyadas en Deck, informada solo para el 23 % de los pasajeros.\n", sep = "")

# ---- Importancia de las variables ----
subtitulo("Importancia relativa de las variables (%)")
imp <- sort(arbol_final$variable.importance, decreasing = TRUE)
imp_df <- data.frame(Variable = names(imp), Importancia = 100 * as.numeric(imp) / sum(imp))
print(data.frame(Variable = imp_df$Variable, Importancia = round(imp_df$Importancia, 1)),
      row.names = FALSE)

imp_df$Variable <- factor(imp_df$Variable, levels = rev(imp_df$Variable))
g_imp <- ggplot(imp_df, aes(Importancia, Variable)) +
  geom_col(fill = C_SI, width = 0.68) +
  geom_text(aes(label = sprintf("%.1f%%", Importancia)), hjust = -0.18, size = 3.1,
            colour = "#191919") +
  scale_x_continuous(expand = expansion(mult = c(0, 0.14))) +
  theme(panel.grid.major.y = element_blank(), panel.grid.major.x = element_line()) +
  labs(title = "Importancia relativa de las variables en el árbol final",
       subtitle = "Reducción total de impureza, incluidas las divisiones sustitutas",
       x = "Importancia (%)", y = NULL)
guardar(g_imp, "10_importancia_variables.png", 8, 4.4)

cat("\nTitle y Sex dominan: juntas suman más del 40 % de la importancia, exactamente\n",
    "lo que predice la regla 'mujeres y niños primero'. OJO: Sex no aparece como\n",
    "ningún corte del árbol y sin embargo tiene la segunda importancia más alta,\n",
    "porque rpart acredita también las divisiones sustitutas (surrogates): Title y\n",
    "Sex son casi redundantes y el algoritmo eligió Title porque separa un poco\n",
    "mejor (distingue a los varones menores de edad).\n", sep = "")

# ---- Alternativa parsimoniosa (regla 1-SE) ----
dibujar_arbol(arbol_1se, "Árbol de la regla 1-SE", "11_arbol_1se.png", 9, 5)
subtitulo("Comparación sobre el conjunto de prueba")
prob_1se <- predict(arbol_1se, test, type = "prob")[, "Si"]
comparacion_1se <- rbind(
  `Arbol final (minimo xerror)` = c(metricas(test$Survived, pred_test),
                                    AUC = auc_rapido(test$Survived, prob_test)),
  `Arbol 1-SE` = c(metricas(test$Survived,
                            factor(ifelse(prob_1se >= 0.5, "Si", "No"), levels = c("No","Si"))),
                   AUC = auc_rapido(test$Survived, prob_1se)))
print(round(comparacion_1se, 4))
cat("\nLos dos árboles producen exactamente las mismas predicciones duras sobre la\n",
    "prueba: las 5 hojas adicionales no reclasifican a nadie, solo cambian las\n",
    "probabilidades. La diferencia aparece únicamente en el AUC.\n", sep = "")

# ---- Limitaciones: grupos peor clasificados ----
subtitulo("Accuracy por sexo y clase (conjunto de prueba)")
test$acierto <- pred_test == test$Survived
por_grupo <- test %>% group_by(Sex, Pclass) %>%
  summarise(n = n(), Aciertos = sum(acierto), Accuracy = mean(acierto), .groups = "drop") %>%
  arrange(Accuracy)
print(as.data.frame(por_grupo), row.names = FALSE, digits = 3)

cat("\nLIMITACIONES\n",
"- Varones de 1ra clase: el peor grupo. El árbol los manda casi todos a la hoja\n",
"  'muere' pero cerca de un tercio sobrevivió; ninguna variable disponible\n",
"  distingue a quién le tocó un lugar en un bote.\n",
"- Mujeres de 3ra clase: tasa de supervivencia cercana al 50 % (una moneda al aire)\n",
"  y es donde el árbol arma su subestructura menos creíble a partir de Fare.\n",
"- Muestra chica: 623 de entrenamiento y 268 de prueba; varias hojas se apoyan en\n",
"  13 a 17 casos.\n",
"- Inestabilidad propia de CART: método de alta varianza, los cortes cambian con\n",
"  pocas observaciones distintas.\n",
"- Regla no monótona poco creíble: dentro de mujeres de 3ra, el árbol predice\n",
"  'sobrevive' con Fare < 8, 'muere' entre 8 y 15, y 'sobrevive' otra vez por\n",
"  encima de 15. Es ruido ajustado sobre 38 pasajeros.\n",
"- Deck y HasCabin son artefactos del registro: la cabina está anotada casi solo\n",
"  para 1ra clase, así que no serían usables en una predicción real previa al\n",
"  naufragio.\n",
"- Sesgos del dataset: 891 de los ~2.224 ocupantes, sin tripulación, con edades\n",
"  reconstruidas históricamente.\n", sep = "")

## 7. CONCLUSIONES ------------------------------------------------------------

seccion("7. CONCLUSIONES")

subtitulo("Resumen comparativo sobre el conjunto de prueba")
print(round(rbind(
  "Clase mayoritaria (todos mueren)" = metricas(test$Survived, pred_mayoritaria),
  "Regla del sexo" = metricas(test$Survived, pred_sexo),
  "Arbol rpart por defecto" = metricas(test$Survived, pred_default),
  "Arbol 1-SE (parsimonioso)" = metricas(test$Survived, predict(arbol_1se, test, type = "class")),
  "ARBOL FINAL (tuneado y podado)" = metricas(test$Survived, pred_test)), 4))

cat("\n",
"- Supera al modelo trivial por casi 20 puntos (81,0 % contra 61,6 %): la mejora es real.\n",
"- Supera a la regla del sexo por 2,2 puntos, con probabilidades graduadas en lugar\n",
"  de una predicción binaria rígida.\n",
"- Frente al árbol con parámetros por defecto la diferencia es de 1,1 puntos EN CONTRA\n",
"  (82,1 % contra 81,0 %), equivalente a 3 pasajeros y muy dentro del ruido de muestreo:\n",
"  el tuneo exhaustivo no compró capacidad predictiva adicional. Lo que sí aportó fue\n",
"  conocimiento sobre el problema y una estimación honesta del desempeño esperable.\n",
"\n",
"¿Lo usaríamos? Para describir y comunicar el patrón de supervivencia, sí: es\n",
"transparente y auditable regla por regla. Para predecir con máxima exactitud,\n",
"no: la sensibilidad de 65 % es baja y el método es inestable.\n",
"\n",
"MEJORAS PROPUESTAS\n",
"1. Ensambles (Random Forest, gradient boosting): atacan la varianza, 83-85 % típico.\n",
"2. Atacar el desbalance: parms = list(prior = c(0.5, 0.5)) o matriz de pérdida.\n",
"3. Más ingeniería de variables: agrupar por número de ticket, apellido, o tarifa\n",
"   por persona (Fare / tamaño del grupo del ticket).\n",
"4. Validación cruzada anidada: nuestra estimación es levemente optimista porque el\n",
"   cp se eligió con los mismos datos sobre los que se validó.\n",
"5. Más datos: con 891 registros, buena parte del esfuerzo se va en distinguir señal\n",
"   de ruido muestral.\n", sep = "")

## 8. APARTADO OPCIONAL: KAGGLE -----------------------------------------------

seccion("8. APARTADO OPCIONAL: KAGGLE")

if (file.exists("test.csv")) {
  # Mismo preprocesamiento, exactamente
  kaggle_crudo <- read.csv("test.csv", stringsAsFactors = FALSE)
  kaggle <- aplicar_imputacion(preparar_base(kaggle_crudo), par_imp)

  # El árbol final se reentrena sobre los 891 registros con la configuración ya
  # elegida, para no desaprovechar el 30 % reservado para prueba.
  datos_full <- aplicar_imputacion(datos, par_imp)
  set.seed(SEMILLA)
  arbol_kaggle <- prune(
    rpart(f_completo, data = datos_full, method = "class", parms = list(split = CRITERIO),
          control = rpart.control(cp = 0, minsplit = MINSPLIT, maxdepth = MAXDEPTH, xval = 10)),
    cp = cp_min)

  submission <- data.frame(
    PassengerId = kaggle_crudo$PassengerId,
    Survived = as.integer(predict(arbol_kaggle, kaggle, type = "class") == "Si"))
  stopifnot(nrow(submission) == 418, !any(is.na(submission$Survived)))
  write.csv(submission, "submission.csv", row.names = FALSE)

  cat("submission.csv generado.\n")
  print(head(submission), row.names = FALSE)
  cat(sprintf("Filas: %d | Predice supervivencia para %d pasajeros (%.1f%%)\n",
              nrow(submission), sum(submission$Survived), 100*mean(submission$Survived)))
  cat(sprintf("\nNuestra estimación propia: %.1f%% sobre prueba y %.1f%% por validación cruzada.\n",
              100*mean(pred_test == test$Survived), 100*mean(accs)),
      "Lo esperable es un score público de 76 % a 80 %. Si difiere: el score público se\n",
      "calcula sobre ~209 filas (error de muestreo de varios puntos), el modelo enviado se\n",
      "reentrena con 891 filas en vez de 623, y nuestro 81 % surge de un único split.\n", sep = "")
} else {
  cat("No se generó la predicción de Kaggle: falta test.csv en el directorio de trabajo.\n",
      "La cátedra entregó únicamente titanic.csv. Descargá test.csv (418 filas, sin la\n",
      "variable Survived) desde la competencia, dejalo en esta carpeta y volvé a correr el\n",
      "script: el bloque se ejecuta solo y genera submission.csv aplicando exactamente el\n",
      "mismo preprocesamiento.\n",
      "\nADVERTENCIA (del enunciado): los scores de 100 % del ranking público provienen de\n",
      "usar las respuestas reales publicadas en internet. No las usamos.\n", sep = "")
}

## 9. REPRODUCIBILIDAD --------------------------------------------------------

seccion("9. REPRODUCIBILIDAD")
cat("Semilla global: SEMILLA =", SEMILLA, "(número de grupo)\n",
    " - Partición 70/30 .................. set.seed(SEMILLA)\n",
    " - Folds de validación cruzada ...... set.seed(SEMILLA*100 + repetición)\n",
    " - xerror de rpart .................. promedio de 25 corridas, semillas 1000 + r\n",
    " - Árbol final ...................... set.seed(SEMILLA)\n\n", sep = "")
if (GUARDAR_GRAFICOS) cat("Figuras guardadas en ./", DIR_GRAFICOS, "/\n", sep = "")
print(sessionInfo())
