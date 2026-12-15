# Paquetes requeridos: rpart, rpart.plot, pROC, ggplot2, dplyr, tidyr, knitr
library(rpart)        # CART
library(rpart.plot)   # gráfico del árbol
library(pROC)         # curva ROC y AUC
library(ggplot2)
library(dplyr)
library(tidyr)
library(knitr)

titanic <- read.csv("~/UA-MCD-IDM/TP4 - Arboles/titanic.csv")
str(titanic) # dejamos las mayusculas de los nombres

# 1) Exploración y preparación de datos
dfTitanic<-mutate(titanic, Survived = factor(Survived),
                  Pclass=factor(Pclass),
                  Sex=factor(Sex),
                  Embarked=factor(Embarked))
               
knitr::kable(head(dfTitanic))
knitr::kable(summary(dfTitanic))

install.packages("skimr")
library(skimr)
skim(dfTitanic)

tabla_sup <- dfTitanic %>%
  count(Survived) %>%
  mutate(Clase = ifelse(Survived == 0, "No sobrevivió", "Sobrevivió"),
         Proporcion = round(n / sum(n), 4)) %>%
  select(Clase, n, Proporcion)
kable(tabla_sup, caption = "Distribución de la variable respuesta (n = 891)")

# De los 891 registros, el 61,62% no sobrevivió y el 38,38% restante sí lo hizo. 

## Datos faltantes
faltantes <- data.frame(
  Variable = names(dfTitanic),
  NA_o_vacio = sapply(dfTitanic, function(x) sum(is.na(x) | x == "")),
  row.names = NULL) %>%
  mutate(Porcentaje = round(100 * NA_o_vacio / nrow(dfTitanic), 1)) %>%
  filter(NA_o_vacio > 0)
kable(faltantes, caption = "Variables con datos faltantes")
# De los 891 registros, obtenemos valores faltantes para las siguientes variables:
# *Age, 177 (19.9%); Cabin, 687 (77.1%); Embarked, 2 (0.2%).
#
# Se decidió imputar los valores faltantes referentes a "Age" y "Embarked".
# Mientras que no se imputaron los valores faltantes de "Cabin". Para no perder
# esa información lo que se hizo fue crear dos nuevas variables, utilizadas para 
# reflejar si el pasajero tenía o no cabina. 

# 1.1 - Imputación de Age
# Se creó una variable "Title" con los titulos pertenecientes en la variable Name
# (Mr, Mrs, Miss, Master, Otros )


preparar_base <- function(df) {
  df$Title <- ifelse(grepl("Mr\\.", df$Name), "Mr",
                     ifelse(grepl("Mrs\\.|Mme\\.", df$Name), "Mrs",
                            ifelse(grepl("Miss\\.|Mlle\\.|Ms\\.", df$Name), "Miss",
                                   ifelse(grepl("Master\\.", df$Name), "Master",
                                          "Otros"))))
  df$Title <- factor(
    df$Title,
    levels = c("Master", "Miss", "Mr", "Mrs", "Otros")
  )
  
  return(df)
}

dfTitanic <- preparar_base(dfTitanic)
view(dfTitanic)

# - Breve análisis exploratorio (distribuciones, relación de las variables con Survived).
# - Tratamiento de datos faltantes (Age tiene alrededor de 20 % de NA y Cabin alrededor de 77 %): expliquen qué hicieron (imputar, crear categoría, excluir) y por qué.
# - Si crean variables nuevas (por ejemplo, el título extraído de Name, el tamaño de familia, el deck de Cabin), justifíquenlas y comparen el modelo con y sin ellas.