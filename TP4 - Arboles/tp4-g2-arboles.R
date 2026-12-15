library(tidyverse)

titanic <- read.csv("~/UA-MCD-IDM/TP4 - Arboles/titanic.csv")
str(titanic) # dejamos las mayusculas de los nombres

dfTitanic<-mutate(titanic, Survived = factor(Survived),
                  Pclass=factor(Pclass, levels=c("primera", "media", "alta"), ordered = T),
                humedad=factor(humedad, levels=c("normal", "alta"), ordered = T),
                viento=factor(viento),
                juego=factor(juego))

knitr::kable(head(dfJuego))


# 1) Exploración y preparación de datos
# - Breve análisis exploratorio (distribuciones, relación de las variables con Survived).
# - Tratamiento de datos faltantes (Age tiene alrededor de 20 % de NA y Cabin alrededor de 77 %): expliquen qué hicieron (imputar, crear categoría, excluir) y por qué.
# - Si crean variables nuevas (por ejemplo, el título extraído de Name, el tamaño de familia, el deck de Cabin), justifíquenlas y comparen el modelo con y sin ellas.