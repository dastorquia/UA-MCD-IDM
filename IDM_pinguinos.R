library(dplyr)
library(factoextra)
library(ggdendro)
library(cowplot)
library(tidyr)
library(knitr)
library(cluster)
library(janitor)

##################################
# LECTURA Y PREPARACIÓN DE DATOS
##################################

#Leer datos
pinguinos <- read.csv("pinguinos.csv", sep = ";")
pinguinos_numericos <- select(pinguinos, -species, - island, -sex)

# Estandarizar
pinguinos_std <- scale(pinguinos_numericos)

summary(pinguinos_std)

# 1) Aplicar un método de agrupamiento jerárquico considerando sólo las características 
# numéricas. 

# Matriz de distancias euclídeas
d <- dist(pinguinos_std, method = "euclidean")

# Agrupamiento jerárquico
hc <- hclust(d, method = "ward.D2")

# Graficar el dendograma
plot(hc)

# oculatando etiquetas
plot(hc, labels = FALSE, hang = -1,
     main = "Clustering jerárquico - Pinguinos",
     xlab = "", sub = "")

#gráfico coloreando los clusters

fviz_dend(
  hc,
  k = 2,
  rect = TRUE,
  rect_fill = FALSE,
  show_labels = FALSE,
  cex = 0.7,
  color_labels_by_k = TRUE,
  main = "Clustering jerárquico - Pinguinos")

grupos_hc <- cutree(hc, k = 2)

# Incorporar al dataframe original
pinguinos_numericos$cluster_hc <- factor(grupos_hc)

# Medidas de las variables por cluster
vars_to_cluster <- colnames(pinguinos_std)

tabla_resumen <- pinguinos_numericos %>%
  group_by(cluster_hc) %>%
  summarise(
    n = n(),
    across(all_of(vars_to_cluster), mean),
    .groups = "drop")

kable(tabla_resumen, digits = 2)

# 2) ¿Qué características tienen los grupos formados? 

# Puede observarse que en el grupo 1 hay 214 pinguinos, mientras que en el grupo 2 hay 119 ejemplares. En el grupo 1, 
# los pinguinos tienen un pico más corto (42 mm) y más profundo (18.37 mm) con respecto a los del grupo 2, 
# los cuales tienen un pico de una longitud promedio de 47.57 mm y una profundidad promedio de
# 15 mm. Con respecto a las aletas, los pinguinos del grupo 1 tiene aletas más cortas, de 191.92 mm, y los del grupo 2 son
# más largas, de 217.24 mm. Por último, los pinguinos del grupo 2 son más pesados y de mayor tamaño que los pinguinos del 
# grupo 1. Estos últimos pesan aproximadamente 3.7 kg (3714.72 g), mientras que los del grupo 2 pesan aproximadamente 
# 5 kg (5092.44 g).

# 3) ¿Qué relación hay entre los clusters obtenidos y las especies? 
  
pinguinos$cluster_hc <- factor(grupos_hc)

tabyl(pinguinos, species, cluster_hc)

# Las especies Adelie y Chinstrap  se encuentran en el cluster 1, sin representación en el cluster 2, y la especie Gentoo solo se
# encuentra en el cluster 2. 

# 4) ¿Cómo se distribuyen las variables categóricas ‘island’, y ’sex’ en los clusters 
# encontrados? ¿Qué se puede interpretar? 

tabyl(pinguinos, island, cluster_hc)
tabyl(pinguinos, sex, cluster_hc)

# Las especies de pinguinos que se encuentran en el cluster 1 (Adelie y Chinstrap), se distribuyen en las tres islas (Biscoe, 
# Dream y Torgersen), mientras que los pinguinos Gentoo del cluster 2 solo se encuentran en la isla Biscoe. Con respecto al sexo
# de los pinguinos, el cluster 1 está dividido en un 50% femenino y el otro 50% masculino. En cambio, en el cluster 2 hay una pequeña
# diferencia a favor del sexo masculino (58 pinguinos femeninos y 61 masculinos).

# 5) Repetir el agrupamiento incorporando las variables categóricas island y sex. Seleccionar 
# una medida de disimilitud adecuada para variables mixtas y comparar los resultados con 
# los obtenidos anteriormente. 

# Medida de disimilitud - Jaccard

pinguinos_mixto <- select(pinguinos, -species, -cluster_hc)

pinguinos_mixto$sex <- factor(pinguinos_mixto$sex)
pinguinos_mixto$island <- factor(pinguinos_mixto$island)

str(pinguinos_mixto)

d_jaccard <- daisy(pinguinos_mixto, metric = "gower")
fit_jaccard <- hclust(d_jaccard, method = "complete")

fviz_dend(
  fit_jaccard,
  k = 2,
  rect = TRUE,
  rect_fill = FALSE,
  show_labels = FALSE,
  cex = 0.7,
  color_labels_by_k = TRUE,
  main = "Clustering jerárquico mixto (Jaccard) - Pinguinos")

grupos_hc_mixto <- cutree(fit_jaccard, k = 2)

# Incorporar al dataframe original
pinguinos_mixto$cluster_hc <- factor(grupos_hc_mixto)

# Medidas de las variables por cluster
vars_to_cluster_mixto <- (pinguinos_mixto) %>%
  select(where(is.numeric)) %>%
  names()

tabla_resumen <- pinguinos_mixto %>%
  group_by(cluster_hc) %>%
  summarise(
    n = n(),
    across(all_of(vars_to_cluster_mixto), mean),
    .groups = "drop")

kable(tabla_resumen, digits = 2)

# Puede observarse que en el grupo 1 hay 226 pinguinos, mientras que en el grupo 2 hay 107 ejemplares.A diferencia de las
# observaciones anteriores que solo consideraban las variables numéricas, se concluye que el grupo 2 quedó con menos ejemplares.
# En el grupo 1, los pinguinos tienen un pico más largo (45.78 mm) y menos profundo (16.95 mm) con respecto a los del grupo 2, 
# los cuales tienen un pico de una longitud promedio de 40.22 mm y una profundidad promedio de
# 17.61 mm. Con respecto a las aletas, los pinguinos del grupo 1 tiene aletas más largas, de 206.61 mm, y los del grupo 2 son
# más cortas, de 189.05 mm. Por último, los pinguinos del grupo 1 son más pesados y de mayor tamaño que los pinguinos del 
# grupo 2. Estos últimos pesan aproximadamente 3.4 kg (3419.16 g), mientras que los del grupo 1 pesan aproximadamente 
# 4.5 kg (4580.09 g).

# En resumen, comparando las dos observaciones hechas con método jerárquico, al incluir las variables cualitativas, podemos
# observar que las conclusiones se invierten. 

tabyl(pinguinos_mixto, island, cluster_hc)
tabyl(pinguinos_mixto, sex, cluster_hc)

# Se puede observar que los pinguinos de ambos grupos están distribuidas en las tres islas. Sin embargo, identificamos que hay 
# mucha más presencia de los pinguinos del grupo 1 en la isla Biscoe (141 pinguinos contra 22 pinguinos del grupo 2). En las otras
# dos islas, la cantidad de pinguinos de ambos grupos es prácticamente igual. En cuanto al sexo de los pinguinos, se observa que
# en el grupo 1 predominan los pinguinos masculinos (168 ejemplares), y que en el grupo 2 observamos la ausencia de los pinguinos
# masculinos. En este último solo se encuentran 107 pinguinos femeninos.

# Medida de disimilitud - Simple matching

d_matching <- daisy(pinguinos_mixto, metric = "gower")
fit_matching <- hclust(d_matching, method = "complete")

fviz_dend(
  fit_matching,
  k = 2,
  rect = TRUE,
  rect_fill = FALSE,
  show_labels = FALSE,
  cex = 0.7,
  color_labels_by_k = TRUE,
  main = "Clustering jerárquico mixto (Matching) - Pinguinos")

grupos_hc_mixto_mat <- cutree(fit_matching, k = 2)






