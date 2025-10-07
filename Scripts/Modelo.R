

#=====================================================================================
#/////////////////////////////////////Bases de datos
#/////////////////////////////////////Cantidad de Productores
#=====================================================================================

library(devtools)
library(tidyverse)
library(haven)
library(sjmisc)
library(sampling)
library(readxl)
library(purrr)
library(writexl)
library(ggplot2)
library(stringr)
library(igraph)
library(treemapify)
library(lubridate)
library(plotly)
library(tmaptools)
library(viridis)
library(kableExtra)
library(DT)
library(formattable)
library(factoextra)
library(cluster)
library(clValid)
library(janitor)
library(NbClust)
library(scales)

install.packages("scales", dependencies = TRUE)

#..........................Abriendo las bases de datos
e1<-"C:/Users/elias/OneDrive/Jarecdata/Temas de Investigacion/Docencia/EjerciciosR/Modelo_NBI/Bases/EHPM 2024.sav"
ehpm<-read_sav(e1)

#..........................Explorando la base

dplyr::glimpse(ehpm)
sum(ehpm$fac00) #----Población

#---Filtrando lo de hogar
frq(ehpm$r103,sort.frq = "desc",weights = ehpm$fac00 )

ehpmv<-ehpm |> filter(r103==1)#----Para filtrar la base a hogares

sum(ehpmv$fac00) #----Hogares

#..........................Explorando las variables

#..........Vivienda Digna/tipo de vivienda
#..........Servicios Básicos/acceso a inodoro
#..........Hacinamiento/numero de personas por habitación
#..........Asistencia Escolar/ niños de 6-12 años sin educación
#..........Capacidad de subsistencia/ dependencia economica y nivel educativo jh

#==================================================================================Dimensiones
#.......................................................D1:Vivienda Digna/tipo de vivienda

frq(ehpmv$r301,sort.frq = "desc",weights = ehpmv$fac00)

# Sintaxis
ehpmv <- ehpmv %>%
  mutate(d1_vivienda = case_when(
    r301 %in% c(4,5,6,7,8,9) ~ 1,
    TRUE ~ 0
  ))

frq(ehpmv$d1_vivienda,sort.frq = "desc",weights = ehpmv$fac00)

#......................................................D2:Servicios Básicos/acceso a inodoro
frq(ehpmv$r316,sort.frq = "desc",weights = ehpmv$fac00)

# Sintaxis
ehpmv <- ehpmv %>%
  mutate(d2_inodoro = case_when(
    r316 %in% c(2,5,7,6,4,3,8) ~ 1,
    TRUE ~ 0
  ))

frq(ehpmv$d2_inodoro,sort.frq = "desc",weights = ehpmv$fac00)
#......................................................D3:Hacinamiento (2.5 perosnas por habitación)
#---comprobando los miembros por hogar igual a población
miembros<-ehpmv |>select(miemh,fac00) |>  mutate(miembros=(miemh*fac00))

sum(miembros$miembros)

#----creando la variable de hacinamiento
ehpmv<-ehpmv |> mutate(Hacinamiento=miemh/r306)


frq(ehpmv$Hacinamiento,sort.frq = "desc",weights = ehpmv$fac00)

# Sintaxis
ehpmv <- ehpmv %>%
  mutate(d3_hacinamiento = case_when(
    Hacinamiento >= 2.5 ~ 1,
    TRUE ~ 0
  ))

frq(ehpmv$d3_hacinamiento,sort.frq = "desc",weights = ehpmv$fac00)

#......................................................D4:Escolaridad niños de 6-12 años (se trabaja con ehpm)
#----Etiquetando los niños de 6 a 12

#----se trabaja con la de población ehpm y se cra la bandera
ehpm <- ehpm |>
  mutate(d4_asistenciaescolar = case_when(
    r106 >= 6 & r106 <= 12 & r203 == 2 ~ 1,
    TRUE ~ 0
  ))

frq(ehpm$d4_asistenciaescolar ,sort.frq = "desc",weights = ehpm$fac00)

# se obtiene un resumen para pegarla a la hogares
escolaridad<-ehpm |> 
             group_by(idboleta) |> 
             summarise(inasistencia=sum(d4_asistenciaescolar)) |> 
             filter(inasistencia>0)

# se realiza el join de inasistencia con la de hogares
ehpmv<-left_join(ehpmv,escolaridad,by=c("idboleta"="idboleta"))


ehpmv <- ehpmv |>
  mutate(
    # Creamos una nueva columna para no perder la original
    d4_privacion_escolaridad = ifelse(inasistencia == 1 & !is.na(inasistencia), 1, 0)
  )

frq(ehpmv$d4_privacion_escolaridad,sort.frq = "desc",weights = ehpmv$fac00)

#........................................D5:Capacidad de subsistencia/ dependencia economica y nivel educativo jh
#----Etiquetando a la poblacion de 0 a 14 años y de 60 a más

#===================Dependencia economica
#-------Filtrando a la población se emplea la ehpm
ehpm <- ehpm |>
  mutate(dependiente = case_when(
    r106 <= 14 | r106 >= 60 ~ 1,
    TRUE ~ 0
  ))

frq(ehpm$dependiente ,sort.frq = "desc",weights = ehpm$fac00)

# se obtiene un resumen para pegarla a la hogares
dependencia<-ehpm |> 
             group_by(idboleta) |> 
             summarise(dependiente_economico=sum(dependiente)) |> 
             filter(dependiente_economico>0)

# se realiza el join de inasistencia con la de hogares
ehpmv<-left_join(ehpmv,dependencia,by=c("idboleta"="idboleta"))

ehpmv <- ehpmv |>
  mutate(
    # Creamos una nueva columna para no perder la original
    d5_dependencia_economica = ifelse(dependiente_economico == 1 & !is.na(dependiente_economico), 1, 0)
  )

frq(ehpmv$d5_dependencia_economica,sort.frq = "desc",weights = ehpmv$fac00)

#===================Bajo escolaridad jh

frq(ehpmv$r217 ,sort.frq = "desc",weights = ehpmv$fac00)

ehpmv <- ehpmv |>
  mutate(d5_bajaescolaridad_jh = case_when(
    r217 == 1 ~ 1,
    TRUE ~ 0
  ))

frq(ehpmv$d5_bajaescolaridad_jh,sort.frq = "desc",weights = ehpmv$fac00)

#=============================================================
#........................................Suma de las NBI

dplyr::glimpse(ehpmv)

ehpmv <- ehpmv |>
         mutate(SumPrivaciones=(d1_vivienda+d2_inodoro+d3_hacinamiento+d4_privacion_escolaridad+d5_dependencia_economica+d5_bajaescolaridad_jh))


e<- ehpmv|> # consulta
          dplyr::group_by(pobreza)|> 
          dplyr::summarise(privaciones=sum(SumPrivaciones*fac00))


# Asumimos que tu dataframe se llama "ehpmv"

ehpmv <- ehpmv %>%
  mutate(SumPrivaciones2 = case_when(
    SumPrivaciones >= 0 & SumPrivaciones <= 1 ~ "No pobre",
    SumPrivaciones >= 2 & SumPrivaciones <= 4 ~ "Pobreza relativa",
    SumPrivaciones >= 5                    ~ "Pobreza extrema"
  ))

#---Cuantía
consulta1<-ehpmv |> 
          group_by(SumPrivaciones2) |> 
          summarise(cantidad=sum(fac00))
consulta1


consulta2<-ehpmv |> 
          group_by(pobreza) |> 
          summarise(cantidad=sum(fac00))
consulta2
#--Frecuencias

frq(ehpmv$pobreza,sort.frq = "desc",weights = ehpmv$fac00)
frq(ehpmv$SumPrivaciones2,sort.frq = "desc",weights = ehpmv$fac00)


#=========================Comparaciones Graficas

# Crear el dataframe para el método NBI (Necesidades Básicas Insatisfechas)
datos_nbi <- tibble(
  categoria = c("No pobres", "Pobreza Alta", "Pobreza Media"),
  cantidad = c(672094, 14519, 1319497)
) %>% 
  add_column(metodo = "NBI")

# Crear el dataframe para el método de Línea de Pobreza
datos_linea <- tibble(
  categoria = c("Pobreza extrema", "Pobreza relativa", "No pobre"),
  cantidad = c(182249, 335468, 1488393)
) %>% 
  add_column(metodo = "Línea de Pobreza")

# Unificar categorías en el dataframe NBI
datos_nbi <- datos_nbi %>%
  mutate(categoria_unificada = case_when(
    categoria == "No pobres"     ~ "No Pobre",
    categoria == "Pobreza Media"  ~ "Pobreza Moderada/Relativa",
    categoria == "Pobreza Alta"   ~ "Pobreza Alta/Extrema"
  ))

# Unificar categorías en el dataframe de Línea de Pobreza
datos_linea <- datos_linea %>%
  mutate(categoria_unificada = case_when(
    categoria == "No pobre"         ~ "No Pobre",
    categoria == "Pobreza relativa"  ~ "Pobreza Moderada/Relativa",
    categoria == "Pobreza extrema"   ~ "Pobreza Alta/Extrema"
  ))

# Combinar ambos dataframes en uno solo
datos_combinados <- bind_rows(datos_nbi, datos_linea)


# Crear el gráfico de barras comparativo
ggplot(datos_combinados, aes(x = categoria_unificada, y = cantidad, fill = metodo)) +
  geom_bar(stat = "identity", position = "dodge") +
  geom_text(aes(label = scales::comma(cantidad)), 
            position = position_dodge(width = 0.9), 
            vjust = -0.5, 
            size = 3) +
  scale_y_continuous(labels = scales::comma) + # Formatear eje Y para mejor lectura
  labs(
    title = "Comparación de Pobreza: Método NBI vs. Línea de Pobreza",
    subtitle = "Cantidad de personas por categoría y método de medición",
    x = "Categoría de Pobreza",
    y = "Cantidad de Personas",
    fill = "Método de Medición"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    plot.subtitle = element_text(hjust = 0.5),
    axis.text.x = element_text(angle = 15, hjust = 1) # Inclinar etiquetas si se superponen
  )





# --- Bloque de preparación de datos (el mismo de antes) ---
# Cargar las librerías necesarias
library(dplyr)
library(ggplot2)

# Crear y combinar los dataframes
datos_nbi <- tibble(
  categoria = c("No pobres", "Pobreza Alta", "Pobreza Media"),
  cantidad = c(672094, 14519, 1319497)
) %>% add_column(metodo = "NBI")

datos_linea <- tibble(
  categoria = c("Pobreza extrema", "Pobreza relativa", "No pobre"),
  cantidad = c(182249, 335468, 1488393)
) %>% add_column(metodo = "Línea de Pobreza")

# Unificar categorías
datos_nbi <- datos_nbi %>%
  mutate(categoria_unificada = case_when(
    categoria == "No pobres" ~ "No Pobre",
    categoria == "Pobreza Media" ~ "Pobreza Moderada/Relativa",
    categoria == "Pobreza Alta" ~ "Pobreza Alta/Extrema"
  ))

datos_linea <- datos_linea %>%
  mutate(categoria_unificada = case_when(
    categoria == "No pobre" ~ "No Pobre",
    categoria == "Pobreza relativa" ~ "Pobreza Moderada/Relativa",
    categoria == "Pobreza extrema" ~ "Pobreza Alta/Extrema"
  ))

# Combinar en un solo dataframe
datos_combinados <- bind_rows(datos_nbi, datos_linea)





# Gráfico con barras horizontales
ggplot(datos_combinados, aes(x = categoria_unificada, y = cantidad, fill = metodo)) +
  geom_bar(stat = "identity", position = "dodge") +
  geom_text(aes(label = scales::comma(cantidad)), 
            position = position_dodge(width = 0.9), 
            hjust = -0.1, # Ajustamos la posición horizontal del texto
            size = 3) +
  scale_y_continuous(labels = scales::comma, limits = c(0, 1600000)) + # Ajustar límite para que quepa el texto
  labs(
    title = "Comparación de Pobreza (Vista Horizontal)",
    subtitle = "Cantidad de personas por categoría y método de medición",
    x = "Categoría de Pobreza",
    y = "Cantidad de Personas",
    fill = "Método de Medición"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    plot.subtitle = element_text(hjust = 0.5)
  ) +
  coord_flip() # ¡Esta es la función clave para girar el gráfico!


# Gráfico seccionado por categoría
ggplot(datos_combinados, aes(x = metodo, y = cantidad, fill = metodo)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = scales::comma(cantidad, accuracy = 1)), 
            vjust = -0.5, 
            size = 3.5) +
  scale_y_continuous(labels = scales::comma) +
  facet_wrap(~ categoria_unificada, scales = "free_y") + # ¡La función clave para seccionar!
  labs(
    title = "Comparación de Métodos de Pobreza por Categoría",
    subtitle = "Cada panel muestra una categoría de pobreza",
    x = "Método de Medición",
    y = "Cantidad de Personas",
    fill = "Método de Medición"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    plot.subtitle = element_text(hjust = 0.5),
    axis.text.x = element_text(angle = 15, hjust = 1),
    strip.text = element_text(face="bold", size=10) # Estilo para los títulos de las facetas
  )






# --- Bloque de preparación de datos (con el cálculo corregido) ---

# Cargar las librerías necesarias
library(dplyr)
library(ggplot2)
library(scales) 

# 1. Crear y combinar los dataframes
datos_nbi <- tibble(
  categoria = c("No pobres", "Pobreza Alta", "Pobreza Media"),
  cantidad = c(672094, 14519, 1319497)
) %>% add_column(metodo = "NBI")

datos_linea <- tibble(
  categoria = c("Pobreza extrema", "Pobreza relativa", "No pobre"),
  cantidad = c(182249, 335468, 1488393)
) %>% add_column(metodo = "Línea de Pobreza")

# Unificar categorías
datos_nbi <- datos_nbi %>%
  mutate(categoria_unificada = case_when(
    categoria == "No pobres" ~ "No Pobre",
    categoria == "Pobreza Media" ~ "Pobreza Moderada/Relativa",
    categoria == "Pobreza Alta" ~ "Pobreza Alta/Extrema"
  ))

datos_linea <- datos_linea %>%
  mutate(categoria_unificada = case_when(
    categoria == "No pobre" ~ "No Pobre",
    categoria == "Pobreza relativa" ~ "Pobreza Moderada/Relativa",
    categoria == "Pobreza extrema" ~ "Pobreza Alta/Extrema"
  ))

datos_combinados <- bind_rows(datos_nbi, datos_linea)


# 2. ¡LÍNEA CORREGIDA! Calcular el total y añadir la columna de porcentaje
datos_combinados <- datos_combinados %>%
  mutate(
    porcentaje = cantidad / sum(cantidad),
    # Esta es la línea que hemos ajustado para evitar el error
    etiqueta = paste0(comma(cantidad), "\n(", percent(round(porcentaje, 3)), ")")
  )


# --- Bloque del Gráfico (sin cambios) ---

ggplot(datos_combinados, aes(x = metodo, y = cantidad, fill = metodo)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = etiqueta), 
            vjust = -0.4,
            size = 4.5) +   
  scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.15))) +
  facet_wrap(~ categoria_unificada, scales = "free_y") +
  labs(
    title = "Comparación de Métodos de Pobreza por Categoría",
    subtitle = "Cada barra muestra la cantidad total y su porcentaje del gran total",
    x = "Método de Medición",
    y = "Cantidad de Personas",
    fill = "Método de Medición"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    plot.subtitle = element_text(hjust = 0.5),
    axis.text.x = element_text(angle = 15, hjust = 1),
    strip.text = element_text(face="bold", size=10),
    legend.position = "none"
  )

#----------------Graficos 2


# --- Cargar librerías y preparar los datos ---
library(dplyr)
library(ggplot2)
library(scales) 

# Crear y combinar los dataframes
datos_nbi <- tibble(
  categoria = c("No pobre", "Pobreza extrema", "Pobreza relativa"),
  cantidad = c(672094, 14519, 1319497)
) %>% add_column(metodo = "NBI")

datos_linea <- tibble(
  categoria = c("Pobreza extrema", "Pobreza relativa", "No pobre"),
  cantidad = c(182249, 335468, 1488393)
) %>% add_column(metodo = "Línea de Pobreza")

# Unificar categorías
datos_nbi <- datos_nbi %>%
  mutate(categoria_unificada = case_when(
    categoria == "No pobre" ~ "No Pobre",
    categoria == "Pobreza relativa" ~ "Pobreza Moderada/Relativa",
    categoria == "Pobreza extrema" ~ "Pobreza Alta/Extrema"
  ))

datos_linea <- datos_linea %>%
  mutate(categoria_unificada = case_when(
    categoria == "No pobre" ~ "No Pobre",
    categoria == "Pobreza relativa" ~ "Pobreza Moderada/Relativa",
    categoria == "Pobreza extrema" ~ "Pobreza Alta/Extrema"
  ))

datos_combinados <- bind_rows(datos_nbi, datos_linea)

# Calcular el total y crear la etiqueta
datos_combinados <- datos_combinados %>%
  mutate(
    porcentaje = cantidad / sum(cantidad),
    etiqueta = paste0(comma(cantidad), "\n(", percent(round(porcentaje, 3)), ")")
  )



# Gráfico de barras verticales con texto más grande
ggplot(datos_combinados, aes(x = categoria_unificada, y = cantidad, fill = metodo)) +
  geom_bar(stat = "identity", position = "dodge") +
  geom_text(aes(label = etiqueta), 
            position = position_dodge(width = 0.9), 
            vjust = -0.4,
            size = 4) + # Tamaño de etiqueta de datos
  scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.15))) +
  labs(
    title = "Comparación de Pobreza: Método NBI vs. Línea de Pobreza",
    subtitle = "Cantidad de hogares y porcentaje del total",
    x = "Categoría de Pobreza",
    y = "Cantidad de Hogares",
    fill = "Método de Medición"
  ) +
  theme_minimal() +
  # --- AJUSTES DE TAMAÑO DE TEXTO ---
  theme(
    plot.title = element_text(size = 18, hjust = 0.5, face = "bold"),
    plot.subtitle = element_text(size = 14, hjust = 0.5),
    axis.title = element_text(size = 12),
    axis.text = element_text(size = 11),
    legend.title = element_text(size = 12),
    legend.text = element_text(size = 11)
  )




# Gráfico de barras horizontales con texto más grande
ggplot(datos_combinados, aes(x = categoria_unificada, y = cantidad, fill = metodo)) +
  geom_bar(stat = "identity", position = "dodge") +
  geom_text(aes(label = etiqueta), 
            position = position_dodge(width = 0.9), 
            hjust = -0.1,
            size = 4) + # Tamaño de etiqueta de datos
  scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.15))) +
  labs(
    title = "Comparación de Pobreza (Vista Horizontal)",
    subtitle = "Cantidad de hogares y porcentaje del total",
    x = "Categoría de Pobreza",
    y = "Cantidad de Hogares",
    fill = "Método de Medición"
  ) +
  theme_minimal() +
  coord_flip() +
  # --- AJUSTES DE TAMAÑO DE TEXTO ---
  theme(
    plot.title = element_text(size = 18, hjust = 0.5, face = "bold"),
    plot.subtitle = element_text(size = 14, hjust = 0.5),
    axis.title = element_text(size = 12),
    axis.text = element_text(size = 11),
    legend.title = element_text(size = 12),
    legend.text = element_text(size = 11)
  )




# Gráfico de facetas con texto más grande
ggplot(datos_combinados, aes(x = metodo, y = cantidad, fill = metodo)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = etiqueta), 
            vjust = -0.4,
            size = 4.5) + # Tamaño de etiqueta de datos
  scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.15))) +
  facet_wrap(~ categoria_unificada, scales = "free_y") +
  labs(
    title = "Comparación de Métodos de Pobreza por Categoría",
    subtitle = "Cada barra muestra la cantidad total y su porcentaje del gran total",
    x = "Método de Medición",
    y = "Cantidad de Personas",
    fill = "Método de Medición"
  ) +
  theme_minimal() +
  # --- AJUSTES DE TAMAÑO DE TEXTO ---
  theme(
    plot.title = element_text(size = 18, hjust = 0.5, face = "bold"),
    plot.subtitle = element_text(size = 14, hjust = 0.5),
    strip.text = element_text(size = 12, face = "bold"), # Títulos de las facetas
    axis.title = element_text(size = 12),
    axis.text = element_text(size = 11),
    legend.position = "none"
  )








#=============================================================================================================================Modelo PCA 
#.............................................................................................................................
# Corrida de los modelos para definir pobreza
# Modelo PCA y Cluster
#.............................................................................................................................
# Modelo PCA

# Para análisis de Componentes Principales PCA
dplyr::glimpse(ehpmv)

#63
#data_pca <- ehpmv[, c(685,684,682,679,677,676)]

data_pca <- ehpmv |> 
            select(d1_vivienda,d2_inodoro, d3_hacinamiento, 
                  d4_privacion_escolaridad, d5_dependencia_economica,d5_bajaescolaridad_jh)

# Se sustituye 
data_pca[is.na(data_pca)] <- 0

pca_result <- prcomp(data_pca, center = TRUE, scale. = TRUE)
# Mostrar resumen del PCA
summary(pca_result)



# Graficar las varianzas (scree plot)
plot(pca_result, type = "l", main = "Scree Plot")

# Graficar el biplot
biplot(pca_result, main = "Biplot de las dos primeras componentes")

pca_result$rotation

ar<-pca_result$rotation

ar<-as.data.frame(ar)

#=====================Construcción de un índice con los valores de los PCA
# 1. Extraer las puntuaciones de la primera componente principal (PC1)
# Estas son las puntuaciones de cada fila (hogar) en la PC1.
# Este es tu índice en su forma original.
indice_nbi <- pca_result$x[, 1]

# 2. (Opcional pero muy recomendado) Normalizar el índice a una escala de 0 a 100
# El índice original está centrado en 0, lo que puede ser poco intuitivo.
# Al normalizarlo, 0 será el hogar con menor precariedad y 100 el de mayor precariedad.
indice_nbi_normalizado <- (indice_nbi - min(indice_nbi)) / (max(indice_nbi) - min(indice_nbi)) * 100

# 3. Añadir el nuevo índice a tu dataframe original
# Esto es fundamental para poder analizarlo junto con tus otras variables.
ehpmv$indice_nbi <- indice_nbi
ehpmv$indice_nbi_normalizado <- indice_nbi_normalizado

# 4. Verificar el resultado
# Muestra las primeras filas de los nuevos índices en tu dataframe
print("Primeras filas con los nuevos índices:")
head(ehpmv[, c("indice_nbi", "indice_nbi_normalizado")])

# Muestra un resumen estadístico del índice normalizado
print("Resumen del índice normalizado:")
summary(ehpmv$indice_nbi_normalizado)

#=======================Recodificando

# Usamos mutate() para crear la nueva columna y case_when() para la lógica
ehpmv <- ehpmv %>%
  mutate(categoria_nbi_dplyr = case_when(
    indice_nbi_normalizado <= 25            ~ 1,
    indice_nbi_normalizado > 25 & indice_nbi_normalizado <= 55 ~ 2,
    indice_nbi_normalizado > 55 & indice_nbi_normalizado <= 100 ~ 3
  ))

# Verificamos el resultado
print("Vista previa de la nueva variable (con dplyr):")
head(ehpmv[, c("indice_nbi_normalizado", "categoria_nbi_dplyr")])

print("Frecuencia de cada categoría (con dplyr):")
table(ehpmv$categoria_nbi_dplyr)


e<-ehpmv |> group_by(pobreza2) |> frq(categoria_nbi_dplyr) 

ehpmv <- ehpmv %>%
  mutate(pobreza2 = if_else(pobreza %in% c(1, 2), 1, 0))