# =====================================================
# PRUEBA TÉCNICA – ANÁLISIS DE ASISTENCIA
# Autor: Erick Galindo De Jesus
# Descripción: Se realizo una limpieza de datos que permitiera obtener un dataframe
# con registros unicos y calcular el total de asistencia al curso.
# =====================================================


# --------------------------------
# Cargar librerías necesarias
# --------------------------------
library(ggplot2)
library(readxl)
library(tidyr)
library(dplyr)
library(stringr)
library(stringi)
library(stringdist)


# *EXTRACCION Y EXPLORACION DE LOS DATOS*


# -----------------------------------------------
# Exportar los datos de Excel a un Dataframe en R
# -----------------------------------------------
Datos <- read_xlsx("Base para prueba (1) (1).xlsx")


# --------------------
# Revisar estructura
# --------------------
head(Datos)
str(Datos)
summary(Datos)


# *LIMPIEZA Y ORGANIZACION DE LOS DATOS*


# ---------------------------------------------------
# Eliminamos duplicados usando el correo como llave 
# y creamos un nuevo dataframe que
# contenga los registros unicos
# ---------------------------------------------------
Datos_Unicos <- Datos %>%
  distinct(Email, .keep_all = TRUE) %>%
  arrange(Nombre)         


# -----------------------------------------------------------
# Creamos una nueva columna en los datos unicos que contiene 
# el nombre completo para usar como identificador
# -----------------------------------------------------------
Datos_Unicos <- Datos_Unicos %>%
  mutate(
    Nombre_Completo = paste(Nombre,  `Primer apellido`, `Segundo apellido`)
  )


# --------------------------
# Normalizamos los nombres 
# --------------------------
Datos_Unicos <- Datos_Unicos %>%
  mutate(
    Nombre_Completo = stri_trans_general(Nombre_Completo, "Latin-ASCII"),
    Nombre_Completo = str_to_title(Nombre_Completo)
  )


# ----------------------------------------------------
# Consolidamos la asistencia de cada participante
# y creamos un nuevo dataframe que reemplaza valores
# NA por 0 y se renombran las columnas de asistencia
# ----------------------------------------------------
Asistencia_Participantes <- Datos_Unicos %>%
  transmute(
    Nombre_Completo,
    sesion1 = replace_na(asistencia_ses1, 0),
    sesion2 = replace_na(asistencia_ses2, 0),
    sesion3 = replace_na(asistencia_ses3, 0),
    sesion4 = replace_na(asistencia_ses4, 0),
    sesion5 = replace_na(asistencia_ses5, 0)
  )


# ---------------------------------------------------
# Creamos una nueva columna que contiene el total
# de asistencias al curso de cada participante
# ---------------------------------------------------
Asistencia_Participantes <- Asistencia_Participantes %>%
  mutate(
    Total_Asistencia = rowSums(across(starts_with("sesion")))
  )


# *ANALISIS DE LOS DATOS*


# *NOTA IMPORTANTE*
# ------------------------------------------------------------------------
# Se identificaron posibles duplicados asociados a errores 
# tipográficos en los nombres (diferencias de al menos un caracter).
# Este tipo de inconsistencias podría resolverse aplicando técnicas 
# de similitud de cadenas como distancia de Levenshtein para identificar
# registros potencialmente pertenecientes a la misma persona.
# ------------------------------------------------------------------------


# --------------------------------------
# Se calcula la distancia de similitud 
# entre todos los nombres completos y 
# creamos una matriz de resultados
# --------------------------------------
dist_matrix <- stringdistmatrix(
  Datos_Unicos$Nombre_Completo,
  Datos_Unicos$Nombre_Completo,
  method = "lv"
)


# ----------------------------------------------------------------------
# Se identifican las posiciones dentro de la matriz donde la distancia
# es menor o igual a 2 (posible error tipográfico) y mayor que 0
# ----------------------------------------------------------------------
Errores_de_Captura <- which(dist_matrix <= 2 & dist_matrix > 0, arr.ind = TRUE)


#----------------------------------------------------------------------
# Se crea un dataframe que contiene los pares de nombres que presentan
# alta similitud y que podrían corresponder a errores de captura 
# en el nombre del participante y se imprime en consola.
#----------------------------------------------------------------------
data.frame(
  nombre1 = Datos_Unicos$Nombre_Completo[Errores_de_Captura[,1]],
  nombre2 = Datos_Unicos$Nombre_Completo[Errores_de_Captura[,2]]
)


# *RESULTADOS*


#---------------------------------------------------------------------------
# Creamos un Dataset con los participantes que tuvieron el menor desempeño
#---------------------------------------------------------------------------
Menor_Desempeno <- Asistencia_Participantes %>%
  filter(Total_Asistencia == min(Total_Asistencia))


# *VISUALIZACION*

# -------------------------------------------------------
# Se genera un histograma para analizar la distribución
# del total de sesiones asistidas por los participantes.
# -------------------------------------------------------
ggplot(Asistencia_Participantes, aes(x = Total_Asistencia)) +
  geom_histogram(binwidth = 1) +
  labs(
    title = "Distribución de asistencia al curso",
    x = "Total de sesiones asistidas",
    y = "Número de participantes"
  )


# *NOTA IMPORTANTE* 
# Se debe considerar que en el dataframe de los resultados 
# es posible que aparezcan registros que contienen errores 
# tipograficos o de captura, por lo cual la precicion del 
# analisis dependera de la correcion de estos errores, al tratarse
# de nombres de personas es muy arriesgado automatizar la solucion
# pues no hay una regla que determine su correcta escritura.