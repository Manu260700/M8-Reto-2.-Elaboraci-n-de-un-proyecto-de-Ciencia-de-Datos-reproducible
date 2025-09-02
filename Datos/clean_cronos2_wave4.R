## Nombre del archivo: clean_cronos2_wave4.R
##
## Este script en R carga los datos del proyecto CRONOS2
## (archivo `CRON2W4e01.csv`) y realiza una depuración básica de las
## variables para facilitar su uso en análisis posteriores.  A lo largo del
## código se incluyen comentarios explicando el propósito de
## cada paso, de modo que cualquier persona interesada en el proyecto pueda
## seguir el flujo de trabajo sin dificultad.
##
## El código se basa en la información contenida en el fichero HTML
## proporcionado (codebook) para entender la estructura de las variables,
## sus valores, y los códigos de datos faltantes. Las operaciones
## realizadas incluyen:
##
##  - Carga de librerías necesarias.
##  - Lectura del fichero CSV.
##  - Conversión de cadenas de fecha y hora a objetos POSIXct.
##  - Recodificación de variables categóricas a factores con etiquetas
##    descriptivas (por ejemplo: país, sexo, nivel educativo, etc.).
##  - Reemplazo de códigos especiales que representan valores perdidos
##    (por ejemplo: 9, 66, 77, 88, 99, 777, 888, 999) por NA.
##  - Limpieza de las preguntas del cuestionario (variables `w4q*`) mediante
##    una función genérica que decide si el código de valor perdido es 9 o 99
##    dependiendo del rango de la escala.
##  - Exportación opcional del conjunto de datos depurado a un nuevo archivo.
##
## Antes de ejecutar este script asegúrate de que el fichero
## `CRON2W4e01.csv` esté disponible en el mismo directorio de trabajo. Puedes
## ajustar la variable `data_path` si necesitas leer desde otra ruta.
## -----------------------------------------------------------------------------

## Cargar librerías -----------------------------------------------------------
# readr y dplyr son parte del tidyverse y facilitan la lectura y
# manipulación de datos. lubridate ayuda con fechas y horas.
library(readr)      # lectura de archivos CSV de forma rápida
library(dplyr)      # manipulación de datos (mutate, select, etc.)
library(lubridate)  # funciones de fecha y hora

## Definir ruta del archivo ----------------------------------------------------
# Modifica esta variable si el CSV se encuentra en otra ubicación.
data_path <- "CRON2W4e01.csv"

## Lectura de datos -----------------------------------------------------------
# read_csv() detecta el tipo de cada columna de forma automática.
cron_df <- read_csv(data_path, show_col_types = FALSE)

# Inspección inicial del conjunto de datos
# glimpse() muestra un resumen de los tipos de datos y de las primeras
# observaciones.
glimpse(cron_df)

## Conversión de columnas de fecha y hora -------------------------------------
# Algunas columnas contienen cadenas de texto con fechas y horas en formato
# "YYYY-MM-DD HH:MM:SS". Las convertimos a objetos POSIXct para facilitar
# cálculos posteriores (por ejemplo, duraciones).
fecha_hora_cols <- c(
  "inwds",     # inicio de la entrevista
  "inwde",     # fin de la entrevista
  "w4ininwe",  # fin del bloque de introducción
  "w4sdinwe",  # fin del bloque de sociedad (society development)
  "w4fdinwe",  # fin del bloque de diversidad familiar
  "w4poinwe",  # fin del bloque de populismo
  "w4teinwe",  # fin del bloque de tecnocracia
  "w4mhinwe",  # fin del bloque de salud mental
  "w4itinwe",  # fin del bloque de confianza institucional
  "w4htinwe",  # fin del bloque de ayuda/helpttext
  "lastansw"   # identifica la última pregunta respondida (no es una fecha)
)

# Convertimos cada columna en un objeto POSIXct cuando el formato es válido.
cron_df <- cron_df %>%
  mutate(across(all_of(fecha_hora_cols), ~ parse_date_time(., orders = "%Y-%m-%d %H:%M:%S", tz = "UTC"), .names = "{col}"))

## Conversión de la fecha de producción --------------------------------------
# La variable proddate indica la fecha en la que se produjo el fichero de
# datos. Convierte la cadena a objeto Date para que quede claro que es
# simplemente una fecha sin hora.
cron_df <- cron_df %>%
  mutate(proddate = as_date(proddate))

## Recodificación de variables categóricas ------------------------------------
# A continuación se definen vectores de recodificación para diversas
# variables. Los nombres a la izquierda corresponden a los códigos originales
# y los valores a la derecha a las etiquetas descriptivas.

# País (cntry) – códigos ISO de dos letras a nombres completos.
country_map <- c(
  AT = "Austria", BE = "Belgium", BG = "Bulgaria", CH = "Switzerland",
  CY = "Cyprus", CZ = "Czechia", DE = "Germany", DK = "Denmark",
  EE = "Estonia", ES = "Spain", FI = "Finland", FR = "France",
  GB = "United Kingdom", HR = "Croatia", HU = "Hungary",
  IE = "Ireland", IS = "Iceland", IT = "Italy", LT = "Lithuania",
  LV = "Latvia", ME = "Montenegro", NL = "Netherlands",
  NO = "Norway", PL = "Poland", PT = "Portugal", RS = "Serbia",
  SE = "Sweden", SI = "Slovenia", SK = "Slovakia"
)

# Género (gndr)
gndr_map <- c(`1` = "Hombre", `2` = "Mujer", `9` = NA_character_)

# Modo de entrevista (mode)
mode_map <- c(
  `1` = "Entrevista presencial (CAPI)",
  `2` = "Entrevista por videoconferencia",
  `3` = "Autoadministrado web (CAWI)",
  `4` = "Autoadministrado en papel",
  `9` = NA_character_
)

# Nivel educativo máximo (eisced)
eisced_map <- c(
  `0` = "No se puede armonizar",
  `1` = "ISCED I – menos que secundaria baja",
  `2` = "ISCED II – secundaria baja",
  `3` = "ISCED IIIb – secundaria alta (ramo inferior)",
  `4` = "ISCED IIIa – secundaria alta (ramo superior)",
  `5` = "ISCED IV – formación profesional avanzada",
  `6` = "ISCED V1 – terciaria baja (grado)",
  `7` = "ISCED V2 – terciaria alta (máster o superior)",
  `55` = "Otro",
  `77` = NA_character_,
  `88` = NA_character_,
  `99` = NA_character_
)

# Frecuencia de uso de Internet (netusoft)
netusoft_map <- c(
  `1` = "Nunca",
  `2` = "Ocasionalmente",
  `3` = "Varias veces por semana",
  `4` = "La mayoría de los días",
  `5` = "Todos los días",
  `7` = NA_character_,
  `8` = NA_character_,
  `9` = NA_character_
)

# Actividad principal de los últimos 7 días (mnactic)
mnactic_map <- c(
  `1` = "Trabajo remunerado",
  `2` = "Educación",
  `3` = "Desempleado, buscando trabajo",
  `4` = "Desempleado, sin buscar trabajo",
  `5` = "Enfermo o discapacitado permanente",
  `6` = "Jubilado",
  `7` = "Servicio comunitario o militar",
  `8` = "Tareas del hogar / cuidado de otros",
  `9` = "Otra situación",
  `66` = NA_character_,
  `77` = NA_character_,
  `88` = NA_character_,
  `99` = NA_character_
)

# Sentimiento respecto a los ingresos del hogar (hincfel)
hincfel_map <- c(
  `1` = "Vive cómodamente con sus ingresos",
  `2` = "Se las arregla",
  `3` = "Tiene dificultades",
  `4` = "Tiene muchas dificultades",
  `7` = NA_character_,
  `8` = NA_character_,
  `9` = NA_character_
)

# Décil de ingresos netos del hogar (hinctnta)
hinctnta_map <- c(
  `1`  = "1er décil",
  `2`  = "2º décil",
  `3`  = "3er décil",
  `4`  = "4º décil",
  `5`  = "5º décil",
  `6`  = "6º décil",
  `7`  = "7º décil",
  `8`  = "8º décil",
  `9`  = "9º décil",
  `10` = "10º décil",
  `77` = NA_character_,
  `88` = NA_character_,
  `99` = NA_character_
)

# Tipo de dispositivo (device)
device_map <- c(
  `1` = "Teléfono móvil",
  `2` = "Ordenador personal",
  `3` = "Tableta",
  `4` = "Otro",
  `9` = NA_character_
)

# Variable sobre finalización en tiempo previsto (fdwrkinc)
fdwrkinc_map <- c(`1` = "Sí", `2` = "No", `9` = NA_character_)

## Función de recodificación de preguntas del cuestionario ---------------------
# Las variables que empiezan por `w4q` contienen las respuestas a las
# preguntas del cuestionario. Según el codebook, algunas escalas van de
# 0 a 10 y utilizan el código 99 como valor perdido; otras escalas van de
# 1 a 4/5 y utilizan el código 9 como valor perdido. También hay algunos
# códigos especiales como 66, 77 y 88 para "No aplicable", "Rechazo" o
# "No sabe". Esta función aplica reglas genéricas basadas en el valor
# máximo observado en la columna:
#  * Si la escala contiene el valor 10, considera 99 como valor perdido.
#  * En caso contrario, considera 9 como valor perdido.
#  * En todos los casos se convierten los códigos 66, 77, 88, 99 en NA.
clean_w4q <- function(x) {
  vals <- suppressWarnings(as.numeric(x))
  # Tratar códigos de ausencia generales
  vals[vals %in% c(66, 77, 88, 99)] <- NA
  # Si existe la categoría 10, el código de NA es 99
  if (any(vals == 10, na.rm = TRUE)) {
    vals[vals == 99] <- NA
  } else {
    vals[vals == 9] <- NA
  }
  return(vals)
}

## Aplicar recodificaciones ----------------------------------------------------
cron_df <- cron_df %>%
  # Recodificar país a factor con nombres completos
  mutate(
    cntry = recode(cntry, !!!country_map),
    cntry = as.factor(cntry)
  ) %>%
  # Recodificar género
  mutate(
    gndr = recode(as.character(gndr), !!!gndr_map),
    gndr = as.factor(gndr)
  ) %>%
  # Recodificar modo de entrevista
  mutate(
    mode = recode(as.character(mode), !!!mode_map),
    mode = as.factor(mode)
  ) %>%
  # Recodificar nivel educativo ISCED
  mutate(
    eisced = recode(as.character(eisced), !!!eisced_map),
    eisced = as.factor(eisced)
  ) %>%
  # Convertir años de educación en numérico y tratar códigos de falta
  mutate(
    eduyrs = as.numeric(eduyrs),
    eduyrs = ifelse(eduyrs %in% c(77, 88, 99), NA, eduyrs)
  ) %>%
  # Recodificar edad y reemplazar 999 por NA
  mutate(
    agea = as.numeric(agea),
    agea = ifelse(agea == 999, NA, agea)
  ) %>%
  # Recodificar netusoft
  mutate(
    netusoft = recode(as.character(netusoft), !!!netusoft_map),
    netusoft = as.factor(netusoft)
  ) %>%
  # Recodificar actividad principal
  mutate(
    mnactic = recode(as.character(mnactic), !!!mnactic_map),
    mnactic = as.factor(mnactic)
  ) %>%
  # Recodificar sentimiento de ingresos
  mutate(
    hincfel = recode(as.character(hincfel), !!!hincfel_map),
    hincfel = as.factor(hincfel)
  ) %>%
  # Recodificar decil de ingresos
  mutate(
    hinctnta = recode(as.character(hinctnta), !!!hinctnta_map),
    hinctnta = as.factor(hinctnta)
  ) %>%
  # Recodificar tipo de dispositivo
  mutate(
    device = recode(as.character(device), !!!device_map),
    device = as.factor(device)
  ) %>%
  # Recodificar finalización en tiempo previsto
  mutate(
    fdwrkinc = recode(as.character(fdwrkinc), !!!fdwrkinc_map),
    fdwrkinc = as.factor(fdwrkinc)
  ) %>%
  # Recodificar idioma de la encuesta (survlng): códigos 777/888/999 a NA
  mutate(
    survlng = ifelse(survlng %in% c(777, 888, 999), NA, survlng),
    survlng = as.factor(survlng)
  )

# Aplicar la función de limpieza a todas las preguntas w4q*
w4q_cols <- grep("^w4q", names(cron_df), value = TRUE)
cron_df <- cron_df %>%
  mutate(across(all_of(w4q_cols), clean_w4q))

## Limpieza adicional de otras variables numéricas -----------------------------
# La variable intdur recoge la duración total de la entrevista en segundos.
# Aunque los valores parecen razonables, convertimos cualquier valor 0 en NA.
cron_df <- cron_df %>%
  mutate(intdur = as.numeric(intdur),
         intdur = ifelse(intdur == 0, NA, intdur))

## Exportar datos depurados (opcional) ----------------------------------------
# Si deseas guardar la versión limpia del conjunto de datos, descomenta
# la siguiente línea. El archivo se guardará en el mismo directorio.
write_csv(cron_df, "CRON2W4e01_clean.csv")
