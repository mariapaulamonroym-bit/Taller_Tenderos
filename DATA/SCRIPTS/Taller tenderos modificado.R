# ============================================================
# Taller 2 - Penetración de internet en tenderos de barrio
# Fuente: Encuesta a Tenderos, Universidad del Rosario
# ============================================================

library(dplyr)   # manipulación de datos (group_by, summarise, mutate...)
library(haven)   # leer archivos .dta de Stata y manejar variables labelled
library(tidyr)   # pivotar datos (pivot_longer / pivot_wider)
library(scales)  # formatear números como porcentaje (percent())

tenderos <- read_dta("https://raw.githubusercontent.com/mariapaulamonroym-bit/Taller_Tenderos/main/DATA/RAW/TenderosFU03_Publica.dta")
# ------------------------------------------------------------
# Tarea 1: penetración de internet por CIUDAD
# ------------------------------------------------------------
# Objetivo: pasar de la base a nivel de TIENDA a una base a nivel de CIUDAD,
# calculando el % de tenderos que usan internet en cada ciudad.

penetracion_internet <- tenderos %>%
  mutate(
    uso_internet     = as_factor(uso_internet),          # convierte la variable labelled a factor con etiquetas "Sí"/"No"
    uso_internet_num = if_else(uso_internet == "Sí", 1, 0) # la vuelve numérica (1 = usa internet, 0 = no usa)
  ) %>%
  group_by(divipola = Munic_Dept, municipio = Municipio) %>%  # agrupa las tiendas por ciudad (código DIVIPOLA)
  summarise(
    n_tiendas = n(),                                     # cuántas tiendas hay en esa ciudad
    internet  = mean(uso_internet_num, na.rm = TRUE),     # promedio de una dummy = proporción de tiendas con internet
    .groups = "drop"
  )


# ------------------------------------------------------------
# Tarea 2: penetración de internet por SECTOR ECONÓMICO
# ------------------------------------------------------------
# Las variables actG1...actG11 son dummies de actividad económica y NO son
# mutuamente excluyentes (una tienda puede tener varias actividades a la vez),
# por eso no se pueden agrupar en una sola variable categórica.
# Solución: pasar la base a formato largo, para que cada tienda aparezca
# una vez por cada actividad que ejerce.

# Diccionario para reemplazar los códigos actG1, actG2... por el nombre real de la actividad
actividades <- c(actG1="Tienda", actG2="Comida preparada", actG3="Peluqueria y belleza",
                 actG4="Ropa", actG5="Otras variedades", actG6="Papelería y comunicaciones",
                 actG7="Vida nocturna", actG8="Productos bajo inventario", actG9="Salud",
                 actG10="Servicios", actG11="Ferretería y afines")

internet_por_actividad <- tenderos %>%
  mutate(uso_internet_num = if_else(as_factor(uso_internet) == "Sí", 1, 0)) %>%
  pivot_longer(cols = actG1:actG11, names_to = "actG", values_to = "tiene_actividad") %>%
  # ↑ "melt": convierte las 11 columnas de actividad en 2 columnas (nombre de actividad + 0/1)
  filter(tiene_actividad == 1) %>%                       # se queda solo con las actividades que la tienda sí ejerce
  mutate(Actividad = recode(actG, !!!actividades)) %>%   # reemplaza el código (actG1) por el nombre (Tienda)
  group_by(actG, Actividad) %>%                          # agrupa por actividad económica
  summarise(
    internet = percent(mean(uso_internet_num, na.rm = TRUE), accuracy = 1),  # % de tiendas con internet en esa actividad
    .groups = "drop"
  )


# ------------------------------------------------------------
# Tarea 3: penetración de internet por CIUDAD y por SECTOR
# ------------------------------------------------------------
# Mismo procedimiento que la Tarea 2, pero agregando también la ciudad
# al group_by, para tener el detalle ciudad × actividad.

internet_por_actividad_ciudad <- tenderos %>%
  mutate(uso_internet_num = if_else(as_factor(uso_internet) == "Sí", 1, 0)) %>%
  pivot_longer(cols = actG1:actG11, names_to = "actG", values_to = "tiene_actividad") %>%
  filter(tiene_actividad == 1) %>%                       # se queda solo con las actividades marcadas
  mutate(Actividad = recode(actG, !!!actividades)) %>%
  group_by(Munic_Dept, Municipio, actG, Actividad) %>%   # agrupa por ciudad Y actividad al mismo tiempo
  summarise(
    internet = percent(mean(uso_internet_num, na.rm = TRUE), accuracy = 1),
    .groups = "drop"
  )


# ------------------------------------------------------------
# Tarea 4: población por ciudad (fuente: proyecciones DANE, censo 2018)
# ------------------------------------------------------------
# No fue posible descargar el archivo de TerriData, así que se buscaron
# los datos directamente en la web (proyecciones/estimaciones del DANE,
# consultadas a través de Wikipedia) para las 10 ciudades del ejercicio.

poblacion <- tibble(
  divipola = c(11001, 25754, 68001, 25307, 5088, 41001, 25899, 66001, 73001, 8001),
  municipio = c("Bogota", "Soacha", "Bucaramanga", "Girardot", "Bello",
                "Neiva", "Zipaquira", "Pereira", "Ibague", "Barranquilla"),
  pob = c(7732161, 715252, 600098, 109792, 544549,
          367781, 130537, 477068, 536439, 1275264)   # habitantes, proyecciones DANE
)


# ------------------------------------------------------------
# Tarea 5: base larga y base extensa (usa la Tarea 3 + población)
# ------------------------------------------------------------

# Base larga: una fila por combinación ciudad-actividad, con población de la ciudad
base_larga <- internet_por_actividad_ciudad %>%
  rename(divipola = Munic_Dept, municipio = Municipio) %>%
  left_join(select(poblacion, divipola, pob), by = "divipola")

# Base extensa: una fila por ciudad, con una columna internet_actGx por cada actividad
base_extensa <- base_larga %>%
  select(divipola, municipio, pob, actG, internet) %>%
  pivot_wider(names_from = actG, values_from = internet, names_prefix = "internet_")
# ↑ "cast": lo opuesto al pivot_longer, vuelve a poner cada actividad en su propia columna
