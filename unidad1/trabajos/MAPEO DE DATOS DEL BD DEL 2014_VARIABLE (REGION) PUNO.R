# =============================================================================
# ANÁLISIS ESPACIAL CORREGIDO: MAPA DE PUNO POR REGIONES NATURALES
# Encuesta Nacional Agropecuaria 2014 
# =============================================================================
#La Variable que tome de la data set es "REGION" teniendo como 3.... 1==Costa 2== sierra 3=== selva
# PASO 1: INSTALAR PAQUETES (solo la primera vez)
# install.packages(c("haven", "sf", "ggplot2", "dplyr", "leaflet", "viridis", "rnaturalearth"))

# PASO 2: CARGAR LIBRERÍAS NECESARIAS
library(haven)         # Para leer archivos SPSS (.sav) y jalarlo directamente en mi caso de esta fuente: C:\Users\HP\Documents\ESTADISTICA ESPACIAL
library(sf)            # Para datos espaciales que es necesario
library(ggplot2)       # Para gráficos de mejor visualizacion 
library(dplyr)         # Para manipular datos fácilmente
library(leaflet)       # Para mapas interactivos
library(viridis)       # Para colores profesionales
library(rnaturalearth) # Para mapas base del peru 


# PASO 3: CARGAR DATOS DESDE ARCHIVO SPSS
datos_completos <- read_sav("JUNTADO_2014_02_17.sav")

print(paste("Datos cargados:", nrow(datos_completos), "registros total"))
print(paste("Variables disponibles:", ncol(datos_completos)))

# PASO 4: EXPLORAR LA ESTRUCTURA DE DATOS

# Verificar nombres de columnas importantes (EXPLORAR la estructura de datos)
nombres_importantes <- names(datos_completos)[1:20] # muestra los 20 primeros nombres de columna de la DB
print("Primeras 20 variables:")
print(nombres_importantes)

# PASO 5: FILTRAR SOLO DATOS DE PUNO que se encuentra con el codigo de CCDD=21 en la base de datos

datos_puno <- datos_completos %>%
  filter(CCDD == "21")  # 21 es el código de Puno en el spss por eso se usa el codigo correspondiente 

print(paste("Registros de Puno:", nrow(datos_puno))) #imprimimos la lista o los registros encontrados

# Verificar que tenemos las 13 provincias
provincias_puno <- datos_puno %>% # solo las 13 provincias de puno 
  distinct(NOMBREPV) %>% 
  arrange(NOMBREPV)

print("Las 13 provincias encontradas en Puno:")
print(provincias_puno$NOMBREPV)
print(paste("Total provincias:", nrow(provincias_puno)))

# PASO 6: EXPLORAR LA VARIABLE REGION DE LA BASE DE DATOS 
# Ver qué valores tiene la variable REGION
valores_region <- datos_puno %>%
  count(REGION, sort = TRUE) # cuenta cuantos registros por valor de region existe.

print("Valores de REGION en Puno:")
print(valores_region)

# Crear etiquetas claras para las regiones
datos_puno <- datos_puno %>%
  mutate(
    region_nombre = case_when(
      REGION == 1 ~ "Costa",
      REGION == 2 ~ "Sierra", 
      REGION == 3 ~ "Selva",
      TRUE ~ "No definido"
    )
  ) #el case_when creara una nueva columna region_nombre con sus respctivas etiquetas y aplica en orden


# PASO 7: PROCESAR DATOS POR PROVINCIA

# Para cada provincia, determinar la región predominante
datos_por_provincia <- datos_puno %>%
  filter(!is.na(REGION)) %>%  # esta linea se encarga de excluir registros sin región 
  group_by(NOMBREPV) %>% # agrupa por provincia 
  count(region_nombre) %>%
  slice_max(n, n = 1) %>%  # Tomar la región más frecuente
  ungroup() %>%
  select(provincia = NOMBREPV, region_predominante = region_nombre, casos = n) #esto renombra las columnas y produce datos provincia
# el print para poder ver que region domina en esa bd 
print("Región predominante por provincia:")
print(datos_por_provincia)

# PASO 8: COORDENADAS DE LAS 13 PROVINCIAS DE PUNO

# Coordenadas de todas las 13 provincias de la region de puno, aqui se crea manualmente un data frame con una latidu y longitud
coordenadas_provincias <- data.frame(
  provincia = c("AZANGARO", "CARABAYA", "CHUCUITO", "EL COLLAO", "HUANCANE",
                "LAMPA", "MELGAR", "MOHO", "PUNO", "SAN ANTONIO DE PUTINA",
                "SAN ROMAN", "SANDIA", "YUNGUYO"),
  latitud = c(-14.3081, -13.7500, -16.1500, -16.7000, -15.2000,
              -15.3500, -14.6300, -15.3900, -15.8402, -14.0500,
              -15.6500, -13.3000, -16.2500),
  longitud = c(-70.1942, -70.4000, -69.8900, -69.4500, -69.7600,
               -70.3700, -70.9200, -69.4800, -70.0199, -69.8700,
               -70.1300, -69.4000, -69.0900)
)
# hacemos un print para que si todo esta correcto nos de el mensaje
print("Coordenadas para las 13 provincias creadas")

# PASO 9: UNIR DATOS CON COORDENADAS

# Unir los datos procesados con las coordenadas
mapa_datos <- coordenadas_provincias %>%
  left_join(datos_por_provincia, by = "provincia") # une los resultado por provincia 

# Verificar si hay provincias sin datos para poderlo filtrar
provincias_sin_datos <- mapa_datos %>%
  filter(is.na(region_predominante))

if(nrow(provincias_sin_datos) > 0) {
  print("Provincias sin datos:")
  print(provincias_sin_datos$provincia)
  
  # Asignar "Sierra" por defecto (ya que Puno es principalmente una region de origen andino)
  mapa_datos <- mapa_datos %>%
    mutate(
      region_predominante = ifelse(is.na(region_predominante), "Sierra", region_predominante),
      casos = ifelse(is.na(casos), 0, casos)
    )
}

print(mapa_datos)

# PASO 10: CONVERTIR A DATOS ESPACIALES
# Convertir a objeto espacial (sf), crea una columna geometry tipo point a partir de las columnas latitud y longitud
mapa_sf <- st_as_sf(mapa_datos, 
                    coords = c("longitud", "latitud"), 
                    crs = 4326)  # Sistema de coordenadas mundial en grads decimales

print("Objeto espacial creado")

# PASO 11: CREAR MAPA ESTÁTICO CON LAS 3 REGIONES

# Obtener mapa base de Perú para contexto, dibuja el poligono de peru y coloca los puntos de provincias definidas, lo centra y recorta el area de puno
peru <- ne_countries(scale = "medium", returnclass = "sf") %>%
  filter(name == "Peru")

# Creamos el mapa para la visualizacion usando el ggplot
mapa_estatico <- ggplot() +
  # Mapa base de Perú (en gris claro)
  geom_sf(data = peru, fill = "lightgray", color = "white", size = 0.5) +
  
  # Puntos de las provincias coloreados por región
  geom_sf(data = mapa_sf, aes(color = region_predominante), size = 4) +
  
  # Colores personalizados para las regiones....
  scale_color_manual(
    values = c("Costa" = "#FFD700", "Sierra" = "#8B4513", "Selva" = "#228B22"),
    name = "Región Natural"
  ) +
  
  # Centrar el mapa en Puno
  coord_sf(xlim = c(-71.5, -68.5), ylim = c(-17.5, -13)) +
  
  # Estilo del mapa que va tener y el color
  theme_void() +
  theme(
    plot.title = element_text(size = 16, hjust = 0.5, face = "bold"),
    legend.position = "right",
    panel.background = element_rect(fill = "lightblue", color = NA)
  ) +
  
  # Títulos y etiquetas para distinguirlo y poder interpretarlo 
  labs(
    title = "Regiones Naturales en las Provincias de Puno",
    subtitle = "Encuesta Nacional Agropecuaria 2014 (13 Provincias)",
    caption = "Fuente: INEI - Elaboración propia"
  )

# Mostrar el mapa 
print(mapa_estatico)

# PASO 12: CREAR MAPA INTERACTIVO CON LAS 13 REGIONES 

# Definir colores para el mapa interactivo , crea un mapa web interactivo con marcadores  y una leyenda 
colores_interactivo <- c("Costa" = "#FFD700", "Sierra" = "#8B4513", "Selva" = "#228B22")

# Creamos paleta de colores para la facil identificacion
pal <- colorFactor(
  palette = colores_interactivo,
  domain = mapa_datos$region_predominante
)

# Creamos el mapa interactivo
mapa_interactivo <- leaflet(mapa_datos) %>%
  # Mapa base del peru
  addTiles() %>%
  
  # Centrar especificamente en la region de puno
  setView(lng = -70.0, lat = -15.0, zoom = 8) %>%
  
  # Añadimos marcadores el lng y la lat para cada 
  addCircleMarkers(
    lng = ~longitud,
    lat = ~latitud,
    color = ~pal(region_predominante),
    radius = 8,
    fillOpacity = 0.8,
    stroke = TRUE,
    weight = 2,
    popup = ~paste(
      "<b>Provincia:</b>", provincia, "<br>",
      "<b>Región:</b>", region_predominante, "<br>",
      "<b>Casos:</b>", casos
    )
  ) %>%
  
  # Añadir leyenda el titulo y las pocisiones que se encuentran cada una de ellas
  addLegend(
    pal = pal,
    values = ~region_predominante,
    title = "Región Natural",
    position = "bottomright"
  )

# Mostrar mapa interactivo
mapa_interactivo

# PASO 13: ANÁLISIS Y RESUMEN DE LAS 3 REGIONES
# Contar provincias por región como esta en el data set
resumen_regiones <- mapa_datos %>%
  count(region_predominante) %>%
  mutate(porcentaje = round(n/sum(n)*100, 1))

print("Distribución de provincias por región natural:")

# Agregamos un script que pueda interpretar
region_mas_comun <- resumen_regiones %>% 
  slice_max(n, n = 1) %>% 
  pull(region_predominante)

print(paste("La región", region_mas_comun, "es predominante en Puno"))

# Análisis específico de cada región ponemos una condicional if para los dos predecesores de la Variable Principal Region
if("Selva" %in% mapa_datos$region_predominante) {
  provincias_selva <- mapa_datos %>% 
    filter(region_predominante == "Selva") %>% 
    pull(provincia)
  print(paste("Provincias de Selva:", paste(provincias_selva, collapse = ", ")))
}

if("Sierra" %in% mapa_datos$region_predominante) {
  provincias_sierra <- mapa_datos %>% 
    filter(region_predominante == "Sierra") %>% 
    pull(provincia)
  print(paste("Provincias de Sierra:", paste(provincias_sierra, collapse = ", ")))
}

print("Esto refleja la diversidad geográfica de Puno: principalmente andino con algunas zonas amazónicas")

# PASO 14: GUARDAR RESULTADOSprint("Guardando resultados...")
# Guardar mapa estático
ggsave("mapa_puno_regiones.png", plot = mapa_estatico, 
       width = 12, height = 8, dpi = 300)

# Guardar mapa interactivo
htmlwidgets::saveWidget(mapa_interactivo, "mapa_puno_interactivo.html")

# Guardar datos procesados
write.csv(mapa_datos, "datos_puno_regiones.csv", row.names = FALSE)

