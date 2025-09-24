# ANÁLISIS GAUSSIANO ESPACIAL - REGIÓN PUNO
# Variable: Superficie sembrada (P117_SUP_ha)

library(haven)
library(dplyr)
library(sf)
library(gstat)
library(ggplot2)
library(viridis)
library(leaflet)
library(RColorBrewer)


# =============================================================================
# 1. CARGA Y PREPARACIÓN DE DATOS
# =============================================================================

# Cargar datos
caratula <- read_sav("CARATULA.sav")
cap100a_04 <- read_sav("01_CAP100A_04.sav")

# Filtrar solo Puno y unir datos
puno_data <- cap100a_04 %>%
  filter(NOMBREDD == "PUNO") %>%
  left_join(
    caratula %>% 
      filter(NOMBREDD == "PUNO") %>%
      select(ANIO, CCDD, CCPP, CCDI, NSEGM, ID_PROD, UA, LATITUD, LONGITUD),
    by = c("ANIO", "CCDD", "CCPP", "CCDI", "NSEGM", "ID_PROD", "UA")
  ) %>%
  filter(
    !is.na(P117_SUP_ha),
    !is.na(LATITUD),
    !is.na(LONGITUD),
    P117_SUP_ha > 0,
    P117_SUP_ha < 100  # Filtrar outliers extremos
  )

cat("Datos válidos en Puno:", nrow(puno_data), "\n")

# =============================================================================
# 2. ANÁLISIS EXPLORATORIO
# =============================================================================

# Estadísticas descriptivas
summary(puno_data$P117_SUP_ha)

# Transformación logarítmica para normalidad
puno_data$log_superficie <- log(puno_data$P117_SUP_ha + 0.01)

# Convertir a objeto espacial
puno_sf <- st_as_sf(puno_data, 
                    coords = c("LONGITUD", "LATITUD"), 
                    crs = 4326)


# =============================================================================
# 3. VISUALIZACIÓN ESPACIAL
# =============================================================================

puno_leaflet <- st_transform(puno_sf, 4326)

puno_leaflet$log_superficie <- log10(puno_leaflet$P117_SUP_ha + 0.01)

pal <- colorNumeric(
  palette = "plasma", 
  domain = puno_leaflet$log_superficie,
  na.color = "transparent"
)

# Crear etiqueta
labels <- sprintf(
  "<strong>Superficie Sembrada:</strong><br/>%g hectáreas<br/><strong>Coordenadas:</strong><br/>%s",
  puno_leaflet$P117_SUP_ha,
  paste("Lat:", round(st_coordinates(puno_leaflet)[,2], 4), 
        "Lon:", round(st_coordinates(puno_leaflet)[,1], 4))
) %>% lapply(htmltools::HTML)

# Crear mapa
mapa_leaflet <- leaflet(puno_leaflet) %>%
  
  addTiles() %>%
  
  addCircleMarkers(
    radius = ~sqrt(P117_SUP_ha) * 2,
    color = ~pal(log_superficie),
    stroke = FALSE,
    fillOpacity = 0.7,
    popup = labels,
    label = ~paste("Superficie:", P117_SUP_ha, "ha"),
    labelOptions = labelOptions(
      style = list("font-weight" = "normal", padding = "3px 8px"),
      textsize = "12px",
      direction = "auto"
    )
  ) %>%
  
  # Añadir leyenda
  addLegend(
    pal = pal,
    values = ~log_superficie,
    opacity = 0.7,
    title = "Superficie Sembrada<br/>(hectáreas)",
    position = "bottomright",
    labFormat = labelFormat(
      transform = function(x) round(10^x, 2)  # Convertir de log a escala original
    )
  ) %>%
  
  # Configurar vista inicial centrada en Puno
  setView(lng = -70.0, lat = -15.5, zoom = 8) %>%
  
  addLayersControl(
    baseGroups = c("OpenStreetMap", "CartoDB", "Satellite"),
    options = layersControlOptions(collapsed = FALSE)
  )

mapa_leaflet

# =============================================================================
# 4. ANÁLISIS DE CORRELACIÓN ESPACIAL
# =============================================================================

# Convertir coordenadas a UTM para medidas en metros
puno_utm <- st_transform(puno_sf, crs = 32719)  
coords <- st_coordinates(puno_utm)

# Crear objeto para gstat
puno_sp <- data.frame(
  x = coords[,1],
  y = coords[,2],
  superficie = puno_data$P117_SUP_ha,
  log_sup = puno_data$log_superficie
)


# =============================================================================
# 5. VARIOGRAMA EMPÍRICO
# =============================================================================

# Calcular variograma empírico (log-transformado)
vario_emp <- variogram(log_sup ~ 1, 
                       locations = ~ x + y, 
                       data = puno_sp,
                       cutoff = 50000,  # 50 km
                       width = 5000)    # bins de 5 km

# Visualizar variograma
plot(vario_emp, main = "Variograma Empírico - Log(Superficie)")

# =============================================================================
# 6. AJUSTE DE MODELO GAUSSIANO
# =============================================================================

# Ajustar modelo de variograma (exponencial, gaussiano, esférico)
modelos <- list(
  exp = vgm(psill = 1, model = "Exp", range = 20000, nugget = 0.1),
  gau = vgm(psill = 1, model = "Gau", range = 20000, nugget = 0.1),
  sph = vgm(psill = 1, model = "Sph", range = 20000, nugget = 0.1)
)

# Ajustar automáticamente
vario_fit <- fit.variogram(vario_emp, modelos$gau)
print(vario_fit)

# Gráfico de ajuste
plot(vario_emp, vario_fit, main = "Ajuste del Variograma Gaussiano")

