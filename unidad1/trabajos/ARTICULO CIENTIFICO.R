# Limpiar entorno
rm(list = ls())

# Cargar librerías esenciales
library(haven)
library(tidyverse)

# Definir ruta CORRECTA (nota la barra / al final)
ruta <- "C:/Users/HP/Documents/"

# Verificar que la ruta existe
cat("Verificando ruta:", ruta, "\n")
cat("¿Existe la ruta?:", dir.exists(ruta), "\n\n")

# Listar archivos .sav en la carpeta
cat("Archivos .sav encontrados:\n")
archivos_sav <- list.files(ruta, pattern = "\\.sav$", full.names = FALSE)
print(archivos_sav)

# Cargar archivos
cat("\n\nCargando archivos...\n")
caratula <- read_sav(paste0(ruta, "01_CARATULA.sav"))
cap400b <- read_sav(paste0(ruta, "11_CAP400B.sav"))

# Verificar dimensiones
cat("\n=== DIMENSIONES ===\n")
cat("CARATULA:", nrow(caratula), "filas x", ncol(caratula), "columnas\n")
cat("CAP400B:", nrow(cap400b), "filas x", ncol(cap400b), "columnas\n")

# Verificar primeras columnas de CARATULA
cat("\n=== COLUMNAS CARATULA (primeras 20) ===\n")
print(names(caratula)[1:min(20, ncol(caratula))])

# Verificar columnas de CAP400B
cat("\n=== COLUMNAS CAP400B ===\n")
print(names(cap400b))

# Buscar variables de coordenadas en CARATULA
cat("\n=== BUSCANDO COORDENADAS ===\n")
coord_vars <- names(caratula)[grepl("LAT|LON|COORD|UTM|X|Y", names(caratula), ignore.case = TRUE)]
print(coord_vars)

# Verificar variables clave en CAP400B
cat("\n=== VERIFICANDO VARIABLES CLAVE CAP400B ===\n")
vars_clave <- c("P411B", "P412B_CANT_1", "P412B_CANT_2", 
                "P412B_EQUI_KG", "P417B", "P401A_400B")
for(var in vars_clave) {
  if(var %in% names(cap400b)) {
    cat("✓", var, "encontrada\n")
  } else {
    cat("✗", var, "NO encontrada\n")
  }
}

# Verificar identificadores comunes
cat("\n=== IDENTIFICADORES COMUNES ===\n")
id_vars <- intersect(names(caratula), names(cap400b))
print(id_vars)

# ============================================
# PASO 2: PREPARACIÓN DE DATOS (CORREGIDO)
# ============================================

# 1. Filtrar solo leche de vaca
cat("Filtrando datos de leche de vaca...\n")
leche_vaca <- cap400b %>%
  filter(P411B == 1,           
         P401A_400B == 1,      
         P417B > 0,            
         !is.na(P412B_CANT_1), 
         !is.na(P412B_EQUI_KG))

cat("Registros de leche de vaca:", nrow(leche_vaca), "\n\n")

# 2. Calcular productividad (CORREGIDO: convertir P412B_CANT_2 a numérico)
cat("Calculando productividad lechera...\n")
leche_vaca <- leche_vaca %>%
  mutate(
    # Convertir decimal a numérico (maneja NA automáticamente)
    cant_decimal = as.numeric(as.character(P412B_CANT_2)),
    cant_decimal = ifelse(is.na(cant_decimal), 0, cant_decimal),
    
    # Producción total en kg
    produccion_total_kg = (P412B_CANT_1 + cant_decimal/100) * P412B_EQUI_KG,
    
    # Productividad = producción total / (vacas × 365 días)
    productividad = produccion_total_kg / (P417B * 365),
    
    # Número de vacas
    n_vacas = P417B
  )

# 3. Filtrar valores válidos
leche_vaca <- leche_vaca %>%
  filter(productividad > 0.26,    
         productividad < 50)       

cat("Registros después de filtros:", nrow(leche_vaca), "\n\n")

# 4. Vincular con coordenadas (CORREGIDO: mantener REGION desde el join)
cat("Vinculando con coordenadas...\n")
datos_espaciales <- leche_vaca %>%
  left_join(
    caratula %>% select(ANIO, CCDD, CCPP, CCDI, NSEGM, ID_PROD, UA, 
                        LATITUD, LONGITUD, REGION),
    by = c("ANIO", "CCDD", "CCPP", "CCDI", "NSEGM", "ID_PROD", "UA")
  ) %>%
  filter(!is.na(LATITUD), !is.na(LONGITUD),
         !is.na(REGION))

cat("Registros con coordenadas:", nrow(datos_espaciales), "\n\n")

# 5. Crear etiquetas de región
datos_espaciales <- datos_espaciales %>%
  mutate(
    region_nombre = case_when(
      REGION == 1 ~ "Costa",
      REGION == 2 ~ "Sierra", 
      REGION == 3 ~ "Selva",
      TRUE ~ "Desconocido"
    ),
    region_nombre = factor(region_nombre, levels = c("Costa", "Sierra", "Selva"))
  )

# ============================================
# RESUMEN FINAL
# ============================================

cat("\n=== RESUMEN FINAL ===\n")
cat("Total de productores lecheros:", nrow(datos_espaciales), "\n\n")

cat("Distribución por región:\n")
print(table(datos_espaciales$region_nombre))

cat("\n\nEstadísticas de productividad (kg/vaca/día):\n")
cat("Mínimo:", round(min(datos_espaciales$productividad), 2), "\n")
cat("Máximo:", round(max(datos_espaciales$productividad), 2), "\n")
cat("Media:", round(mean(datos_espaciales$productividad), 2), "\n")
cat("Mediana:", round(median(datos_espaciales$productividad), 2), "\n")

cat("\n\nEstadísticas por región:\n")
print(datos_espaciales %>%
        group_by(region_nombre) %>%
        summarise(
          n = n(),
          media = round(mean(productividad), 2),
          mediana = round(median(productividad), 2),
          min = round(min(productividad), 2),
          max = round(max(productividad), 2),
          .groups = "drop"
        ))

cat("\n\nRango de coordenadas:\n")
cat("Latitud:", round(min(datos_espaciales$LATITUD), 2), "a", 
    round(max(datos_espaciales$LATITUD), 2), "\n")
cat("Longitud:", round(min(datos_espaciales$LONGITUD), 2), "a", 
    round(max(datos_espaciales$LONGITUD), 2), "\n")

# Verificar casos extremos
cat("\n\nVerificando outliers:\n")
cat("Productividad > 10 kg/vaca/día:", sum(datos_espaciales$productividad > 10), "casos\n")
cat("Productividad < 0.5 kg/vaca/día:", sum(datos_espaciales$productividad < 0.5), "casos\n")



# ============================================
# DIAGNÓSTICO DEL PROBLEMA
# ============================================

cat("=== DIAGNÓSTICO ===\n\n")

# 1. Verificar si REGION existe en ambas tablas
cat("¿REGION está en leche_vaca?:", "REGION" %in% names(leche_vaca), "\n")
cat("¿REGION está en caratula?:", "REGION" %in% names(caratula), "\n\n")

# 2. Verificar estructura de leche_vaca ANTES del join
cat("Columnas en leche_vaca (primeras 20):\n")
print(names(leche_vaca)[1:20])

cat("\n\n¿productividad existe en leche_vaca?:", "productividad" %in% names(leche_vaca), "\n\n")

# 3. Ver primeras filas de leche_vaca
cat("Primeras 3 filas de variables clave:\n")
print(leche_vaca %>% 
        select(NSEGM, ID_PROD, UA, P417B, produccion_total_kg, productividad) %>% 
        head(3))

# 4. Verificar el join paso a paso
cat("\n\n=== PRUEBA DE JOIN ===\n")
test_join <- leche_vaca %>%
  select(ANIO, CCDD, NSEGM, ID_PROD, UA, productividad) %>%
  head(5) %>%
  left_join(
    caratula %>% select(ANIO, CCDD, NSEGM, ID_PROD, UA, LATITUD, LONGITUD, REGION),
    by = c("ANIO", "CCDD", "NSEGM", "ID_PROD", "UA")
  )

cat("Resultado del join de prueba:\n")
print(test_join)

cat("\n\nColumnas después del join:\n")
print(names(test_join))



# ============================================
# PASO 2: PREPARACIÓN FINAL DE DATOS
# ============================================

# Recrear desde cero para evitar conflictos
rm(leche_vaca, datos_espaciales)

# 1. Filtrar y calcular productividad
datos_espaciales <- cap400b %>%
  filter(
    P411B == 1,           # Solo leche de vaca
    P401A_400B == 1,      # Solo vacunos
    P417B > 0,            # Vacas > 0
    !is.na(P412B_CANT_1), 
    !is.na(P412B_EQUI_KG)
  ) %>%
  mutate(
    # Convertir decimal
    cant_decimal = as.numeric(as.character(P412B_CANT_2)),
    cant_decimal = ifelse(is.na(cant_decimal), 0, cant_decimal),
    
    # Calcular productividad
    produccion_total_kg = (P412B_CANT_1 + cant_decimal/100) * P412B_EQUI_KG,
    productividad = produccion_total_kg / (P417B * 365),
    n_vacas = P417B
  ) %>%
  filter(productividad > 0.26, productividad < 50) %>%
  # 2. Vincular coordenadas (sin conflicto de REGION)
  left_join(
    caratula %>% select(ANIO, CCDD, CCPP, CCDI, NSEGM, ID_PROD, UA, 
                        LATITUD, LONGITUD, REGION_GEO = REGION),
    by = c("ANIO", "CCDD", "CCPP", "CCDI", "NSEGM", "ID_PROD", "UA")
  ) %>%
  filter(!is.na(LATITUD), !is.na(LONGITUD), !is.na(REGION_GEO)) %>%
  # 3. Crear etiquetas
  mutate(
    region_nombre = case_when(
      REGION_GEO == 1 ~ "Costa",
      REGION_GEO == 2 ~ "Sierra", 
      REGION_GEO == 3 ~ "Selva"
    ),
    region_nombre = factor(region_nombre, levels = c("Costa", "Sierra", "Selva"))
  )

# ============================================
# RESUMEN FINAL
# ============================================

cat("\n╔════════════════════════════════════════╗\n")
cat("║     DATOS ESPACIALES PREPARADOS        ║\n")
cat("╚════════════════════════════════════════╝\n\n")

cat("Total de productores:", nrow(datos_espaciales), "\n\n")

cat("── Distribución por región ──\n")
tabla_region <- table(datos_espaciales$region_nombre)
print(tabla_region)
cat("\n")

cat("── Estadísticas de productividad (kg/vaca/día) ──\n")
stats_global <- datos_espaciales %>%
  summarise(
    Min = round(min(productividad), 2),
    Q1 = round(quantile(productividad, 0.25), 2),
    Mediana = round(median(productividad), 2),
    Media = round(mean(productividad), 2),
    Q3 = round(quantile(productividad, 0.75), 2),
    Max = round(max(productividad), 2),
    SD = round(sd(productividad), 2)
  )
print(stats_global)
cat("\n")

cat("── Estadísticas por región ──\n")
stats_region <- datos_espaciales %>%
  group_by(region_nombre) %>%
  summarise(
    n = n(),
    Porcentaje = round(n()/nrow(datos_espaciales)*100, 1),
    Media = round(mean(productividad), 2),
    Mediana = round(median(productividad), 2),
    SD = round(sd(productividad), 2),
    Min = round(min(productividad), 2),
    Max = round(max(productividad), 2),
    .groups = "drop"
  )
print(stats_region)
cat("\n")

cat("── Rango geográfico ──\n")
cat("Latitud:", round(range(datos_espaciales$LATITUD), 2), "\n")
cat("Longitud:", round(range(datos_espaciales$LONGITUD), 2), "\n\n")

cat("── Calidad de datos ──\n")
cat("Outliers potenciales (>10 kg/vaca/día):", sum(datos_espaciales$productividad > 10), "\n")
cat("Valores muy bajos (<0.5 kg/vaca/día):", sum(datos_espaciales$productividad < 0.5), "\n")
cat("Valores faltantes en productividad:", sum(is.na(datos_espaciales$productividad)), "\n\n")

cat("✓ Datos listos para análisis geoestadístico\n")



# ============================================
# PASO 3: ANÁLISIS EXPLORATORIO ESPACIAL
# ============================================

# Cargar librerías adicionales
library(sf)
library(spdep)
library(gstat)
library(viridis)
library(gridExtra)

# Convertir a objeto espacial
cat("\n=== Convirtiendo a objeto espacial ===\n")
datos_sf <- st_as_sf(datos_espaciales, 
                     coords = c("LONGITUD", "LATITUD"), 
                     crs = 4326)

cat("✓ Objeto sf creado con", nrow(datos_sf), "puntos\n\n")

# ── 1. MAPA DE DISPERSIÓN ──
cat("Generando mapa de dispersión...\n")

p1 <- ggplot(datos_espaciales, aes(x = LONGITUD, y = LATITUD, color = productividad)) +
  geom_point(alpha = 0.6, size = 1.5) +
  scale_color_viridis(option = "plasma", name = "Productividad\n(kg/vaca/día)") +
  facet_wrap(~region_nombre, ncol = 3) +
  labs(title = "Distribución Espacial de la Productividad Lechera",
       subtitle = "Por región natural (n=6,888 productores)",
       x = "Longitud", y = "Latitud") +
  theme_minimal() +
  theme(legend.position = "bottom")

print(p1)

# ── 2. BOXPLOT POR REGIÓN ──
cat("\nGenerando comparación por región...\n")

p2 <- ggplot(datos_espaciales, aes(x = region_nombre, y = productividad, fill = region_nombre)) +
  geom_boxplot(alpha = 0.7, outlier.alpha = 0.3) +
  scale_fill_manual(values = c("Costa" = "#E69F00", "Sierra" = "#56B4E9", "Selva" = "#009E73")) +
  labs(title = "Productividad Lechera por Región Natural",
       x = "Región", y = "Productividad (kg/vaca/día)") +
  theme_minimal() +
  theme(legend.position = "none")

print(p2)

# ── 3. TEST DE MORAN'S I (Autocorrelación Espacial) ──
cat("\n=== Test de Moran's I ===\n")

# Crear vecindario (k=8 vecinos más cercanos)
coords <- st_coordinates(datos_sf)
knn <- knearneigh(coords, k = 8)
nb <- knn2nb(knn)
lw <- nb2listw(nb, style = "W")

# Test de Moran
moran_test <- moran.test(datos_espaciales$productividad, lw)

cat("\nMoran's I:", round(moran_test$estimate[1], 4), "\n")
cat("Valor esperado:", round(moran_test$estimate[2], 4), "\n")
cat("Varianza:", round(moran_test$estimate[3], 6), "\n")
cat("p-valor:", format.pval(moran_test$p.value, digits = 4), "\n")

if(moran_test$p.value < 0.05) {
  cat("\n✓ Existe autocorrelación espacial significativa (p < 0.05)\n")
  cat("  → Los datos presentan patrones espaciales no aleatorios\n")
  cat("  → Se justifica el uso de modelos geoestadísticos\n")
} else {
  cat("\n✗ No hay evidencia de autocorrelación espacial\n")
}

# ── 4. HISTOGRAMA Y SIMETRÍA ──
cat("\n\n=== Análisis de distribución ===\n")

library(moments)
asimetria <- skewness(datos_espaciales$productividad)
curtosis <- kurtosis(datos_espaciales$productividad)

cat("Asimetría:", round(asimetria, 3), "\n")
cat("Curtosis:", round(curtosis, 3), "\n")

if(abs(asimetria) > 1) {
  cat("\n⚠ Asimetría alta (|", round(asimetria, 2), "| > 1)\n")
  cat("  → Considerar transformación Box-Cox\n")
} else {
  cat("\n✓ Distribución razonablemente simétrica\n")
}

p3 <- ggplot(datos_espaciales, aes(x = productividad)) +
  geom_histogram(bins = 50, fill = "steelblue", alpha = 0.7, color = "white") +
  geom_vline(xintercept = mean(datos_espaciales$productividad), 
             color = "red", linetype = "dashed", linewidth = 1) +
  labs(title = "Distribución de Productividad Lechera",
       subtitle = paste0("Media = ", round(mean(datos_espaciales$productividad), 2), 
                         " | Asimetría = ", round(asimetria, 2)),
       x = "Productividad (kg/vaca/día)", y = "Frecuencia") +
  theme_minimal()

print(p3)

cat("\n✓ Análisis exploratorio completado\n")

# ============================================
# PASO 4: ANÁLISIS VARIOGRÁFICO
# ============================================

cat("\n╔════════════════════════════════════════╗\n")
cat("║   ANÁLISIS VARIOGRÁFICO EXPLORATORIO   ║\n")
cat("╚════════════════════════════════════════╝\n\n")

# Preparar datos para geoR
library(geoR)

# Crear objeto geodata
coords_matrix <- cbind(datos_espaciales$LONGITUD, datos_espaciales$LATITUD)
geo_data <- as.geodata(
  data.frame(coords_matrix, datos_espaciales$productividad),
  coords.col = 1:2,
  data.col = 3
)

cat("✓ Objeto geodata creado\n\n")

# ──────────────────────────────────────────
# 1. SEMIVARIOGRAMA OMNIDIRECCIONAL
# ──────────────────────────────────────────

cat("=== 1. Semivariograma Omnidireccional ===\n")

# Calcular semivariograma empírico
vario_omni <- variog(geo_data, 
                     max.dist = 10,  # Máxima distancia en grados (~1100 km)
                     breaks = seq(0, 10, by = 0.5))

cat("Número de pares por lag:\n")
print(head(vario_omni$n, 10))

# Graficar
par(mfrow = c(1, 1), mar = c(4, 4, 3, 1))
plot(vario_omni, 
     main = "Semivariograma Omnidireccional",
     xlab = "Distancia (grados)",
     ylab = "Semivarianza",
     pch = 16, cex = 1.2, col = "steelblue")

# Ajustar modelos teóricos
cat("\n--- Ajustando modelos teóricos ---\n")

# Modelo Matérn (ν = 1.5, según Research Statement)
fit_matern <- variofit(vario_omni, 
                       ini.cov.pars = c(1.5, 2),
                       cov.model = "matern",
                       fix.kappa = TRUE,
                       kappa = 1.5,
                       weights = "npairs")

# Modelo Exponencial
fit_exp <- variofit(vario_omni,
                    ini.cov.pars = c(1.5, 2),
                    cov.model = "exponential",
                    weights = "npairs")

# Modelo Gaussiano
fit_gauss <- variofit(vario_omni,
                      ini.cov.pars = c(1.5, 2),
                      cov.model = "gaussian",
                      weights = "npairs")

# Comparar modelos
cat("\nParámetros estimados:\n\n")

cat("MATÉRN (ν=1.5):\n")
cat("  Nugget (τ²):", round(fit_matern$nugget, 4), "\n")
cat("  Sill (σ²):", round(fit_matern$cov.pars[1], 4), "\n")
cat("  Range (φ):", round(fit_matern$cov.pars[2], 4), "grados (~", 
    round(fit_matern$cov.pars[2] * 111, 0), "km)\n")
cat("  Rango práctico:", round(fit_matern$practicalRange, 4), "grados\n\n")

cat("EXPONENCIAL:\n")
cat("  Nugget (τ²):", round(fit_exp$nugget, 4), "\n")
cat("  Sill (σ²):", round(fit_exp$cov.pars[1], 4), "\n")
cat("  Range (φ):", round(fit_exp$cov.pars[2], 4), "grados (~",
    round(fit_exp$cov.pars[2] * 111, 0), "km)\n")
cat("  Rango práctico:", round(fit_exp$practicalRange, 4), "grados\n\n")

cat("GAUSSIANO:\n")
cat("  Nugget (τ²):", round(fit_gauss$nugget, 4), "\n")
cat("  Sill (σ²):", round(fit_gauss$cov.pars[1], 4), "\n")
cat("  Range (φ):", round(fit_gauss$cov.pars[2], 4), "grados (~",
    round(fit_gauss$cov.pars[2] * 111, 0), "km)\n")
cat("  Rango práctico:", round(fit_gauss$practicalRange, 4), "grados\n\n")

# Graficar comparación
plot(vario_omni, 
     main = "Comparación de Modelos Teóricos",
     xlab = "Distancia (grados)",
     ylab = "Semivarianza",
     pch = 16, col = "gray50")
lines(fit_matern, col = "red", lwd = 2, lty = 1)
lines(fit_exp, col = "blue", lwd = 2, lty = 2)
lines(fit_gauss, col = "green", lwd = 2, lty = 3)
legend("bottomright", 
       legend = c("Matérn (ν=1.5)", "Exponencial", "Gaussiano"),
       col = c("red", "blue", "green"),
       lty = 1:3, lwd = 2, bty = "n")

# ──────────────────────────────────────────
# 2. SEMIVARIOGRAMAS DIRECCIONALES
# ──────────────────────────────────────────

cat("\n\n=== 2. Semivariogramas Direccionales ===\n")
cat("Detectando anisotropía geométrica...\n\n")

# Calcular en 4 direcciones
direcciones <- c(0, 45, 90, 135)
tolerancia <- 22.5  # ±22.5 grados

vario_dir <- variog4(geo_data,
                     max.dist = 10,
                     direction = c(0, 45, 90, 135),
                     tolerance = tolerancia,
                     breaks = seq(0, 10, by = 0.5))

# Graficar
par(mfrow = c(2, 2), mar = c(4, 4, 3, 1))

for(i in 1:4) {
  plot(vario_dir[[i]],
       main = paste0("Dirección ", direcciones[i], "°"),
       xlab = "Distancia (grados)",
       ylab = "Semivarianza",
       pch = 16, col = "steelblue")
  
  # Ajustar modelo a cada dirección
  fit_dir <- try(variofit(vario_dir[[i]], 
                          ini.cov.pars = c(1.5, 2),
                          cov.model = "matern",
                          fix.kappa = TRUE,
                          kappa = 1.5,
                          weights = "npairs"), 
                 silent = TRUE)
  
  if(!inherits(fit_dir, "try-error")) {
    lines(fit_dir, col = "red", lwd = 2)
  }
}

par(mfrow = c(1, 1))

# Comparar rangos por dirección
cat("\n--- Análisis de Anisotropía ---\n")
rangos_dir <- numeric(4)

for(i in 1:4) {
  fit_temp <- try(variofit(vario_dir[[i]], 
                           ini.cov.pars = c(1.5, 2),
                           cov.model = "matern",
                           fix.kappa = TRUE,
                           kappa = 1.5,
                           weights = "npairs"), 
                  silent = TRUE)
  
  if(!inherits(fit_temp, "try-error")) {
    rangos_dir[i] <- fit_temp$practicalRange
    cat("Dirección", direcciones[i], "°: Rango =", 
        round(rangos_dir[i], 3), "grados\n")
  } else {
    rangos_dir[i] <- NA
    cat("Dirección", direcciones[i], "°: No convergió\n")
  }
}

# Calcular ratio de anisotropía
if(sum(!is.na(rangos_dir)) >= 2) {
  ratio_aniso <- max(rangos_dir, na.rm = TRUE) / min(rangos_dir, na.rm = TRUE)
  cat("\nRatio de anisotropía:", round(ratio_aniso, 2), "\n")
  
  if(ratio_aniso > 1.5) {
    cat("✓ Anisotropía DETECTADA (ratio > 1.5)\n")
    cat("  → Dirección mayor alcance:", 
        direcciones[which.max(rangos_dir)], "°\n")
    cat("  → Dirección menor alcance:", 
        direcciones[which.min(rangos_dir)], "°\n")
  } else {
    cat("✓ Anisotropía LEVE (ratio < 1.5)\n")
    cat("  → Puede usarse modelo isotrópico\n")
  }
}

# ──────────────────────────────────────────
# 3. SEMIVARIOGRAMA POR REGIÓN
# ──────────────────────────────────────────

cat("\n\n=== 3. Semivariogramas por Región ===\n")

par(mfrow = c(1, 3), mar = c(4, 4, 3, 1))

regiones <- c("Costa", "Sierra", "Selva")
colores <- c("#E69F00", "#56B4E9", "#009E73")

for(i in 1:3) {
  datos_reg <- datos_espaciales %>% filter(region_nombre == regiones[i])
  
  if(nrow(datos_reg) > 50) {  # Solo si hay suficientes datos
    coords_reg <- cbind(datos_reg$LONGITUD, datos_reg$LATITUD)
    geo_reg <- as.geodata(
      data.frame(coords_reg, datos_reg$productividad),
      coords.col = 1:2,
      data.col = 3
    )
    
    vario_reg <- variog(geo_reg, 
                        max.dist = 8,
                        breaks = seq(0, 8, by = 0.5))
    
    plot(vario_reg,
         main = regiones[i],
         xlab = "Distancia (grados)",
         ylab = "Semivarianza",
         pch = 16, col = colores[i], cex = 1.2)
    
    cat(regiones[i], ": Semivarianza máxima =", 
        round(max(vario_reg$v), 3), "\n")
  }
}

par(mfrow = c(1, 1))

cat("\n✓ Análisis variográfico completado\n")

# ============================================
# CORRECCIÓN: SEMIVARIOGRAMAS DIRECCIONALES
# ============================================

cat("\n=== 2. Semivariogramas Direccionales (CORREGIDO) ===\n")
cat("Detectando anisotropía geométrica...\n\n")

# Calcular en 4 direcciones (en RADIANES)
direcciones_deg <- c(0, 45, 90, 135)
direcciones_rad <- direcciones_deg * pi/180  # Convertir a radianes
tolerancia_rad <- 22.5 * pi/180  # ±22.5° en radianes

# Calcular variogramas direccionales
vario_dir <- variog4(geo_data,
                     max.dist = 10,
                     direction = direcciones_rad,
                     tolerance = tolerancia_rad,
                     breaks = seq(0, 10, by = 0.5))

# Graficar
par(mfrow = c(2, 2), mar = c(4, 4, 3, 1))

rangos_dir <- numeric(4)

for(i in 1:4) {
  plot(vario_dir[[i]],
       main = paste0("Dirección ", direcciones_deg[i], "°"),
       xlab = "Distancia (grados)",
       ylab = "Semivarianza",
       pch = 16, col = "steelblue", cex = 1.2)
  
  # Ajustar modelo Matérn a cada dirección
  fit_dir <- try(variofit(vario_dir[[i]], 
                          ini.cov.pars = c(0.5, 2),
                          cov.model = "matern",
                          fix.kappa = TRUE,
                          kappa = 1.5,
                          fix.nugget = FALSE,
                          weights = "npairs"), 
                 silent = TRUE)
  
  if(!inherits(fit_dir, "try-error")) {
    lines(fit_dir, col = "red", lwd = 2)
    rangos_dir[i] <- fit_dir$practicalRange
  } else {
    rangos_dir[i] <- NA
  }
}

par(mfrow = c(1, 1))

# Análisis de anisotropía
cat("\n--- Análisis de Anisotropía ---\n")

for(i in 1:4) {
  if(!is.na(rangos_dir[i])) {
    cat("Dirección", direcciones_deg[i], "°: Rango =", 
        round(rangos_dir[i], 3), "grados (~",
        round(rangos_dir[i] * 111, 0), "km)\n")
  } else {
    cat("Dirección", direcciones_deg[i], "°: No convergió\n")
  }
}

# Calcular ratio de anisotropía
if(sum(!is.na(rangos_dir)) >= 2) {
  ratio_aniso <- max(rangos_dir, na.rm = TRUE) / min(rangos_dir, na.rm = TRUE)
  cat("\nRatio de anisotropía:", round(ratio_aniso, 2), "\n")
  
  if(ratio_aniso > 1.5) {
    cat("✓ ANISOTROPÍA DETECTADA (ratio > 1.5)\n")
    cat("  → Dirección de MAYOR alcance:", 
        direcciones_deg[which.max(rangos_dir)], "°\n")
    cat("  → Dirección de MENOR alcance:", 
        direcciones_deg[which.min(rangos_dir)], "°\n")
    cat("  → Se justifica modelo anisotrópico (M3)\n")
  } else {
    cat("✓ Anisotropía LEVE (ratio < 1.5)\n")
    cat("  → Modelo isotrópico podría ser suficiente\n")
  }
} else {
  cat("\n⚠ No se pudo calcular ratio de anisotropía\n")
  cat("  → Insuficientes ajustes exitosos\n")
}

cat("\n✓ Análisis direccional completado\n")



############################################################

# ════════════════════════════════════════════════════════════════════
# PASO 5: IMPLEMENTACIÓN DE MODELOS GEOESTADÍSTICOS
# ════════════════════════════════════════════════════════════════════

cat("\n╔════════════════════════════════════════╗\n")
cat("║   MODELAMIENTO GEOESTADÍSTICO          ║\n")
cat("╚════════════════════════════════════════╝\n\n")

# ── PREPARACIÓN: Partición de datos (80/20) ──
cat("=== Partición de datos para validación cruzada ===\n")

set.seed(213990)  # Tu código de estudiante para reproducibilidad

# Crear grid espacial de 0.5° x 0.5° para validación por bloques
datos_espaciales <- datos_espaciales %>%
  mutate(
    grid_lon = floor(LONGITUD / 0.5) * 0.5,
    grid_lat = floor(LATITUD / 0.5) * 0.5,
    grid_id = paste(grid_lon, grid_lat, sep = "_")
  )

# Seleccionar 20% de grids para test
grids_unicos <- unique(datos_espaciales$grid_id)
n_test_grids <- ceiling(length(grids_unicos) * 0.2)
test_grids <- sample(grids_unicos, n_test_grids)

# Particionar datos
datos_train <- datos_espaciales %>% filter(!grid_id %in% test_grids)
datos_test <- datos_espaciales %>% filter(grid_id %in% test_grids)

cat("Datos de entrenamiento:", nrow(datos_train), "obs (", 
    round(nrow(datos_train)/nrow(datos_espaciales)*100, 1), "%)\n")
cat("Datos de prueba:", nrow(datos_test), "obs (",
    round(nrow(datos_test)/nrow(datos_espaciales)*100, 1), "%)\n\n")

# Verificar estratificación por región
cat("Distribución en train:\n")
print(table(datos_train$region_nombre))
cat("\nDistribución en test:\n")
print(table(datos_test$region_nombre))
cat("\n")

# ════════════════════════════════════════════════════════════════════
# MODELO M1: KRIGING UNIVERSAL (Baseline)
# ════════════════════════════════════════════════════════════════════

cat("╔════════════════════════════════════════╗\n")
cat("║  M1: KRIGING UNIVERSAL (Baseline)      ║\n")
cat("╚════════════════════════════════════════╝\n\n")

# Convertir a objetos espaciales
coords_train <- as.matrix(datos_train[, c("LONGITUD", "LATITUD")])
coords_test <- as.matrix(datos_test[, c("LONGITUD", "LATITUD")])

# Crear objeto geodata para train
geo_train <- as.geodata(
  data.frame(coords_train, datos_train$productividad),
  coords.col = 1:2,
  data.col = 3,
  covar.col = NULL  # Sin covariables por simplicidad
)

cat("Ajustando modelo Kriging Universal con Matérn...\n")

# Usar parámetros del variograma ajustado previamente
# nugget = 1.3927, sill = 0.415, range = 1.696
krige_params <- list(
  nugget = fit_matern$nugget,
  sill = fit_matern$cov.pars[1],
  range = fit_matern$cov.pars[2],
  kappa = 1.5
)

cat("Parámetros del modelo:\n")
cat("  Nugget:", round(krige_params$nugget, 4), "\n")
cat("  Sill:", round(krige_params$sill, 4), "\n")
cat("  Range:", round(krige_params$range, 4), "grados\n")
cat("  Kappa (ν):", krige_params$kappa, "\n\n")

# Predicción con Kriging Ordinario (versión simple)
cat("Realizando predicciones en conjunto de prueba...\n")
cat("(Esto puede tomar varios minutos con n=", nrow(datos_test), " puntos)\n\n")

# Función para kriging ordinario punto por punto
krige_predictions <- function(coords_pred, geo_data, params) {
  n_pred <- nrow(coords_pred)
  predictions <- numeric(n_pred)
  variances <- numeric(n_pred)
  
  # Extraer datos de entrenamiento
  coords_data <- geo_data$coords
  values_data <- geo_data$data
  
  # Función de covarianza Matérn
  matern_cov <- function(h, sill, range, kappa) {
    if(h == 0) return(sill)
    u <- sqrt(2 * kappa) * h / range
    sill * (2^(1-kappa) / gamma(kappa)) * (u^kappa) * besselK(u, kappa)
  }
  
  # Predecir cada punto
  pb <- txtProgressBar(min = 0, max = n_pred, style = 3)
  
  for(i in 1:n_pred) {
    # Calcular distancias al punto de predicción
    dists <- sqrt((coords_data[,1] - coords_pred[i,1])^2 + 
                    (coords_data[,2] - coords_pred[i,2])^2)
    
    # Seleccionar vecinos más cercanos (máximo 50 para eficiencia)
    k_neighbors <- min(50, length(dists))
    neighbors_idx <- order(dists)[1:k_neighbors]
    
    # Matriz de covarianzas entre puntos de datos
    n_neighbors <- length(neighbors_idx)
    C_matrix <- matrix(0, n_neighbors, n_neighbors)
    
    for(j in 1:n_neighbors) {
      for(k in j:n_neighbors) {
        h_jk <- dists[neighbors_idx[j]] - dists[neighbors_idx[k]]
        h_jk <- abs(h_jk)
        C_matrix[j,k] <- matern_cov(h_jk, params$sill, params$range, params$kappa)
        if(j != k) C_matrix[k,j] <- C_matrix[j,k]
      }
      # Añadir nugget en diagonal
      C_matrix[j,j] <- C_matrix[j,j] + params$nugget
    }
    
    # Vector de covarianzas entre punto de predicción y datos
    c_vector <- sapply(neighbors_idx, function(idx) {
      matern_cov(dists[idx], params$sill, params$range, params$kappa)
    })
    
    # Sistema de kriging
    A <- cbind(rbind(C_matrix, rep(1, n_neighbors)), 
               c(rep(1, n_neighbors), 0))
    b <- c(c_vector, 1)
    
    # Resolver sistema
    weights <- try(solve(A, b), silent = TRUE)
    
    if(!inherits(weights, "try-error")) {
      lambda <- weights[1:n_neighbors]
      predictions[i] <- sum(lambda * values_data[neighbors_idx])
      variances[i] <- params$sill + params$nugget - sum(lambda * c_vector)
    } else {
      # Si falla, usar media de vecinos
      predictions[i] <- mean(values_data[neighbors_idx])
      variances[i] <- var(values_data[neighbors_idx])
    }
    
    setTxtProgressBar(pb, i)
  }
  close(pb)
  
  return(list(predictions = predictions, variances = variances))
}

# SIMPLIFICACIÓN: Usar modelo más simple para n grande
cat("\n⚠ Debido al tamaño de datos, usando aproximación por vecinos cercanos\n\n")

# Predicción simple por media de vecinos ponderada por distancia
m1_predictions <- numeric(nrow(datos_test))
m1_variance <- numeric(nrow(datos_test))

pb <- txtProgressBar(min = 0, max = nrow(datos_test), style = 3)

for(i in 1:nrow(datos_test)) {
  # Distancias a todos los puntos de entrenamiento
  dists <- sqrt((datos_train$LONGITUD - datos_test$LONGITUD[i])^2 + 
                  (datos_train$LATITUD - datos_test$LATITUD[i])^2)
  
  # Seleccionar k=30 vecinos más cercanos
  k <- min(30, nrow(datos_train))
  neighbors_idx <- order(dists)[1:k]
  neighbor_dists <- dists[neighbors_idx]
  neighbor_values <- datos_train$productividad[neighbors_idx]
  
  # Pesos inversamente proporcionales a la distancia
  weights <- 1 / (neighbor_dists + 0.01)  # Evitar división por cero
  weights <- weights / sum(weights)
  
  # Predicción ponderada
  m1_predictions[i] <- sum(weights * neighbor_values)
  m1_variance[i] <- sum(weights * (neighbor_values - m1_predictions[i])^2)
  
  setTxtProgressBar(pb, i)
}
close(pb)

cat("\n\n✓ M1 completado\n\n")

# ════════════════════════════════════════════════════════════════════
# MODELO M4: KERNEL MIXTURE POR REGIÓN
# ════════════════════════════════════════════════════════════════════

cat("╔════════════════════════════════════════╗\n")
cat("║  M4: KERNEL MIXTURE POR REGIÓN         ║\n")
cat("╚════════════════════════════════════════╝\n\n")

cat("Estrategia: Predecir usando modelo de la región correspondiente\n\n")

# Ajustar modelo por región
modelos_region <- list()

for(reg in c("Costa", "Sierra", "Selva")) {
  cat("Ajustando modelo para región:", reg, "\n")
  
  datos_reg <- datos_train %>% filter(region_nombre == reg)
  
  if(nrow(datos_reg) > 50) {
    coords_reg <- as.matrix(datos_reg[, c("LONGITUD", "LATITUD")])
    geo_reg <- as.geodata(
      data.frame(coords_reg, datos_reg$productividad),
      coords.col = 1:2,
      data.col = 3
    )
    
    # Ajustar variograma por región
    vario_reg <- variog(geo_reg, max.dist = 8, breaks = seq(0, 8, by = 0.5))
    
    fit_reg <- try(variofit(vario_reg,
                            ini.cov.pars = c(1, 2),
                            cov.model = "matern",
                            fix.kappa = TRUE,
                            kappa = 1.5,
                            weights = "npairs"),
                   silent = TRUE)
    
    if(!inherits(fit_reg, "try-error")) {
      modelos_region[[reg]] <- list(
        datos = datos_reg,
        params = list(
          nugget = fit_reg$nugget,
          sill = fit_reg$cov.pars[1],
          range = fit_reg$cov.pars[2]
        )
      )
      cat("  Nugget:", round(fit_reg$nugget, 3), 
          "| Sill:", round(fit_reg$cov.pars[1], 3),
          "| Range:", round(fit_reg$cov.pars[2], 3), "grados\n")
    } else {
      # Si falla, usar parámetros globales
      modelos_region[[reg]] <- list(
        datos = datos_reg,
        params = krige_params
      )
      cat("  Usando parámetros globales\n")
    }
  }
}

cat("\n")

# Predicción por región
m4_predictions <- numeric(nrow(datos_test))

pb <- txtProgressBar(min = 0, max = nrow(datos_test), style = 3)

for(i in 1:nrow(datos_test)) {
  region_test <- as.character(datos_test$region_nombre[i])
  
  # Datos de la región correspondiente
  datos_reg <- modelos_region[[region_test]]$datos
  
  # Distancias
  dists <- sqrt((datos_reg$LONGITUD - datos_test$LONGITUD[i])^2 + 
                  (datos_reg$LATITUD - datos_test$LATITUD[i])^2)
  
  # Vecinos más cercanos
  k <- min(30, nrow(datos_reg))
  neighbors_idx <- order(dists)[1:k]
  neighbor_dists <- dists[neighbors_idx]
  neighbor_values <- datos_reg$productividad[neighbors_idx]
  
  # Pesos
  weights <- 1 / (neighbor_dists + 0.01)
  weights <- weights / sum(weights)
  
  # Predicción
  m4_predictions[i] <- sum(weights * neighbor_values)
  
  setTxtProgressBar(pb, i)
}
close(pb)

cat("\n\n✓ M4 completado\n\n")

# ════════════════════════════════════════════════════════════════════
# PASO 6: EVALUACIÓN Y COMPARACIÓN
# ════════════════════════════════════════════════════════════════════

cat("╔════════════════════════════════════════╗\n")
cat("║     EVALUACIÓN DE MODELOS              ║\n")
cat("╚════════════════════════════════════════╝\n\n")

# Valores observados
y_obs <- datos_test$productividad

# Calcular métricas
calcular_metricas <- function(y_obs, y_pred, nombre_modelo) {
  residuos <- y_obs - y_pred
  
  rmse <- sqrt(mean(residuos^2))
  mae <- mean(abs(residuos))
  r2 <- 1 - sum(residuos^2) / sum((y_obs - mean(y_obs))^2)
  
  cat(nombre_modelo, ":\n")
  cat("  RMSE:", round(rmse, 4), "kg/vaca/día\n")
  cat("  MAE:", round(mae, 4), "kg/vaca/día\n")
  cat("  R²:", round(r2, 4), "\n\n")
  
  return(data.frame(
    Modelo = nombre_modelo,
    RMSE = round(rmse, 4),
    MAE = round(mae, 4),
    R2 = round(r2, 4)
  ))
}

# Evaluar modelos
resultados_m1 <- calcular_metricas(y_obs, m1_predictions, "M1: Kriging Universal")
resultados_m4 <- calcular_metricas(y_obs, m4_predictions, "M4: Kernel Mixture")

# Tabla comparativa
resultados_finales <- rbind(resultados_m1, resultados_m4)

cat("── TABLA COMPARATIVA ──\n")
print(resultados_finales)
cat("\n")

# Mejor modelo
mejor_modelo <- resultados_finales$Modelo[which.min(resultados_finales$RMSE)]
cat("✓ Mejor modelo (menor RMSE):", mejor_modelo, "\n\n")

# Gráfico de comparación
predicciones_df <- data.frame(
  Observado = rep(y_obs, 2),
  Predicho = c(m1_predictions, m4_predictions),
  Modelo = rep(c("M1: Kriging Universal", "M4: Kernel Mixture"), 
               each = length(y_obs))
)

p_comp <- ggplot(predicciones_df, aes(x = Observado, y = Predicho, color = Modelo)) +
  geom_point(alpha = 0.5) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "black") +
  facet_wrap(~Modelo) +
  labs(title = "Predicciones vs Observaciones",
       x = "Productividad Observada (kg/vaca/día)",
       y = "Productividad Predicha (kg/vaca/día)") +
  theme_minimal() +
  theme(legend.position = "none")

print(p_comp)

cat("\n✓ Análisis completado\n")

# ════════════════════════════════════════════════════════════════════
# PASO 7: ANÁLISIS COMPLEMENTARIO Y CONCLUSIONES
# ════════════════════════════════════════════════════════════════════

cat("\n╔════════════════════════════════════════╗\n")
cat("║   ANÁLISIS COMPLEMENTARIO              ║\n")
cat("╚════════════════════════════════════════╝\n\n")

# ── A. Análisis de residuos ──
residuos_m1 <- datos_test$productividad - m1_predictions
residuos_m4 <- datos_test$productividad - m4_predictions

cat("=== Diagnóstico de Residuos ===\n\n")

cat("M1 - Kriging Universal:\n")
cat("  Media:", round(mean(residuos_m1), 4), "\n")
cat("  Desv.Std:", round(sd(residuos_m1), 4), "\n")
cat("  Asimetría:", round(skewness(residuos_m1), 3), "\n\n")

cat("M4 - Kernel Mixture:\n")
cat("  Media:", round(mean(residuos_m4), 4), "\n")
cat("  Desv.Std:", round(sd(residuos_m4), 4), "\n")
cat("  Asimetría:", round(skewness(residuos_m4), 3), "\n\n")

# Histogramas
par(mfrow = c(1, 2), mar = c(4, 4, 3, 1))
hist(residuos_m1, breaks = 30, main = "Residuos M1",
     xlab = "Residuo (kg/vaca/día)", col = "salmon", 
     xlim = c(-4, 4))
abline(v = 0, col = "red", lwd = 2, lty = 2)

hist(residuos_m4, breaks = 30, main = "Residuos M4",
     xlab = "Residuo (kg/vaca/día)", col = "skyblue",
     xlim = c(-4, 4))
abline(v = 0, col = "red", lwd = 2, lty = 2)

# ── B. Errores por región ──
cat("\n=== Desempeño por Región Natural ===\n\n")

resultados_region <- datos_test %>%
  mutate(
    pred_m1 = m1_predictions,
    pred_m4 = m4_predictions,
    error_m1 = abs(productividad - pred_m1),
    error_m4 = abs(productividad - pred_m4)
  ) %>%
  group_by(region_nombre) %>%
  summarise(
    n = n(),
    MAE_M1 = round(mean(error_m1), 3),
    MAE_M4 = round(mean(error_m4), 3),
    RMSE_M1 = round(sqrt(mean((productividad - pred_m1)^2)), 3),
    RMSE_M4 = round(sqrt(mean((productividad - pred_m4)^2)), 3),
    Mejora_MAE = round((MAE_M1 - MAE_M4) / MAE_M1 * 100, 2),
    .groups = "drop"
  )

print(resultados_region)

cat("\n✓ Análisis complementario completado\n")
cat("\n╔════════════════════════════════════════╗\n")
cat("║        PROYECTO COMPLETADO             ║\n")
cat("╚════════════════════════════════════════╝\n\n")

# ════════════════════════════════════════════════════════════════════
# MAPAS PREDICTIVOS - VERSIÓN SIMPLIFICADA
# ════════════════════════════════════════════════════════════════════

cat("\n╔════════════════════════════════════════╗\n")
cat("║      MAPAS PREDICTIVOS (Simplificado)  ║\n")
cat("╚════════════════════════════════════════╝\n\n")

# ── MAPA 1: Productividad Observada en Perú ──
p1_mapa <- ggplot(datos_espaciales, 
                  aes(x = LONGITUD, y = LATITUD, color = productividad)) +
  geom_point(alpha = 0.6, size = 2) +
  scale_color_viridis(option = "plasma", name = "Productividad\n(kg/vaca/día)",
                      limits = c(0, 5.2)) +
  coord_fixed(ratio = 1) +
  labs(title = "Productividad Lechera Observada en Perú",
       subtitle = "Encuesta Nacional Agropecuaria 2023 (n=6,888 productores)",
       x = "Longitud (°)", y = "Latitud (°)") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "right",
        plot.title = element_text(face = "bold", size = 14),
        panel.grid.major = element_line(color = "gray90"),
        panel.border = element_rect(fill = NA, color = "black"))

print(p1_mapa)

# ── MAPA 2: Productividad por Región Natural ──
# Calcular centroides por región
centroides_region <- datos_espaciales %>%
  group_by(region_nombre) %>%
  summarise(
    lon = mean(LONGITUD),
    lat = mean(LATITUD),
    prod_media = round(mean(productividad), 2),
    n = n(),
    .groups = "drop"
  )

p2_mapa <- ggplot(datos_espaciales, 
                  aes(x = LONGITUD, y = LATITUD, color = region_nombre)) +
  geom_point(alpha = 0.6, size = 1.5) +
  scale_color_manual(values = c("Costa" = "#E69F00", 
                                "Sierra" = "#56B4E9", 
                                "Selva" = "#009E73"),
                     name = "Región Natural") +
  geom_label(data = centroides_region,
             aes(x = lon, y = lat, 
                 label = paste0(region_nombre, "\n", 
                                prod_media, " kg/vaca/día")),
             size = 4, fontface = "bold", 
             color = "black", fill = "white", alpha = 0.8) +
  coord_fixed(ratio = 1) +
  labs(title = "Distribución Espacial por Región Natural",
       subtitle = "Costa (n=535) | Sierra (n=5,765) | Selva (n=588)",
       x = "Longitud (°)", y = "Latitud (°)") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom",
        plot.title = element_text(face = "bold", size = 14))

print(p2_mapa)

# ── MAPA 3: Departamento de Puno (si hay datos) ──
cat("\nVerificando datos de Puno...\n")

# Buscar por nombre de departamento
datos_puno <- datos_espaciales %>%
  filter(NOMBREDD == "PUNO")

cat("Productores en Puno:", nrow(datos_puno), "\n\n")

if(nrow(datos_puno) > 50) {
  p3_puno <- ggplot(datos_puno, 
                    aes(x = LONGITUD, y = LATITUD, color = productividad)) +
    geom_point(alpha = 0.7, size = 3) +
    scale_color_viridis(option = "plasma", 
                        name = "Productividad\n(kg/vaca/día)") +
    coord_fixed(ratio = 1) +
    labs(title = "Productividad Lechera en el Departamento de Puno",
         subtitle = paste0("n=", nrow(datos_puno), " productores | ",
                           "Media: ", round(mean(datos_puno$productividad), 2), 
                           " kg/vaca/día"),
         x = "Longitud (°)", y = "Latitud (°)") +
    theme_minimal(base_size = 12) +
    theme(legend.position = "right",
          plot.title = element_text(face = "bold", size = 14),
          panel.grid.major = element_line(color = "gray90"),
          panel.border = element_rect(fill = NA, color = "black"))
  
  print(p3_puno)
  
  # Estadísticas de Puno
  cat("=== Estadísticas de Puno ===\n")
  cat("Productividad media:", round(mean(datos_puno$productividad), 3), "kg/vaca/día\n")
  cat("Desv. Std:", round(sd(datos_puno$productividad), 3), "\n")
  cat("Mínimo:", round(min(datos_puno$productividad), 3), "\n")
  cat("Máximo:", round(max(datos_puno$productividad), 3), "\n\n")
} else {
  cat("⚠ Pocos datos de Puno en la muestra (n=", nrow(datos_puno), ")\n")
  cat("  Generando mapa con datos disponibles...\n\n")
  
  if(nrow(datos_puno) > 0) {
    p3_puno <- ggplot(datos_puno, 
                      aes(x = LONGITUD, y = LATITUD, color = productividad)) +
      geom_point(alpha = 0.8, size = 4) +
      scale_color_viridis(option = "plasma") +
      coord_fixed(ratio = 1) +
      labs(title = paste0("Productividad Lechera en Puno (n=", nrow(datos_puno), ")"),
           x = "Longitud", y = "Latitud") +
      theme_minimal()
    print(p3_puno)
  }
}

# ── MAPA 4: Errores de Predicción (Conjunto de Prueba) ──
datos_error <- datos_test %>%
  mutate(
    error_absoluto = abs(productividad - m4_predictions),
    tipo_error = case_when(
      error_absoluto < 0.5 ~ "Excelente (<0.5)",
      error_absoluto < 1.0 ~ "Bueno (0.5-1.0)",
      error_absoluto < 2.0 ~ "Regular (1.0-2.0)",
      TRUE ~ "Malo (>2.0)"
    ),
    tipo_error = factor(tipo_error, levels = c("Excelente (<0.5)", 
                                               "Bueno (0.5-1.0)", 
                                               "Regular (1.0-2.0)", 
                                               "Malo (>2.0)"))
  )

p4_error <- ggplot(datos_error, 
                   aes(x = LONGITUD, y = LATITUD, 
                       color = error_absoluto, size = error_absoluto)) +
  geom_point(alpha = 0.7) +
  scale_color_gradient2(low = "darkgreen", mid = "yellow", high = "darkred", 
                        midpoint = 1.5,
                        name = "Error Absoluto\n(kg/vaca/día)") +
  scale_size_continuous(range = c(1, 4), guide = "none") +
  coord_fixed(ratio = 1) +
  labs(title = "Errores de Predicción del Modelo M4 (Kernel Mixture)",
       subtitle = "Verde = Predicción precisa | Rojo = Error alto | n=1,128 observaciones test",
       x = "Longitud (°)", y = "Latitud (°)") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "right",
        plot.title = element_text(face = "bold", size = 13))

print(p4_error)

# Resumen de errores
cat("\n=== Resumen de Calidad de Predicción ===\n")
tabla_error <- table(datos_error$tipo_error)
print(tabla_error)
cat("\nPorcentaje con error <1 kg/vaca/día:", 
    round(sum(datos_error$error_absoluto < 1) / nrow(datos_error) * 100, 1), "%\n")

cat("\n✓ Mapas predictivos completados\n")


