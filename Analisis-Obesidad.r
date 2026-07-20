# =============================================================================
# ANÁLISIS ESPACIAL DE LA OBESIDAD EN ADULTOS PERUANOS, 2022
# Facsímil metodológico de:
#   Hernández-Vásquez A, et al. "Análisis espacial de la hipertensión arterial
#   en adultos peruanos, 2022". Arch Peru Cardiol Cir Cardiovasc. 2023;4(2):48-54.
#
# VERSIÓN AMPLIADA -- añade sobre tu script original:
#   (1) Análisis espacial a NIVEL DISTRITAL (Figura 1C-1D del paper de
#       referencia), que en tu versión anterior faltaba por completo.
#   (2) Diagrama de dispersión de Moran (moran.plot).
#   (3) Reporte formal del estadístico de Moran, formateado como en el texto
#       de un artículo ("Índice global de Moran = X, z = Y, p = Z").
#   (4) Cartografía profesional: norte, escala, paleta divergente consistente,
#       paneles A-D combinados en una sola Figura 1 (como el paper).
#   (5) Hipertensión (hta) incorporada como covariable en Tabla 1 y Tabla 2
#       (ya la calculabas en tu script pero nunca la usabas en las tablas).
#
# Estructura:
#   PARTE 0 -- Configuración y librerías
#   PARTE 1 -- Carga de módulos (.sav)                         [igual a tu script]
#   PARTE 2 -- Limpieza y construcción de variables             [+ hta como covariable]
#   PARTE 3 -- Análisis descriptivo (Tabla 1, Tabla 2, prevalencia estandarizada)
#   PARTE 4 -- Análisis espacial A NIVEL CONGLOMERADO (equivalente Fig. 1A-1B)
#   PARTE 5 -- Análisis espacial A NIVEL DISTRITAL (equivalente Fig. 1C-1D) [NUEVO]
#   PARTE 6 -- Figura 1 combinada (A+B+C+D) al estilo del paper              [NUEVO]
#
# Requiere en E:/datos/datos (ajusta ruta_raw):
#   RECH0.sav, RECH1.sav, RECH23.sav, REC0111.sav, CSALUD01.sav
#
# Requiere en data/raw/departamentos/ y data/raw/distritos/ (geoportal INEI,
# https://ide.inei.gob.pe/ -> capas "Límite Departamental" y "Límite Distrital"):
#   DEPARTAMENTOS.shp  (contexto visual, opcional)
#   DISTRITOS.shp       (obligatorio para la PARTE 5 -- debe traer una
#                        columna con el código UBIGEO de 6 dígitos)
# =============================================================================

# =============================================================================
# PARTE 0. CONFIGURACIÓN Y LIBRERÍAS
# =============================================================================

paquetes_necesarios <- c(
  "haven", "dplyr", "tidyr", "stringr", "janitor",
  "survey", "srvyr", "gtsummary", "gt",
  "sf", "spdep", "ggplot2",
  "ggspatial",   # norte y escala en los mapas
  "patchwork"    # combinar los 4 paneles en una sola Figura 1
)
paquetes_faltantes <- setdiff(paquetes_necesarios, rownames(installed.packages()))
if (length(paquetes_faltantes) > 0) install.packages(paquetes_faltantes)

library(haven)
library(dplyr)
library(tidyr)
library(stringr)
library(janitor)
library(survey)
library(srvyr)
library(gtsummary)
library(gt)
library(sf)
library(spdep)
library(ggplot2)
library(ggspatial)
library(patchwork)

options(survey.lonely.psu = "adjust")

# --- AJUSTA esta ruta con la carpeta donde tienes los .sav ---
ruta_raw <- "D:/UNA/A/10/estadistica espacial/grupo final/datos/datos"

dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)
dir.create("output",         recursive = TRUE, showWarnings = FALSE)

# Paleta y tema compartidos por TODOS los mapas del script, para que la
# Figura 1 final se vea homogénea (igual que en un paper real, donde todos
# los paneles comparten estilo). Definirlo una sola vez evita que cada mapa
# quede "distinto" -- que es la razón más común por la que estos gráficos
# se ven poco profesionales.
paleta_lisa <- c(
  "Alto-Alto"            = "#d73027",
  "Bajo-Bajo"             = "#4575b4",
  "Alto-Bajo (atípico)"   = "#fdae61",
  "Bajo-Alto (atípico)"   = "#abd9e9",
  "No significativo"      = "grey85"
)
paleta_gi <- c(
  "Punto caliente - 99% confianza" = "#a50026",
  "Punto caliente - 95% confianza" = "#d73027",
  "Punto caliente - 90% confianza" = "#f46d43",
  "No significativo"               = "grey85",
  "Punto frío - 90% confianza"     = "#74add1",
  "Punto frío - 95% confianza"     = "#4575b4",
  "Punto frío - 99% confianza"     = "#313695"
)

tema_mapa_paper <- function() {
  theme_void(base_size = 11) +
    theme(
      plot.title    = element_text(face = "bold", size = 12, hjust = 0),
      plot.subtitle = element_text(size = 10, color = "grey30", hjust = 0),
      legend.position = "bottom",
      legend.title  = element_text(size = 9, face = "bold"),
      legend.text   = element_text(size = 8),
      plot.caption  = element_text(size = 7, color = "grey50", hjust = 0),
      panel.background = element_rect(fill = "white", color = NA),
      plot.background  = element_rect(fill = "white", color = NA),
      panel.grid       = element_blank()
    )
}

# Elementos de norte/escala reutilizables (evita repetir el mismo bloque en
# cada mapa). El "style" imita la cartografía de ArcGIS que usa el paper
# original.
capa_norte_escala <- function() {
  list(
    annotation_scale(location = "bl", width_hint = 0.25, text_cex = 0.6),
    annotation_north_arrow(location = "tr", which_north = "true",
                           style = north_arrow_fancy_orienteering(),
                           height = unit(1, "cm"), width = unit(1, "cm"))
  )
}


# =============================================================================
# PARTE 1. CARGA DE MÓDULOS (.sav)   -- idéntico a tu script original
# =============================================================================

cat("\n=====================================================\n")
cat("PARTE 1: Cargando módulos ENDES 2022 desde", ruta_raw, "\n")
cat("=====================================================\n")

if (!dir.exists(ruta_raw)) {
  stop("La carpeta '", ruta_raw, "' no existe. Revisa la letra de unidad ",
       "y que la ruta esté escrita exactamente igual a como aparece en el ",
       "explorador de archivos.")
}

archivos_requeridos <- c("CSALUD01.sav", "RECH0.sav", "RECH1.sav",
                         "RECH23.sav", "REC0111.sav")
archivos_en_carpeta <- list.files(ruta_raw, recursive = TRUE)

for (arch in archivos_requeridos) {
  existe <- any(grepl(paste0("^", arch, "$"), basename(archivos_en_carpeta), ignore.case = TRUE))
  if (!existe) {
    stop("No se encontró '", arch, "' dentro de '", ruta_raw, "'. ",
         "Archivos detectados en esa carpeta:\n",
         paste(archivos_en_carpeta, collapse = "\n"))
  }
}
cat("Los 5 archivos .sav requeridos fueron encontrados. Cargando...\n")

ruta_archivo <- function(nombre) {
  encontrado <- archivos_en_carpeta[grepl(paste0("^", nombre, "$"),
                                          basename(archivos_en_carpeta),
                                          ignore.case = TRUE)][1]
  file.path(ruta_raw, encontrado)
}

csalud01 <- read_sav(ruta_archivo("CSALUD01.sav"))
rech0    <- read_sav(ruta_archivo("RECH0.sav"))
rech1    <- read_sav(ruta_archivo("RECH1.sav"))
rech23   <- read_sav(ruta_archivo("RECH23.sav"))
rec0111  <- read_sav(ruta_archivo("REC0111.sav"))

rech0    <- janitor::clean_names(rech0)
rech1    <- janitor::clean_names(rech1)
rech23   <- janitor::clean_names(rech23)
rec0111  <- janitor::clean_names(rec0111)
csalud01 <- janitor::clean_names(csalud01)

saveRDS(rech0,    "data/processed/rech0.rds")
saveRDS(rech1,    "data/processed/rech1.rds")
saveRDS(rech23,   "data/processed/rech23.rds")
saveRDS(rec0111,  "data/processed/rec0111.rds")
saveRDS(csalud01, "data/processed/csalud01.rds")

cat("Módulos cargados y guardados en data/processed/\n")

columnas_clave_csalud01 <- c("qs900", "qs901", "qs902", "qs109", "qs200",
                             "qs208", "qs903s", "qs903d", "qs905s", "qs905d",
                             "qssexo", "qs23", "qhcluster", "hhid")
faltantes <- setdiff(columnas_clave_csalud01, names(csalud01))
if (length(faltantes) > 0) {
  stop("Las siguientes columnas no existen en CSALUD01 con ese nombre: ",
       paste(faltantes, collapse = ", "))
}

candidatos_ponderador <- grep("peso.*amas|amas.*peso", names(csalud01),
                              ignore.case = TRUE, value = TRUE)
if (length(candidatos_ponderador) == 0) {
  stop("No se encontró ninguna columna que parezca el ponderador ",
       "'peso15_amas' en CSALUD01.")
}
nombre_ponderador <- candidatos_ponderador[1]
cat("Ponderador detectado en CSALUD01:", nombre_ponderador, "\n")


# =============================================================================
# PARTE 2. LIMPIEZA Y CONSTRUCCIÓN DE VARIABLES
#          VARIABLE PRINCIPAL: OBESIDAD (medida por IMC, no autorreporte)
# =============================================================================

cat("\n=====================================================\n")
cat("PARTE 2: Construyendo variables\n")
cat("=====================================================\n")

# --- 2.1 Estado nutricional / obesidad (desenlace principal) ---------------
csalud01_ob <- csalud01 %>%
  mutate(
    resultado_antropometria = as.numeric(qs902),
    peso_kg = as.numeric(qs900),
    talla_m = as.numeric(qs901) / 100,
    imc     = peso_kg / (talla_m^2),
    imc     = if_else(imc < 12 | imc > 60, NA_real_, imc),
    imc     = if_else(resultado_antropometria != 1, NA_real_, imc),
    estado_nutricional = case_when(
      imc < 18.5 ~ "Bajo peso",
      imc >= 18.5 & imc < 25 ~ "Hasta normal",
      imc >= 25  & imc < 30 ~ "Sobrepeso",
      imc >= 30 ~ "Obesidad",
      TRUE ~ NA_character_
    ),
    obesidad = case_when(
      imc >= 30 ~ 1,
      imc <  30 & !is.na(imc) ~ 0,
      TRUE ~ NA_real_
    ),
    obesidad_lab = factor(obesidad, levels = c(0, 1),
                          labels = c("No obeso", "Obeso"))
  )

# --- 2.2 Diabetes, tabaco, alcohol ------------------------------------------
csalud01_ob <- csalud01_ob %>%
  mutate(
    diabetes_dx = case_when(qs109 == 1 ~ "Sí", qs109 == 2 ~ "No", TRUE ~ NA_character_),
    fumador     = case_when(qs200 == 1 ~ "Sí", qs200 == 2 ~ "No", TRUE ~ NA_character_),
    bebedor     = case_when(qs208 == 1 ~ "Sí", qs208 == 2 ~ "No", TRUE ~ NA_character_)
  )

# --- 2.3 Hipertensión arterial (covariable) ---------------------------------
# En el paper de referencia el "estado nutricional" es covariable de la
# hipertensión. Aquí invertimos el rol: la hipertensión es una covariable
# de riesgo de la obesidad, por eso SÍ la incorporamos a las tablas en la
# PARTE 3 (en tu script original la calculabas pero no la usabas).
csalud01_ob <- csalud01_ob %>%
  mutate(
    pas_1 = as.numeric(qs903s), pad_1 = as.numeric(qs903d),
    pas_2 = as.numeric(qs905s), pad_2 = as.numeric(qs905d),
    pas_prom = rowMeans(cbind(pas_1, pas_2), na.rm = TRUE),
    pad_prom = rowMeans(cbind(pad_1, pad_2), na.rm = TRUE),
    hta = if_else(pas_prom >= 140 | pad_prom >= 90, 1, 0),
    hta_lab = factor(hta, levels = c(0, 1), labels = c("No", "Sí"))
  )

# --- 2.4 Sexo, edad, ponderador, conglomerado -------------------------------
csalud01_ob <- csalud01_ob %>%
  mutate(
    sexo = case_when(qssexo == 1 ~ "Hombre", qssexo == 2 ~ "Mujer", TRUE ~ NA_character_),
    edad = as.numeric(qs23),
    grupo_etario = case_when(
      edad >= 18 & edad <= 29 ~ "18-29 años",
      edad >= 30 & edad <= 59 ~ "30-59 años",
      edad >= 60 ~ "60 o más años",
      TRUE ~ NA_character_
    ),
    peso_muestral = as.numeric(.data[[nombre_ponderador]]) / 1000000,
    conglomerado  = as.numeric(qhcluster)
  )

# --- 2.5 Unir con RECH0: estrato, área, región, ubigeo, GPS -----------------
columnas_rech0_necesarias <- c("hhid", "hv022", "hv024", "hv025",
                               "ubigeo", "longitudx", "latitudy")
faltantes_rech0 <- setdiff(columnas_rech0_necesarias, names(rech0))
if (length(faltantes_rech0) > 0) {
  stop("Faltan columnas en RECH0: ", paste(faltantes_rech0, collapse = ", "))
}

rech0_sel <- rech0 %>%
  select(hhid, hv022, hv024, hv025, ubigeo, longitudx, latitudy) %>%
  distinct(hhid, .keep_all = TRUE)

base <- csalud01_ob %>% left_join(rech0_sel, by = "hhid")

cat("\nDiagnóstico del cruce con RECH0:\n")
cat("  Filas en 'base' tras el left_join:", nrow(base), "\n")
cat("  NA en hv022 (hogares sin match):", sum(is.na(base$hv022)), "\n")

# --- 2.6 Índice de riqueza (RECH23, HV270) ----------------------------------
if (!"hv270" %in% names(rech23)) {
  stop("No se encontró 'hv270' (índice de riqueza) en RECH23.")
}
rech23_riqueza <- rech23 %>% select(hhid, hv270) %>% distinct(hhid, .keep_all = TRUE)
base <- base %>%
  left_join(rech23_riqueza, by = "hhid") %>%
  mutate(quintil_riqueza = factor(hv270, levels = 1:5,
                                  labels = c("Más pobre", "Pobre", "Medio", "Rico", "Más rico")))

# --- 2.7 Área, región natural, y UBIGEO de 6 dígitos ------------------------
# El ubigeo6 (dep+prov+dist, 6 dígitos con ceros a la izquierda) es la LLAVE
# que se usará en la PARTE 5 para el cruce con el shapefile distrital.
base <- base %>%
  mutate(
    area = case_when(hv025 == 1 ~ "Urbana", hv025 == 2 ~ "Rural", TRUE ~ NA_character_),
    estrato = hv022,
    ubigeo6 = str_pad(as.character(ubigeo), width = 6, side = "left", pad = "0"),
    ubigeo_prov = str_sub(ubigeo6, 3, 4),
    region_natural = case_when(
      hv024 == 15 & ubigeo_prov == "01" ~ "Lima Metropolitana",
      hv024 == 7  ~ "Lima Metropolitana",
      hv024 %in% c(24, 20, 14, 13, 2, 15, 11, 4, 18, 23) ~ "Resto de costa",
      hv024 %in% c(6, 1, 9, 5, 3, 8, 21, 12, 19, 10) ~ "Sierra",
      hv024 %in% c(16, 17, 22, 25) ~ "Selva",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(
    edad >= 18,
    !is.na(obesidad),
    !is.na(peso_muestral),
    !is.na(estrato),
    !is.na(conglomerado)
  )

cat("\nMuestra final:", nrow(base), "adultos con medición válida de IMC\n")

if (nrow(base) == 0) {
  stop("La base final quedó con 0 filas. Revisa el left_join con RECH0.")
}

saveRDS(base, "data/processed/base_analitica_obesidad.rds")


# =============================================================================
# PARTE 3. ANÁLISIS DESCRIPTIVO
# =============================================================================

cat("\n=====================================================\n")
cat("PARTE 3: Análisis descriptivo\n")
cat("=====================================================\n")

diseno <- base %>%
  as_survey_design(ids = conglomerado, strata = estrato,
                   weights = peso_muestral, nest = TRUE)

# --- Tabla 1: características (ahora incluye hta_lab, como en el paper) ---
tabla1 <- diseno %>%
  tbl_svysummary(
    include = c(sexo, grupo_etario, area, quintil_riqueza, region_natural,
                diabetes_dx, fumador, bebedor, hta_lab),
    statistic = list(all_categorical() ~ "{n} ({p}%)")
  ) %>%
  bold_labels()
print(tabla1)
gtsummary::as_gt(tabla1) |> gt::gtsave("output/tabla1_caracteristicas_obesidad.html")

# --- Prevalencia cruda -------------------------------------------------------
prev_cruda <- svymean(~obesidad, diseno, na.rm = TRUE)
cat("\nPrevalencia CRUDA de obesidad:\n"); print(prev_cruda); print(confint(prev_cruda))

# --- Prevalencia estandarizada por edad (OMS 2000) --------------------------
pesos_oms_completos <- c(
  "15-19" = 8.47, "20-24" = 8.22, "25-29" = 7.93, "30-34" = 7.61,
  "35-39" = 7.15, "40-44" = 6.59, "45-49" = 6.04, "50-54" = 5.37,
  "55-59" = 4.55, "60-64" = 3.72, "65-69" = 2.96, "70-74" = 2.21,
  "75-79" = 1.52, "80+"   = 0.91 + 0.63
)
pesos_oms_norm <- pesos_oms_completos / sum(pesos_oms_completos)

base <- base %>%
  mutate(grupo_quinquenal = case_when(
    edad >= 18 & edad <= 19 ~ "15-19", edad >= 20 & edad <= 24 ~ "20-24",
    edad >= 25 & edad <= 29 ~ "25-29", edad >= 30 & edad <= 34 ~ "30-34",
    edad >= 35 & edad <= 39 ~ "35-39", edad >= 40 & edad <= 44 ~ "40-44",
    edad >= 45 & edad <= 49 ~ "45-49", edad >= 50 & edad <= 54 ~ "50-54",
    edad >= 55 & edad <= 59 ~ "55-59", edad >= 60 & edad <= 64 ~ "60-64",
    edad >= 65 & edad <= 69 ~ "65-69", edad >= 70 & edad <= 74 ~ "70-74",
    edad >= 75 & edad <= 79 ~ "75-79", edad >= 80 ~ "80+", TRUE ~ NA_character_
  ))

diseno_edad <- base %>%
  as_survey_design(ids = conglomerado, strata = estrato, weights = peso_muestral, nest = TRUE)
prev_por_quinquenio <- svyby(~obesidad, ~grupo_quinquenal, diseno_edad, svymean, na.rm = TRUE)
pesos_usados <- pesos_oms_norm[prev_por_quinquenio$grupo_quinquenal]
pesos_usados <- pesos_usados / sum(pesos_usados)
prev_estandarizada <- sum(prev_por_quinquenio$obesidad * pesos_usados)
cat("\nPrevalencia ESTANDARIZADA por edad de obesidad:",
    round(prev_estandarizada * 100, 1), "%\n")

# --- Tabla 2: prevalencia según características + chi2 Rao-Scott -----------
diseno <- base %>%
  as_survey_design(ids = conglomerado, strata = estrato, weights = peso_muestral, nest = TRUE)

tabla2 <- diseno %>%
  tbl_svysummary(
    by = obesidad_lab,
    include = c(sexo, grupo_etario, area, quintil_riqueza, region_natural,
                diabetes_dx, fumador, bebedor, hta_lab),
    statistic = list(all_categorical() ~ "{p}%"),
    percent = "row"
  ) %>%
  add_ci() %>%
  add_p(test = everything() ~ "svy.chisq.test") %>%
  bold_labels()
print(tabla2)
gtsummary::as_gt(tabla2) |> gt::gtsave("output/tabla2_prevalencia_obesidad.html")


# =============================================================================
# PARTE 4. ANÁLISIS ESPACIAL A NIVEL DE CONGLOMERADO
#          (equivalente a la Figura 1A y 1B del paper de referencia)
# =============================================================================

cat("\n=====================================================\n")
cat("PARTE 4: Análisis espacial -- nivel conglomerado\n")
cat("=====================================================\n")

# --- 4.1 Prevalencia por conglomerado ---------------------------------------
prev_conglomerado <- base %>%
  filter(!is.na(longitudx), !is.na(latitudy), longitudx != 0, latitudy != 0) %>%
  group_by(conglomerado, longitudx, latitudy) %>%
  summarise(
    n_encuestados = n(),
    prev_obesidad = weighted.mean(obesidad, w = peso_muestral, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  filter(n_encuestados >= 3)

cat("Conglomerados con coordenadas válidas y n>=3:", nrow(prev_conglomerado), "\n")
if (nrow(prev_conglomerado) < 10) {
  stop("Muy pocos conglomerados tienen coordenadas GPS válidas.")
}

puntos_sf <- st_as_sf(prev_conglomerado, coords = c("longitudx", "latitudy"), crs = 4326)

# --- 4.2 Pesos espaciales (KNN, k=8) ----------------------------------------
coords <- st_coordinates(puntos_sf)
vecinos_nb <- knn2nb(knearneigh(coords, k = 8))
pesos_w    <- nb2listw(vecinos_nb, style = "W")

# --- 4.3 Índice global de Moran, con reporte formal -------------------------
moran_global <- moran.test(puntos_sf$prev_obesidad, pesos_w)
cat("\n--- Índice global de Moran (obesidad, conglomerado) ---\n")
print(moran_global)

# Reporte formateado como iría en el texto de un artículo (imita la frase
# textual del paper de referencia: "índice global de Moran 0,099587, p<0,001
# y z-score 19,44").
moran_I <- unname(moran_global$estimate["Moran I statistic"])
moran_z <- unname(moran_global$statistic)
moran_p <- moran_global$p.value
texto_moran_congl <- sprintf(
  "índice global de Moran %.6f, %s y z-score %.2f",
  moran_I,
  ifelse(moran_p < 0.001, "p < 0,001", paste0("p = ", format(round(moran_p, 3), nsmall = 3))),
  moran_z
)
cat("\nPara copiar al texto del artículo:\n  ", texto_moran_congl, "\n")

# --- 4.4 Diagrama de dispersión de Moran ------------------------------------
# Complemento visual estándar al índice global: el eje X es la prevalencia
# de cada conglomerado y el eje Y es el promedio (rezago espacial) de sus
# vecinos. La pendiente de la recta ES el índice de Moran.
png("output/moran_scatterplot_conglomerado.png", width = 1600, height = 1600, res = 220)
moran.plot(puntos_sf$prev_obesidad, pesos_w,
           xlab = "Prevalencia de obesidad (conglomerado)",
           ylab = "Rezago espacial (promedio de vecinos)",
           pch = 20, col = "#2c3e50", cex = 0.8,
           main = "Diagrama de dispersión de Moran -- obesidad (conglomerado)")
dev.off()

# --- 4.5 Anselin Local Moran's I (LISA) -------------------------------------
lisa <- localmoran(puntos_sf$prev_obesidad, pesos_w)
puntos_sf <- puntos_sf %>%
  mutate(
    lisa_p   = lisa[, "Pr(z != E(Ii))"],
    prev_z   = as.numeric(scale(prev_obesidad)),
    prev_lag = lag.listw(pesos_w, prev_obesidad),
    lag_z    = as.numeric(scale(prev_lag)),
    cluster_lisa = case_when(
      lisa_p >= 0.05 ~ "No significativo",
      prev_z > 0 & lag_z > 0 ~ "Alto-Alto",
      prev_z < 0 & lag_z < 0 ~ "Bajo-Bajo",
      prev_z > 0 & lag_z < 0 ~ "Alto-Bajo (atípico)",
      prev_z < 0 & lag_z > 0 ~ "Bajo-Alto (atípico)",
      TRUE ~ "No significativo"
    ),
    cluster_lisa = factor(cluster_lisa, levels = names(paleta_lisa))
  )

# --- 4.6 Getis-Ord Gi* -------------------------------------------------------
pesos_gi <- nb2listw(include.self(vecinos_nb), style = "B")
gi_star  <- localG(puntos_sf$prev_obesidad, pesos_gi)
puntos_sf <- puntos_sf %>%
  mutate(
    gi_z = as.numeric(gi_star),
    hotspot = case_when(
      gi_z >=  2.58 ~ "Punto caliente - 99% confianza",
      gi_z >=  1.96 ~ "Punto caliente - 95% confianza",
      gi_z >=  1.65 ~ "Punto caliente - 90% confianza",
      gi_z <= -2.58 ~ "Punto frío - 99% confianza",
      gi_z <= -1.96 ~ "Punto frío - 95% confianza",
      gi_z <= -1.65 ~ "Punto frío - 90% confianza",
      TRUE ~ "No significativo"
    ),
    hotspot = factor(hotspot, levels = names(paleta_gi))
  )

# --- 4.7 Basemap departamental (contexto visual) ----------------------------
peru_departamentos <- tryCatch(
  st_read("D:/UNA/A/10/estadistica espacial/grupo final/datos/datos/DISTRITOS.shp", quiet = TRUE),
  error = function(e) NULL
)
if (is.null(peru_departamentos)) {
  cat("\nAVISO: no se encontró data/raw/departamentos/DEPARTAMENTO.shp -- ",
      "los mapas se generarán SIN contorno departamental de fondo. ",
      "Descárgalo de https://ide.inei.gob.pe/ para un mapa con contexto ",
      "geográfico completo (así es como el paper de referencia muestra el ",
      "Perú de fondo en su Figura 1).\n")
}

# --- 4.8 Mapas (Panel A y B, nivel conglomerado) ----------------------------
mapa_A_lisa_congl <- ggplot() +
  { if (!is.null(peru_departamentos))
    geom_sf(data = peru_departamentos, fill = "grey96", color = "grey65", linewidth = 0.25) } +
  geom_sf(data = puntos_sf, aes(color = cluster_lisa), size = 1.1, alpha = 0.85) +
  scale_color_manual(values = paleta_lisa, drop = FALSE, name = NULL) +
  labs(title = "A. Conglomerados de obesidad (I de Moran local)",
       subtitle = "Nivel de conglomerado ENDES 2022") +
  guides(color = guide_legend(nrow = 2, override.aes = list(size = 3))) +
  capa_norte_escala() +
  tema_mapa_paper()

mapa_B_gi_congl <- ggplot() +
  { if (!is.null(peru_departamentos))
    geom_sf(data = peru_departamentos, fill = "grey96", color = "grey65", linewidth = 0.25) } +
  geom_sf(data = puntos_sf, aes(color = hotspot), size = 1.1, alpha = 0.85) +
  scale_color_manual(values = paleta_gi, drop = FALSE, name = NULL) +
  labs(title = "B. Puntos calientes de obesidad (Gi* de Getis-Ord)",
       subtitle = "Nivel de conglomerado ENDES 2022") +
  guides(color = guide_legend(nrow = 3, override.aes = list(size = 3))) +
  capa_norte_escala() +
  tema_mapa_paper()

ggsave("output/mapaA_lisa_conglomerado_obesidad.png", mapa_A_lisa_congl, width = 8, height = 10, dpi = 300)
ggsave("output/mapaB_gi_conglomerado_obesidad.png",   mapa_B_gi_congl,   width = 8, height = 10, dpi = 300)

saveRDS(puntos_sf, "data/processed/puntos_analisis_espacial_obesidad.rds")


# =============================================================================
# PARTE 5. ANÁLISIS ESPACIAL A NIVEL DISTRITAL   [NUEVO]
#          (equivalente a la Figura 1C y 1D del paper de referencia)
#
# Es un análisis EXPLORATORIO: la ENDES no está diseñada para ser
# representativa a nivel distrital -- el propio paper de referencia lo
# señala como limitación de su análisis distrital y aun así lo reporta,
# porque aporta una lectura geográfica más fina que el nivel conglomerado.
# =============================================================================

cat("\n=====================================================\n")
cat("PARTE 5: Análisis espacial -- nivel distrital (exploratorio)\n")
cat("=====================================================\n")

# --- 5.1 Prevalencia de obesidad por distrito (UBIGEO, 6 dígitos) ----------
prev_distrital <- base %>%
  filter(!is.na(ubigeo6)) %>%
  group_by(ubigeo6) %>%
  summarise(
    n_encuestados = n(),
    prev_obesidad = weighted.mean(obesidad, w = peso_muestral, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  filter(n_encuestados >= 3)   # mismo umbral de estabilidad que a nivel conglomerado

cat("Distritos con n>=3 encuestados:", nrow(prev_distrital), "\n")

# --- 5.2 Shapefile de distritos (con campo UBIGEO) --------------------------
# Descarga la capa "Límite Distrital" del geoportal INEI (https://ide.inei.gob.pe/)
# y colócala en data/raw/distritos/DISTRITOS.shp. Debe traer una columna con
# el código UBIGEO de 6 dígitos.
ruta_shp_distritos <- "D:/UNA/A/10/estadistica espacial/grupo final/datos/datos/DISTRITO.shp"

if (!file.exists(ruta_shp_distritos)) {
  stop(
    "No se encontró el shapefile distrital en '", ruta_shp_distritos, "'.\n",
    "Descárgalo del geoportal del INEI (https://ide.inei.gob.pe/, capa ",
    "'Límite Distrital') y colócalo en esa ruta exacta.\n",
    "PARTE 5 no puede ejecutarse sin este archivo -- si por ahora solo ",
    "necesitas el nivel conglomerado (PARTE 4), puedes comentar la PARTE 5 ",
    "y la PARTE 6 y correr el resto del script normalmente."
  )
}

distritos_sf <- st_read(ruta_shp_distritos, quiet = TRUE) %>% janitor::clean_names()

columna_ubigeo <- names(distritos_sf)[
  grepl("ubigeo|iddist|codigo", names(distritos_sf), ignore.case = TRUE)
][1]
if (is.na(columna_ubigeo)) {
  stop("No se identificó una columna de UBIGEO en el shapefile distrital. ",
       "Columnas disponibles:\n", paste(names(distritos_sf), collapse = ", "),
       "\nRenombra manualmente la columna correcta a 'ubigeo' y reintenta.")
}
cat("Columna UBIGEO detectada en el shapefile distrital:", columna_ubigeo, "\n")

distritos_sf <- distritos_sf %>%
  mutate(ubigeo6 = str_pad(as.character(.data[[columna_ubigeo]]), 6, "left", "0"))

# --- 5.3 Unir prevalencia con polígonos distritales -------------------------
distritos_obesidad <- distritos_sf %>% inner_join(prev_distrital, by = "ubigeo6")
cat("Distritos con geometría + prevalencia válida:", nrow(distritos_obesidad), "\n")

if (nrow(distritos_obesidad) < 10) {
  stop("Muy pocos distritos cruzaron con el shapefile. Verifica que el ",
       "formato de UBIGEO coincida (6 dígitos, con ceros a la izquierda) ",
       "en ambas fuentes: table(nchar(prev_distrital$ubigeo6)) vs ",
       "table(nchar(distritos_sf$ubigeo6)).")
}

# --- 5.4 Pesos espaciales por CONTIGÜIDAD (reina/queen) ---------------------
# A nivel de polígonos se usa contigüidad, no KNN -- es la práctica estándar
# para datos de área (y es también lo que hace ArcGIS por defecto en el
# paper de referencia para su análisis distrital).
vecinos_distrito_nb <- poly2nb(distritos_obesidad, queen = TRUE)

n_islas <- sum(card(vecinos_distrito_nb) == 0)
if (n_islas > 0) {
  cat(n_islas, "distrito(s) sin vecinos contiguos (islas) -- se manejan con",
      "zero.policy = TRUE, es decir se excluyen del cálculo de vecindad ",
      "pero permanecen en el mapa.\n")
}

pesos_w_distrito <- nb2listw(vecinos_distrito_nb, style = "W", zero.policy = TRUE)

# --- 5.5 Índice global de Moran (distrital) ---------------------------------
moran_global_distrital <- moran.test(distritos_obesidad$prev_obesidad,
                                     pesos_w_distrito, zero.policy = TRUE)
cat("\n--- Índice global de Moran (obesidad, distrital) ---\n")
print(moran_global_distrital)

moran_I_d <- unname(moran_global_distrital$estimate["Moran I statistic"])
moran_z_d <- unname(moran_global_distrital$statistic)
moran_p_d <- moran_global_distrital$p.value
cat("\nPara copiar al texto del artículo (nivel distrital):\n  ",
    sprintf("índice global de Moran %.6f, %s y z-score %.2f", moran_I_d,
            ifelse(moran_p_d < 0.001, "p < 0,001", paste0("p = ", round(moran_p_d, 3))),
            moran_z_d), "\n")

png("output/moran_scatterplot_distrital.png", width = 1600, height = 1600, res = 220)
moran.plot(distritos_obesidad$prev_obesidad, pesos_w_distrito, zero.policy = TRUE,
           xlab = "Prevalencia de obesidad (distrito)",
           ylab = "Rezago espacial (promedio de vecinos)",
           pch = 20, col = "#2c3e50", cex = 0.8,
           main = "Diagrama de dispersión de Moran -- obesidad (distrital)")
dev.off()

# --- 5.6 LISA distrital ------------------------------------------------------
lisa_dist <- localmoran(distritos_obesidad$prev_obesidad, pesos_w_distrito, zero.policy = TRUE)
distritos_obesidad <- distritos_obesidad %>%
  mutate(
    lisa_p_d   = lisa_dist[, "Pr(z != E(Ii))"],
    prev_z_d   = as.numeric(scale(prev_obesidad)),
    prev_lag_d = lag.listw(pesos_w_distrito, prev_obesidad, zero.policy = TRUE),
    lag_z_d    = as.numeric(scale(prev_lag_d)),
    cluster_lisa_d = case_when(
      lisa_p_d >= 0.05 ~ "No significativo",
      prev_z_d > 0 & lag_z_d > 0 ~ "Alto-Alto",
      prev_z_d < 0 & lag_z_d < 0 ~ "Bajo-Bajo",
      prev_z_d > 0 & lag_z_d < 0 ~ "Alto-Bajo (atípico)",
      prev_z_d < 0 & lag_z_d > 0 ~ "Bajo-Alto (atípico)",
      TRUE ~ "No significativo"
    ),
    cluster_lisa_d = factor(cluster_lisa_d, levels = names(paleta_lisa))
  )

# --- 5.7 Getis-Ord Gi* distrital --------------------------------------------
pesos_gi_distrito <- nb2listw(include.self(vecinos_distrito_nb), style = "B", zero.policy = TRUE)
gi_star_distrito  <- localG(distritos_obesidad$prev_obesidad, pesos_gi_distrito, zero.policy = TRUE)
distritos_obesidad <- distritos_obesidad %>%
  mutate(
    gi_z_d = as.numeric(gi_star_distrito),
    hotspot_d = case_when(
      gi_z_d >=  2.58 ~ "Punto caliente - 99% confianza",
      gi_z_d >=  1.96 ~ "Punto caliente - 95% confianza",
      gi_z_d >=  1.65 ~ "Punto caliente - 90% confianza",
      gi_z_d <= -2.58 ~ "Punto frío - 99% confianza",
      gi_z_d <= -1.96 ~ "Punto frío - 95% confianza",
      gi_z_d <= -1.65 ~ "Punto frío - 90% confianza",
      TRUE ~ "No significativo"
    ),
    hotspot_d = factor(hotspot_d, levels = names(paleta_gi))
  )

saveRDS(distritos_obesidad, "data/processed/distritos_analisis_espacial_obesidad.rds")

# --- 5.8 Mapas coropléticos (Panel C y D, nivel distrital) ------------------
mapa_C_lisa_dist <- ggplot() +
  { if (!is.null(peru_departamentos))
    geom_sf(data = peru_departamentos, fill = NA, color = "grey50", linewidth = 0.3) } +
  geom_sf(data = distritos_obesidad, aes(fill = cluster_lisa_d), color = NA) +
  scale_fill_manual(values = paleta_lisa, drop = FALSE, name = NULL) +
  labs(title = "C. Conglomerados distritales de obesidad (I de Moran local)",
       subtitle = "Análisis exploratorio a nivel distrital, ENDES 2022") +
  guides(fill = guide_legend(nrow = 2)) +
  capa_norte_escala() +
  tema_mapa_paper()

mapa_D_gi_dist <- ggplot() +
  { if (!is.null(peru_departamentos))
    geom_sf(data = peru_departamentos, fill = NA, color = "grey50", linewidth = 0.3) } +
  geom_sf(data = distritos_obesidad, aes(fill = hotspot_d), color = NA) +
  scale_fill_manual(values = paleta_gi, drop = FALSE, name = NULL) +
  labs(title = "D. Puntos calientes distritales (Gi* de Getis-Ord)",
       subtitle = "Análisis exploratorio a nivel distrital, ENDES 2022") +
  guides(fill = guide_legend(nrow = 3)) +
  capa_norte_escala() +
  tema_mapa_paper()

ggsave("output/mapaC_lisa_distrital_obesidad.png", mapa_C_lisa_dist, width = 8, height = 10, dpi = 300)
ggsave("output/mapaD_gi_distrital_obesidad.png",   mapa_D_gi_dist,   width = 8, height = 10, dpi = 300)

# =============================================================================
# PARTE 6. FIGURA 1 COMBINADA (A + B + C + D) -- VERSIÓN CORREGIDA
# =============================================================================

cat("\n=====================================================\n")
cat("PARTE 6: Ensamblando Figura 1 (A-D)\n")
cat("=====================================================\n")

# Títulos más cortos (los largos + subtítulo empujan el panel y se aplastan)
mapa_A_lisa_congl <- mapa_A_lisa_congl +
  labs(title = "A. LISA -- conglomerado", subtitle = NULL)
mapa_B_gi_congl <- mapa_B_gi_congl +
  labs(title = "B. Gi* -- conglomerado", subtitle = NULL)
mapa_C_lisa_dist <- mapa_C_lisa_dist +
  labs(title = "C. LISA -- distrital (exploratorio)", subtitle = NULL)
mapa_D_gi_dist <- mapa_D_gi_dist +
  labs(title = "D. Gi* -- distrital (exploratorio)", subtitle = NULL)

figura1 <- (mapa_A_lisa_congl + mapa_B_gi_congl) /
  (mapa_C_lisa_dist  + mapa_D_gi_dist) +
  plot_layout(guides = "collect") +          # <- fusiona las 4 leyendas en UNA
  plot_annotation(
    title = "Figura 1. Análisis espacial de la obesidad en adultos peruanos, ENDES 2022",
    caption = paste0(
      "A. LISA nivel conglomerado. B. Gi* nivel conglomerado.\n",
      "C. LISA distrital (exploratorio). D. Gi* distrital (exploratorio)."
    ),
    theme = theme(
      plot.title   = element_text(face = "bold", size = 14, hjust = 0.5),
      plot.caption = element_text(size = 8, hjust = 0)
    )
  ) &
  theme(legend.position = "bottom",
        legend.box = "vertical",
        legend.key.size = unit(0.4, "cm"),
        legend.text  = element_text(size = 7))

# Perú es angosto y alto: dale MUCHA más altura que ancho, no un cuadrado.
ggsave("output/Figura1_panel_completo_obesidad.png", figura1,
       width = 10, height = 20, dpi = 350, limitsize = FALSE)

# NO uses print(figura1) para juzgar el resultado -- el panel de gráficos de
# RStudio es chico y aplasta el layout igual que en tu captura. Abre siempre
# el PNG guardado en output/ para ver el resultado real.