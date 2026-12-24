# Heridos y fallecidos en siniestros viales por zona (ZAT), Bogotá 2019 a 2023
# Modelos de conteo: Poisson, binomial negativa y versiones infladas en ceros
# Autores: Andrés David Pérez Yela y Deisy Daniela Usamag
# Curso Estadística Aplicada al Transporte, Universidad Nacional de Colombia, 2026-1

library(ggplot2)
library(dplyr)
library(tidyr)
library(MASS)       # glm.nb
library(pscl)       # zeroinfl, vuong
library(lmtest)     # lrtest
library(AER)        # dispersiontest
library(corrplot)
library(openxlsx)

# Carpeta de trabajo: la de este archivo. Los datos van en datos/ (ver README)
dir.create("graficos", showWarnings = FALSE)
datos <- read.csv("datos/siniestros_por_zona.csv", sep = ";", encoding = "UTF-8")

# ----- Variables dependientes -----
vars_y <- c("Injured_Older", "Injured_Child", "Older_Fatalities")

# ----- Variables explicativas (13) -----
# Se dejaron por fuera las muy correlacionadas entre sí (más de 0,7) y las que no aportaban

# Bloque 1: Infraestructura vehicular
bloque_vehicular   <- c("Collector_Street_km")

# Bloque 2: Transporte público
bloque_transpub    <- c("BRT_Station",
                        "Bus_Network_km")

# Bloque 3: Infraestructura de protección
bloque_proteccion  <- c("Sidewalk_m2",
                        "Preferred_Lane_km",
                        "Signalized_Int")

# Bloque 4: Control y vigilancia
bloque_vigilancia  <- c("Photo_Ticket",
                        "Speed_Camera")

# Bloque 5: Generadores de viajes
bloque_generadores <- c("School",
                        "Park_m2",
                        "EPS_Main")

# Bloque 6: Zonas de conflicto modal
bloque_conflicto   <- c("Freight_Zone")

# Bloque 7: Escala / Demografía
bloque_escala      <- c("Population")

# Conjunto completo: 13 variables
vars_x <- c(bloque_vehicular, bloque_transpub, bloque_proteccion,
            bloque_vigilancia, bloque_generadores, bloque_conflicto,
            bloque_escala)

cat("Variables explicativas (", length(vars_x), "):", paste(vars_x, collapse=", "), "\n")

# Lado derecho de la fórmula para la parte conteo
lado_derecho_conteo <- paste(vars_x, collapse = " + ")

# ----- Componente inflado en ceros -----
# Solo Population como predictor de cero estructural.
# Esto elimina la singularidad numérica que generaba NaN en errores estándar.
vars_inflacion <- c("Population")
lado_derecho_inflacion <- paste(vars_inflacion, collapse = " + ")

# Funciones auxiliares
construir_formula <- function(y) {
  as.formula(paste0(y, " ~ ", lado_derecho_conteo))
}

construir_formula_zi <- function(y) {
  as.formula(paste0(y, " ~ ", lado_derecho_conteo, " | ", lado_derecho_inflacion))
}

# Crear libro de Excel para exportar
libro <- createWorkbook()


# ==============================================================================
# SECCIÓN 1 - ESTADÍSTICA DESCRIPTIVA
# ==============================================================================

cat("\n========== SECCIÓN 1: ESTADÍSTICA DESCRIPTIVA ==========\n")

# --- 1.1 Tabla descriptiva completa ---
# Para cada variable calcula: media, mediana, desviación estándar,
# varianza, mínimo, máximo, y porcentaje de ceros
estadisticos_desc <- function(x) {
  c(Media     = round(mean(x, na.rm = TRUE), 4),
    Mediana   = round(median(x, na.rm = TRUE), 4),
    Desv_Est  = round(sd(x, na.rm = TRUE), 4),
    Varianza  = round(var(x, na.rm = TRUE), 4),
    Minimo    = round(min(x, na.rm = TRUE), 4),
    Maximo    = round(max(x, na.rm = TRUE), 4),
    Pct_Ceros = round(mean(x == 0, na.rm = TRUE) * 100, 2))
}

tabla_desc <- as.data.frame(t(sapply(datos[, c(vars_y, vars_x)], estadisticos_desc)))
tabla_desc$Variable <- rownames(tabla_desc)
tabla_desc <- tabla_desc[, c("Variable", "Media", "Mediana", "Desv_Est",
                             "Varianza", "Minimo", "Maximo", "Pct_Ceros")]
print(tabla_desc)

addWorksheet(libro, "Descriptiva")
writeData(libro, "Descriptiva", tabla_desc)

# --- 1.2 Diagnóstico de dispersión para variables Y ---
# La razón Varianza/Media (V/M) indica si hay sobredispersión:
#   V/M = 1 -> Poisson funciona bien (equidispersión)
#   V/M > 1 -> Sobredispersión -> necesitamos NB
dispersion <- data.frame(
  Variable     = vars_y,
  Media        = round(sapply(datos[, vars_y], mean), 4),
  Varianza     = round(sapply(datos[, vars_y], var), 4),
  Razon_V_M    = round(sapply(datos[, vars_y], function(x) var(x)/mean(x)), 3),
  Pct_Ceros    = round(sapply(datos[, vars_y], function(x) mean(x == 0) * 100), 2)
)
print(dispersion)

addWorksheet(libro, "Dispersion_Y")
writeData(libro, "Dispersion_Y", dispersion)

# --- 1.3 Porcentaje de ceros por año ---
# ¿En qué porcentaje de zonas hubo CERO accidentes cada año?
ceros_anio <- datos %>%
  group_by(Year) %>%
  summarise(across(all_of(vars_y),
                   ~ round(mean(. == 0) * 100, 2),
                   .names = "Ceros_{.col}"),
            .groups = "drop")
print(ceros_anio)

addWorksheet(libro, "Ceros_por_Anio")
writeData(libro, "Ceros_por_Anio", ceros_anio)

# --- 1.4 Histogramas ---
# Gráfico de barras para ver cómo se distribuye cada variable Y
for (v in vars_y) {
  p <- ggplot(datos, aes(x = .data[[v]])) +
    geom_histogram(bins = 30, fill = "#1A4F8A", color = "white", alpha = 0.85) +
    labs(
      title    = paste("Distribución de", v),
      subtitle = paste0("Media = ", round(mean(datos[[v]]), 3),
                        "  |  Var = ", round(var(datos[[v]]), 3),
                        "  |  V/M = ", round(var(datos[[v]])/mean(datos[[v]]), 2),
                        "  |  % Ceros = ", round(mean(datos[[v]] == 0) * 100, 1), "%"),
      x = v, y = "Frecuencia"
    ) +
    theme_minimal(base_size = 12)
  ggsave(paste0("graficos/histograma_", v, ".png"), p, width = 8, height = 5, dpi = 150)
}

# --- 1.5 Matriz de correlación entre variables X ---
# ¿Hay variables explicativas que estén muy correlacionadas entre sí?
mat_cor <- cor(datos[, vars_x], use = "complete.obs")
png("graficos/correlacion.png", width = 1200, height = 1000, res = 150)
corrplot(mat_cor,
         method = "color", type = "upper",
         tl.cex = 0.55, tl.col = "black",
         col = colorRampPalette(c("#D73027", "white", "#1A4F8A"))(200),
         title = "Correlación - Variables explicativas",
         mar = c(0, 0, 1.5, 0))
dev.off()

# --- 1.6 Correlación Spearman entre cada X y cada Y ---
# ¿Qué tan asociada está cada variable explicativa con cada tipo de accidente?
cor_xy <- sapply(vars_x, function(x) {
  sapply(vars_y, function(y) {
    round(cor(datos[[x]], datos[[y]], method = "spearman", use = "complete.obs"), 4)
  })
})
cor_xy <- as.data.frame(t(cor_xy))
colnames(cor_xy) <- vars_y
cor_xy$Variable <- rownames(cor_xy)
cor_xy <- cor_xy[, c("Variable", vars_y)]

addWorksheet(libro, "Correlacion_Spearman")
writeData(libro, "Correlacion_Spearman", cor_xy)


# ==============================================================================
# FUNCIONES AUXILIARES PARA EXTRACCIÓN DE RESULTADOS
# ==============================================================================

# --- Función: Extraer coeficientes, Razón de Tasas e intervalos de confianza ---
# Razón de Tasas (RT) = exp(coeficiente)
#   RT > 1: donde la variable es mayor hay más heridos
#   RT < 1: donde la variable es mayor hay menos heridos
#   Es una asociación, no prueba causa. Las cámaras, por ejemplo,
#   se instalan donde ya había siniestros
extraer_coefs <- function(modelo, nombre_modelo) {
  s <- summary(modelo)
  
  # Para modelos zero-inflated: extraer parte count y parte inflada por separado
  if ("zeroinfl" %in% class(modelo)) {
    cf_conteo <- s$coefficients$count
    cf_ceros  <- s$coefficients$zero
    
    res_conteo <- data.frame(
      Modelo     = nombre_modelo,
      Componente = "Conteo",
      Variable   = rownames(cf_conteo),
      Coef       = round(cf_conteo[, "Estimate"], 6),
      Error_Est  = round(cf_conteo[, "Std. Error"], 6),
      Valor_z    = round(cf_conteo[, "z value"], 4),
      Valor_p    = round(cf_conteo[, "Pr(>|z|)"], 6),
      Razon_Tasas = round(exp(cf_conteo[, "Estimate"]), 4),
      RT_IC_inf  = round(exp(cf_conteo[, "Estimate"] - 1.96 * cf_conteo[, "Std. Error"]), 4),
      RT_IC_sup  = round(exp(cf_conteo[, "Estimate"] + 1.96 * cf_conteo[, "Std. Error"]), 4),
      Signif     = ifelse(cf_conteo[, "Pr(>|z|)"] < 0.001, "***",
                          ifelse(cf_conteo[, "Pr(>|z|)"] < 0.01, "**",
                                 ifelse(cf_conteo[, "Pr(>|z|)"] < 0.05, "*",
                                        ifelse(cf_conteo[, "Pr(>|z|)"] < 0.1, ".", "")))),
      row.names = NULL
    )
    
    res_ceros <- data.frame(
      Modelo     = nombre_modelo,
      Componente = "Inflacion_Ceros",
      Variable   = rownames(cf_ceros),
      Coef       = round(cf_ceros[, "Estimate"], 6),
      Error_Est  = round(cf_ceros[, "Std. Error"], 6),
      Valor_z    = round(cf_ceros[, "z value"], 4),
      Valor_p    = round(cf_ceros[, "Pr(>|z|)"], 6),
      Razon_Tasas = round(exp(cf_ceros[, "Estimate"]), 4),
      RT_IC_inf  = round(exp(cf_ceros[, "Estimate"] - 1.96 * cf_ceros[, "Std. Error"]), 4),
      RT_IC_sup  = round(exp(cf_ceros[, "Estimate"] + 1.96 * cf_ceros[, "Std. Error"]), 4),
      Signif     = ifelse(cf_ceros[, "Pr(>|z|)"] < 0.001, "***",
                          ifelse(cf_ceros[, "Pr(>|z|)"] < 0.01, "**",
                                 ifelse(cf_ceros[, "Pr(>|z|)"] < 0.05, "*",
                                        ifelse(cf_ceros[, "Pr(>|z|)"] < 0.1, ".", "")))),
      row.names = NULL
    )
    
    return(rbind(res_conteo, res_ceros))
  }
  
  # Para Poisson / Binomial Negativa (modelos sin componente inflado)
  cf <- coef(s)
  res <- data.frame(
    Modelo     = nombre_modelo,
    Componente = "Conteo",
    Variable   = rownames(cf),
    Coef       = round(cf[, 1], 6),
    Error_Est  = round(cf[, 2], 6),
    Valor_z    = round(cf[, 3], 4),
    Valor_p    = round(cf[, 4], 6),
    Razon_Tasas = round(exp(cf[, 1]), 4),
    RT_IC_inf  = round(exp(cf[, 1] - 1.96 * cf[, 2]), 4),
    RT_IC_sup  = round(exp(cf[, 1] + 1.96 * cf[, 2]), 4),
    Signif     = ifelse(cf[, 4] < 0.001, "***",
                        ifelse(cf[, 4] < 0.01, "**",
                               ifelse(cf[, 4] < 0.05, "*",
                                      ifelse(cf[, 4] < 0.1, ".", "")))),
    row.names = NULL
  )
  return(res)
}

# --- Función: Calcular elasticidades ---
# Elasticidad = β x media_X
# Mide: si X aumenta 1%, ¿cuánto % cambia Y?
calcular_elasticidades <- function(modelo, datos, vars_x, nombre_modelo) {
  if ("zeroinfl" %in% class(modelo)) {
    betas <- coef(modelo, "count")
  } else {
    betas <- coef(modelo)
  }
  
  # Solo variables X (excluir intercepto)
  betas_x <- betas[names(betas) %in% vars_x]
  medias   <- colMeans(datos[, names(betas_x), drop = FALSE])
  
  data.frame(
    Modelo      = nombre_modelo,
    Variable    = names(betas_x),
    Beta        = round(betas_x, 6),
    Media_X     = round(medias, 4),
    Elasticidad = round(betas_x * medias, 6),
    row.names   = NULL
  )
}

# --- Función: Métricas de ajuste del modelo ---
# LogLik = qué tan bien el modelo explica los datos (más alto = mejor)
# AIC/BIC = calidad del modelo penalizando complejidad (más bajo = mejor)
metricas_ajuste <- function(modelo, nombre_modelo, n_obs) {
  ll  <- logLik(modelo)
  k   <- attr(ll, "df")
  aic <- AIC(modelo)
  bic <- BIC(modelo)
  
  data.frame(
    Modelo       = nombre_modelo,
    LogLik       = round(as.numeric(ll), 2),
    Parametros   = k,
    AIC          = round(aic, 2),
    BIC          = round(bic, 2),
    N            = n_obs
  )
}


# ==============================================================================
# SECCIÓN 2 - INJURED_OLDER (Adultos mayores heridos): CADENA COMPLETA
# ==============================================================================

cat("\n========== SECCIÓN 2: ADULTOS MAYORES HERIDOS ==========\n")

# Construir fórmulas
f_adulto    <- construir_formula("Injured_Older")
f_adulto_zi <- construir_formula_zi("Injured_Older")

# --- 2A. Modelo Poisson ---
# El más básico. Asume que media = varianza (equidispersión)
cat("\n--- 2A. Poisson ---\n")
pois_adulto <- glm(f_adulto, data = datos, family = poisson)
summary(pois_adulto)

coefs_pois_adulto <- extraer_coefs(pois_adulto, "Poisson_Heridos_Adulto")
elast_pois_adulto <- calcular_elasticidades(pois_adulto, datos, vars_x, "Poisson_Heridos_Adulto")
ajuste_pois_adulto <- metricas_ajuste(pois_adulto, "Poisson_Heridos_Adulto", nrow(datos))

# Test de sobredispersión (Cameron & Trivedi)
# Si p < 0.05 -> hay sobredispersión -> Poisson NO es adecuado
cat("\nTest de sobredispersión (Cameron & Trivedi):\n")
test_disp_adulto <- dispersiontest(pois_adulto, trafo = 1)
print(test_disp_adulto)

# --- 2B. Modelo Binomial Negativa (NB) ---
# Agrega un parámetro theta que absorbe la sobredispersión
# Varianza = media + media²/theta (puede ser mayor que la media)
cat("\n--- 2B. Binomial Negativa ---\n")
nb_adulto <- glm.nb(f_adulto, data = datos)
summary(nb_adulto)

cat("\nParámetro theta (1/alpha):", nb_adulto$theta, "\n")
cat("Alpha (dispersión):", round(1/nb_adulto$theta, 4), "\n")

coefs_nb_adulto <- extraer_coefs(nb_adulto, "BN_Heridos_Adulto")
elast_nb_adulto <- calcular_elasticidades(nb_adulto, datos, vars_x, "BN_Heridos_Adulto")
ajuste_nb_adulto <- metricas_ajuste(nb_adulto, "BN_Heridos_Adulto", nrow(datos))

# Test de razón de verosimilitud: ¿NB es mejor que Poisson?
# Si p < 0.05 -> sí, NB es significativamente mejor
cat("\nPrueba de Razón de Verosimilitud - Poisson vs NB:\n")
lrt_pois_nb_adulto <- lrtest(pois_adulto, nb_adulto)
print(lrt_pois_nb_adulto)

# --- 2C. Modelo ZIP (Poisson Inflado en Ceros) ---
# Mezcla dos procesos:
#   1. ¿La zona puede tener accidentes? (parte inflada -> logístico)
#   2. Si sí puede, ¿cuántos? (parte count -> Poisson)
cat("\n--- 2C. ZIP (Poisson Inflado en Ceros) ---\n")
zip_adulto <- zeroinfl(f_adulto_zi, data = datos, dist = "poisson")
summary(zip_adulto)

coefs_zip_adulto <- extraer_coefs(zip_adulto, "ZIP_Heridos_Adulto")
elast_zip_adulto <- calcular_elasticidades(zip_adulto, datos, vars_x, "ZIP_Heridos_Adulto")
ajuste_zip_adulto <- metricas_ajuste(zip_adulto, "ZIP_Heridos_Adulto", nrow(datos))

# --- 2D. Modelo ZINB (Binomial Negativa Inflada en Ceros) ---
# Lo mismo que ZIP pero la parte count usa Binomial Negativa
# Maneja sobredispersión Y exceso de ceros al mismo tiempo
cat("\n--- 2D. ZINB (Binomial Negativa Inflada en Ceros) ---\n")
zinb_adulto <- zeroinfl(f_adulto_zi, data = datos, dist = "negbin")
summary(zinb_adulto)

coefs_zinb_adulto <- extraer_coefs(zinb_adulto, "ZINB_Heridos_Adulto")
elast_zinb_adulto <- calcular_elasticidades(zinb_adulto, datos, vars_x, "ZINB_Heridos_Adulto")
ajuste_zinb_adulto <- metricas_ajuste(zinb_adulto, "ZINB_Heridos_Adulto", nrow(datos))

# --- 2E. Tests de Vuong ---
# Compara si el modelo inflado es mejor que el no inflado
# Si p < 0.05 -> el modelo inflado es significativamente mejor
cat("\n--- Test de Vuong: ZIP vs Poisson ---\n")
vuong_zip_adulto <- vuong(zip_adulto, pois_adulto)
print(vuong_zip_adulto)

cat("\n--- Test de Vuong: ZINB vs NB ---\n")
vuong_zinb_adulto <- vuong(zinb_adulto, nb_adulto)
print(vuong_zinb_adulto)

# Juntar resultados de los 4 modelos
coefs_todos_adulto <- rbind(coefs_pois_adulto, coefs_nb_adulto,
                            coefs_zip_adulto, coefs_zinb_adulto)
elast_todos_adulto <- rbind(elast_pois_adulto, elast_nb_adulto,
                            elast_zip_adulto, elast_zinb_adulto)
ajuste_todos_adulto <- rbind(ajuste_pois_adulto, ajuste_nb_adulto,
                             ajuste_zip_adulto, ajuste_zinb_adulto)

addWorksheet(libro, "Coefs_Heridos_Adulto")
writeData(libro, "Coefs_Heridos_Adulto", coefs_todos_adulto)

addWorksheet(libro, "Elast_Heridos_Adulto")
writeData(libro, "Elast_Heridos_Adulto", elast_todos_adulto)

addWorksheet(libro, "Ajuste_Heridos_Adulto")
writeData(libro, "Ajuste_Heridos_Adulto", ajuste_todos_adulto)


# ==============================================================================
# SECCIÓN 3 - INJURED_CHILD (Niños heridos): CADENA COMPLETA
# ==============================================================================

cat("\n========== SECCIÓN 3: NIÑOS HERIDOS ==========\n")

f_nino    <- construir_formula("Injured_Child")
f_nino_zi <- construir_formula_zi("Injured_Child")

# --- 3A. Poisson ---
cat("\n--- 3A. Poisson ---\n")
pois_nino <- glm(f_nino, data = datos, family = poisson)
summary(pois_nino)

coefs_pois_nino <- extraer_coefs(pois_nino, "Poisson_Heridos_Nino")
elast_pois_nino <- calcular_elasticidades(pois_nino, datos, vars_x, "Poisson_Heridos_Nino")
ajuste_pois_nino <- metricas_ajuste(pois_nino, "Poisson_Heridos_Nino", nrow(datos))

cat("\nTest de sobredispersión:\n")
test_disp_nino <- dispersiontest(pois_nino, trafo = 1)
print(test_disp_nino)

# --- 3B. Binomial Negativa ---
cat("\n--- 3B. Binomial Negativa ---\n")
nb_nino <- glm.nb(f_nino, data = datos)
summary(nb_nino)

cat("\nTheta:", nb_nino$theta, "| Alpha:", round(1/nb_nino$theta, 4), "\n")

coefs_nb_nino <- extraer_coefs(nb_nino, "BN_Heridos_Nino")
elast_nb_nino <- calcular_elasticidades(nb_nino, datos, vars_x, "BN_Heridos_Nino")
ajuste_nb_nino <- metricas_ajuste(nb_nino, "BN_Heridos_Nino", nrow(datos))

cat("\nPrueba de Razón de Verosimilitud - Poisson vs NB:\n")
lrt_pois_nb_nino <- lrtest(pois_nino, nb_nino)
print(lrt_pois_nb_nino)

# --- 3C. ZIP ---
cat("\n--- 3C. ZIP ---\n")
zip_nino <- zeroinfl(f_nino_zi, data = datos, dist = "poisson")
summary(zip_nino)

coefs_zip_nino <- extraer_coefs(zip_nino, "ZIP_Heridos_Nino")
elast_zip_nino <- calcular_elasticidades(zip_nino, datos, vars_x, "ZIP_Heridos_Nino")
ajuste_zip_nino <- metricas_ajuste(zip_nino, "ZIP_Heridos_Nino", nrow(datos))

# --- 3D. ZINB ---
cat("\n--- 3D. ZINB ---\n")
zinb_nino <- zeroinfl(f_nino_zi, data = datos, dist = "negbin")
summary(zinb_nino)

coefs_zinb_nino <- extraer_coefs(zinb_nino, "ZINB_Heridos_Nino")
elast_zinb_nino <- calcular_elasticidades(zinb_nino, datos, vars_x, "ZINB_Heridos_Nino")
ajuste_zinb_nino <- metricas_ajuste(zinb_nino, "ZINB_Heridos_Nino", nrow(datos))

# --- 3E. Tests de Vuong ---
cat("\n--- Test de Vuong: ZIP vs Poisson ---\n")
vuong_zip_nino <- vuong(zip_nino, pois_nino)
print(vuong_zip_nino)

cat("\n--- Test de Vuong: ZINB vs NB ---\n")
vuong_zinb_nino <- vuong(zinb_nino, nb_nino)
print(vuong_zinb_nino)

# Juntar resultados
coefs_todos_nino <- rbind(coefs_pois_nino, coefs_nb_nino,
                          coefs_zip_nino, coefs_zinb_nino)
elast_todos_nino <- rbind(elast_pois_nino, elast_nb_nino,
                          elast_zip_nino, elast_zinb_nino)
ajuste_todos_nino <- rbind(ajuste_pois_nino, ajuste_nb_nino,
                           ajuste_zip_nino, ajuste_zinb_nino)

addWorksheet(libro, "Coefs_Heridos_Nino")
writeData(libro, "Coefs_Heridos_Nino", coefs_todos_nino)

addWorksheet(libro, "Elast_Heridos_Nino")
writeData(libro, "Elast_Heridos_Nino", elast_todos_nino)

addWorksheet(libro, "Ajuste_Heridos_Nino")
writeData(libro, "Ajuste_Heridos_Nino", ajuste_todos_nino)


# ==============================================================================
# SECCIÓN 4 - OLDER_FATALITIES (Adultos mayores fallecidos): CADENA COMPLETA
# ==============================================================================

cat("\n========== SECCIÓN 4: ADULTOS MAYORES FALLECIDOS ==========\n")

f_fallec    <- construir_formula("Older_Fatalities")
f_fallec_zi <- construir_formula_zi("Older_Fatalities")

# --- 4A. Poisson (referencia) ---
cat("\n--- 4A. Poisson (referencia) ---\n")
pois_fallec <- glm(f_fallec, data = datos, family = poisson)
summary(pois_fallec)

coefs_pois_fallec <- extraer_coefs(pois_fallec, "Poisson_Fallec_Adulto")
ajuste_pois_fallec <- metricas_ajuste(pois_fallec, "Poisson_Fallec_Adulto", nrow(datos))

cat("\nTest de sobredispersión:\n")
test_disp_fallec <- dispersiontest(pois_fallec, trafo = 1)
print(test_disp_fallec)

# --- 4B. Binomial Negativa (referencia) ---
cat("\n--- 4B. Binomial Negativa (referencia) ---\n")
nb_fallec <- glm.nb(f_fallec, data = datos)
summary(nb_fallec)

coefs_nb_fallec <- extraer_coefs(nb_fallec, "BN_Fallec_Adulto")
ajuste_nb_fallec <- metricas_ajuste(nb_fallec, "BN_Fallec_Adulto", nrow(datos))

cat("\nPrueba de Razón de Verosimilitud - Poisson vs NB:\n")
lrt_pois_nb_fallec <- lrtest(pois_fallec, nb_fallec)
print(lrt_pois_nb_fallec)

# --- 4C. ZIP ---
cat("\n--- 4C. ZIP ---\n")
zip_fallec <- zeroinfl(f_fallec_zi, data = datos, dist = "poisson")
summary(zip_fallec)

coefs_zip_fallec <- extraer_coefs(zip_fallec, "ZIP_Fallec_Adulto")
elast_zip_fallec <- calcular_elasticidades(zip_fallec, datos, vars_x, "ZIP_Fallec_Adulto")
ajuste_zip_fallec <- metricas_ajuste(zip_fallec, "ZIP_Fallec_Adulto", nrow(datos))

# --- 4D. ZINB ---
cat("\n--- 4D. ZINB ---\n")
zinb_fallec <- zeroinfl(f_fallec_zi, data = datos, dist = "negbin")
summary(zinb_fallec)

coefs_zinb_fallec <- extraer_coefs(zinb_fallec, "ZINB_Fallec_Adulto")
elast_zinb_fallec <- calcular_elasticidades(zinb_fallec, datos, vars_x, "ZINB_Fallec_Adulto")
ajuste_zinb_fallec <- metricas_ajuste(zinb_fallec, "ZINB_Fallec_Adulto", nrow(datos))

# Tests de Vuong
cat("\n--- Test de Vuong: ZIP vs Poisson ---\n")
vuong_zip_fallec <- vuong(zip_fallec, pois_fallec)
print(vuong_zip_fallec)

cat("\n--- Test de Vuong: ZINB vs NB ---\n")
vuong_zinb_fallec <- vuong(zinb_fallec, nb_fallec)
print(vuong_zinb_fallec)

# Juntar resultados
coefs_todos_fallec <- rbind(coefs_pois_fallec, coefs_nb_fallec,
                            coefs_zip_fallec, coefs_zinb_fallec)
elast_todos_fallec <- rbind(elast_zip_fallec, elast_zinb_fallec)
ajuste_todos_fallec <- rbind(ajuste_pois_fallec, ajuste_nb_fallec,
                             ajuste_zip_fallec, ajuste_zinb_fallec)

addWorksheet(libro, "Coefs_Fallec_Adulto")
writeData(libro, "Coefs_Fallec_Adulto", coefs_todos_fallec)

addWorksheet(libro, "Elast_Fallec_Adulto")
writeData(libro, "Elast_Fallec_Adulto", elast_todos_fallec)

addWorksheet(libro, "Ajuste_Fallec_Adulto")
writeData(libro, "Ajuste_Fallec_Adulto", ajuste_todos_fallec)


# ==============================================================================
# SECCIÓN 5 - COMPARACIÓN GLOBAL DE MODELOS
# ==============================================================================

cat("\n========== SECCIÓN 5: COMPARACIÓN GLOBAL ==========\n")

# --- 5.1 Tabla de ajuste global (los 12 modelos juntos) ---
ajuste_global <- rbind(
  ajuste_todos_adulto,
  ajuste_todos_nino,
  ajuste_todos_fallec
)

ajuste_global$Var_Dep <- c(
  rep("Heridos_Adulto_Mayor", 4),
  rep("Heridos_Ninos", 4),
  rep("Fallecidos_Adulto_Mayor", 4)
)
ajuste_global <- ajuste_global[, c("Var_Dep", "Modelo", "LogLik",
                                   "Parametros", "AIC", "BIC", "N")]
print(ajuste_global)

addWorksheet(libro, "Comparacion_Global")
writeData(libro, "Comparacion_Global", ajuste_global)

# --- 5.2 Resultados del test de sobredispersión ---
sobredisp <- data.frame(
  Variable    = c("Heridos_Adulto_Mayor", "Heridos_Ninos", "Fallecidos_Adulto_Mayor"),
  Estadistico = round(c(test_disp_adulto$statistic,
                        test_disp_nino$statistic,
                        test_disp_fallec$statistic), 4),
  Valor_p     = c(test_disp_adulto$p.value,
                  test_disp_nino$p.value,
                  test_disp_fallec$p.value),
  Resultado   = ifelse(
    c(test_disp_adulto$p.value, test_disp_nino$p.value, test_disp_fallec$p.value) < 0.05,
    "Sobredispersión significativa",
    "No se rechaza equidispersión"
  )
)
print(sobredisp)

addWorksheet(libro, "Tests_Sobredispersion")
writeData(libro, "Tests_Sobredispersion", sobredisp)

# --- 5.3 Pruebas de razón de verosimilitud: Poisson vs NB ---
lrt_resumen <- data.frame(
  Variable  = c("Heridos_Adulto_Mayor", "Heridos_Ninos", "Fallecidos_Adulto_Mayor"),
  Chi2      = round(c(lrt_pois_nb_adulto$Chisq[2],
                      lrt_pois_nb_nino$Chisq[2],
                      lrt_pois_nb_fallec$Chisq[2]), 2),
  Valor_p   = c(lrt_pois_nb_adulto[2, "Pr(>Chisq)"],
                lrt_pois_nb_nino[2, "Pr(>Chisq)"],
                lrt_pois_nb_fallec[2, "Pr(>Chisq)"]),
  Resultado = NA
)
lrt_resumen$Resultado <- ifelse(lrt_resumen$Valor_p < 0.05,
                                "BN mejor que Poisson", "Sin diferencia")
print(lrt_resumen)

addWorksheet(libro, "LRT_Poisson_vs_BN")
writeData(libro, "LRT_Poisson_vs_BN", lrt_resumen)

# --- 5.4 Parámetros de dispersión (alpha) de los modelos NB ---
# Theta grande -> poca sobredispersión (se acerca a Poisson)
# Alpha = 1/theta: alpha grande -> mucha sobredispersión
alpha_resumen <- data.frame(
  Variable = c("Heridos_Adulto_Mayor", "Heridos_Ninos", "Fallecidos_Adulto_Mayor"),
  Theta    = round(c(nb_adulto$theta, nb_nino$theta, nb_fallec$theta), 4),
  Alpha    = round(c(1/nb_adulto$theta, 1/nb_nino$theta, 1/nb_fallec$theta), 4)
)
print(alpha_resumen)

addWorksheet(libro, "Parametro_Alpha")
writeData(libro, "Parametro_Alpha", alpha_resumen)

# --- 5.5 Variables significativas del mejor modelo de cada Y, lado a lado ---
crear_tabla_signif <- function(coefs_df, modelo_nombre) {
  resultado <- coefs_df %>%
    filter(Modelo == modelo_nombre,
           Componente == "Conteo",
           Variable != "(Intercept)",
           !is.na(Valor_p),
           Valor_p < 0.05) %>%
    dplyr::select(Variable, Coef, Razon_Tasas, Valor_p, Signif) %>%
    arrange(Valor_p)
  return(resultado)
}

signif_adulto <- crear_tabla_signif(coefs_todos_adulto, "BN_Heridos_Adulto")
signif_adulto$Var_Dep <- "Heridos_Adulto_Mayor"

signif_nino <- crear_tabla_signif(coefs_todos_nino, "ZINB_Heridos_Nino")
signif_nino$Var_Dep <- "Heridos_Ninos"

# ZINB de fatalidades tiene NaN en varios errores estándar -> usar NB
signif_fallec <- crear_tabla_signif(coefs_todos_fallec, "BN_Fallec_Adulto")
signif_fallec$Var_Dep <- "Fallecidos_Adulto_Mayor"

signif_comparacion <- rbind(signif_adulto, signif_nino, signif_fallec)

addWorksheet(libro, "Significativas_Comparadas")
writeData(libro, "Significativas_Comparadas", signif_comparacion)

# ==============================================================================
# SECCIÓN 6 - GRÁFICOS DE RAZÓN DE TASAS (Rate Ratios)
# ==============================================================================

cat("\n========== SECCIÓN 6: GRÁFICOS ==========\n")

# Nombres para las gráficas
nombres_x <- c(
  Collector_Street_km = "Vía colectora (km)", BRT_Station = "Estaciones de TransMilenio",
  Bus_Network_km = "Red de buses (km)", Sidewalk_m2 = "Andén (m2)",
  Preferred_Lane_km = "Carril preferencial (km)", Signalized_Int = "Intersecciones con semáforo",
  Photo_Ticket = "Cámaras salvavidas", Speed_Camera = "Control de velocidad",
  School = "Colegios", Park_m2 = "Parques (m2)", EPS_Main = "Oficinas principales de EPS",
  Freight_Zone = "Zonas de cargue y descargue", Population = "Población"
)

# Función para graficar Razón de Tasas con intervalos de confianza
graficar_rt <- function(coefs_df, modelo_nombre, titulo) {
  datos_graf <- coefs_df %>%
    filter(Modelo == modelo_nombre,
           Componente == "Conteo",
           !Variable %in% c("(Intercept)", "Log(theta)")) %>%
    mutate(Variable = nombres_x[Variable],
           Variable = reorder(Variable, Razon_Tasas))
  
  ggplot(datos_graf, aes(x = Variable, y = Razon_Tasas)) +
    geom_point(size = 2.5, color = "#1A4F8A") +
    geom_errorbar(aes(ymin = RT_IC_inf, ymax = RT_IC_sup),
                  width = 0.3, color = "#1A4F8A") +
    geom_hline(yintercept = 1, linetype = "dashed", color = "#E8401C") +
    coord_flip() +
    labs(title = titulo,
         subtitle = "Cambio en la tasa de heridos por cada unidad más en la zona, modelo ZINB",
         x = "", y = "Razón de Tasas (IC 95%)") +
    theme_minimal(base_size = 11)
}

guardar_rt <- function(coefs_df, modelo, titulo, archivo) {
  ggsave(file.path("graficos", archivo), graficar_rt(coefs_df, modelo, titulo),
         width = 8, height = 5, dpi = 150)
}
guardar_rt(coefs_todos_adulto, "ZINB_Heridos_Adulto",
           "Adultos mayores heridos", "razon_tasas_adultos_mayores.png")
guardar_rt(coefs_todos_nino, "ZINB_Heridos_Nino",
           "Niños heridos", "razon_tasas_ninos.png")

saveWorkbook(libro, "resultados_modelos.xlsx", overwrite = TRUE)
