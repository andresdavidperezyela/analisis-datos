# Generación de viajes por hogar en la hora pico de la mañana, Bogotá
# Regresión lineal múltiple: cinco modelos comparados y validados con otra muestra
# Autores: Andrés David Pérez Yela y Deisy Daniela Usamag
# Curso Estadística Aplicada al Transporte, Universidad Nacional de Colombia, 2026-1

library(ggplot2)
library(gridExtra)
library(moments)
library(dplyr)
library(lmtest)
library(car)

# Carpeta de trabajo: la de este archivo. Los datos van en datos/ (ver README)
dir.create("graficos", showWarnings = FALSE)

# Guarda una gráfica en la carpeta graficos
guardar <- function(plot_obj, nombre_archivo, ancho = 10, alto = 6) {
  ggsave(file.path("graficos", nombre_archivo), plot = plot_obj,
         width = ancho, height = alto, dpi = 150)
}

# Leer archivos (hogares: coma | Verificación: punto y coma)
datos        <- read.csv("datos/hogares.csv", encoding = "UTF-8")
verificacion <- read.csv2("datos/verificacion.csv", encoding = "UTF-8")

# Limpiar filas vacías que pueden venir del Excel
verificacion <- verificacion[!is.na(verificacion[,1]) & verificacion[,1] != "", ]

# Homologar nombre de Serv_Doméstico (verificación lo trae sin tilde)
names(verificacion)[grepl("Serv_Dom", names(verificacion))] <- "Serv_Doméstico"

cat(sprintf("Hogares: %d hogares | Verificación: %d hogares\n",
            nrow(datos), nrow(verificacion)))

# Limpieza automática de nombres de columnas
# (Para evitar el error de Trab_ Independiente y tildes)
names(datos)        <- make.names(names(datos))
names(verificacion) <- make.names(names(verificacion))

# Detectar columna Serv_Dom después del make.names
serv_d <- grep("Serv_Dom", names(datos),        value = TRUE)
serv_v <- grep("Serv_Dom", names(verificacion), value = TRUE)

# Convertir a numérico por si quedó como carácter
datos[[serv_d]]        <- suppressWarnings(as.numeric(datos[[serv_d]]))
verificacion[[serv_v]] <- suppressWarnings(as.numeric(verificacion[[serv_v]]))

# Variable dependiente: suma de viajes en hora punta mañana (7:00-9:00)
datos$viajes_total <- datos$Viajes_Trabajo_Punta_Manana +
  datos$Viajes_Estudio_Punta_Manana +
  datos$Viajes_Otros_Punta_Manana

verificacion$viajes_total <- verificacion$Viajes_Trabajo_Punta_Manana +
  verificacion$Viajes_Estudio_Punta_Manana +
  verificacion$Viajes_Otros_Punta_Manana

# Factores para variables categóricas
etiquetas_ingreso  <- c("< 500k","500k-1M","1M-1.5M","1.5M-2M",
                        "2M-3M","3M-4M","4M-5M","5M-7M","> 7M")
etiquetas_vivienda <- c("Propia pagada","Propia pagando","Arrendada","Otro")
datos$ingreso_f  <- factor(datos$ILIQME, labels = etiquetas_ingreso)
datos$vivienda_f <- factor(datos$IPROPI, labels = etiquetas_vivienda)

# Creación de variables agregadas y dummies
# Nota: R cambia el espacio por punto -> usamos Trab_.Independiente
datos <- datos %>% mutate(
  # Variables agregadas de ocupación
  Total_Ocupados = Empresario + Trab_.Independiente + Empleado + Obrero + Trab_Inestable,
  
  # Dummies de Motorización (versión binaria y desagregada)
  Tiene_Auto  = ifelse(NVEHI >= 1, 1, 0),
  D1_Auto     = ifelse(NVEHI == 1, 1, 0),  # Exactamente 1 auto
  D2_Mas_Auto = ifelse(NVEHI >= 2, 1, 0),  # 2 o más autos
  
  # Dummies de Ingreso (para cubrir todos los modelos)
  Ingreso_Bajo  = ifelse(ILIQME <= 2, 1, 0),               # Tramos 1 y 2
  Ingreso_Medio = ifelse(ILIQME >= 3 & ILIQME <= 5, 1, 0), # Tramos 3, 4 y 5
  Ingreso_Alto  = ifelse(ILIQME >= 6, 1, 0)                # Tramos 6 en adelante
)

# Las mismas variables para la base de verificación
verificacion <- verificacion %>% mutate(
  Total_Ocupados = Empresario + Trab_.Independiente + Empleado + Obrero + Trab_Inestable,
  Tiene_Auto  = ifelse(NVEHI >= 1, 1, 0),
  D1_Auto     = ifelse(NVEHI == 1, 1, 0),
  D2_Mas_Auto = ifelse(NVEHI >= 2, 1, 0),
  Ingreso_Bajo  = ifelse(ILIQME <= 2, 1, 0),
  Ingreso_Medio = ifelse(ILIQME >= 3 & ILIQME <= 5, 1, 0),
  Ingreso_Alto  = ifelse(ILIQME >= 6, 1, 0)
)

# Imputar NAs en verificación con mediana (por si hay datos faltantes)
cat("\n=== DIAGNÓSTICO: NAs en verificación ===\n")
vars_clave <- c("viajes_total","NPERS","NVEHI","ILIQME","Total_Ocupados",
                "Estudiante","Empleado","Obrero","Jubilado","Trab_Inestable",
                "Duena.Casa","Tiene_Auto","D1_Auto","D2_Mas_Auto",
                "Ingreso_Bajo","Ingreso_Medio","Ingreso_Alto")
for (v in intersect(vars_clave, names(verificacion))) {
  n_na <- sum(is.na(verificacion[[v]]))
  if (n_na > 0) {
    med <- median(verificacion[[v]], na.rm = TRUE)
    verificacion[[v]][is.na(verificacion[[v]])] <- med
    cat(sprintf("  %d NAs en '%s' imputados con mediana = %.0f\n", n_na, v, med))
  }
}

# Partición de la muestra: Entrenamiento (70%) y Prueba (30%)
set.seed(123)
n          <- nrow(datos)
train_idx  <- sample(1:n, size = 0.7 * n)
train_data <- datos[train_idx, ]
test_data  <- datos[-train_idx, ]

cat("\n========================================\n")
cat("   MUESTRAS PREPARADAS\n")
cat("   Entrenamiento (Train):", nrow(train_data), "\n")
cat("   Prueba (Test):        ", nrow(test_data),  "\n")
cat("   Verificación externa: ", nrow(verificacion),"\n")


# ==============================================================================
# 1. Análisis Univariado
# ==============================================================================

# A. DEFINICIÓN DE VARIABLES

vars_num <- c("NPERS", "NVEHI", "Hombres", "Mujeres",
              "Lic_auto", "Lic_Moto", "Sin_Lic")

vars_ocupacion <- c("Empresario", "Trab_.Independiente", "Empleado", "Obrero",
                    serv_d, "Trab_Inestable", "Estudiante",
                    "Fuerzas_Armadas", "Jubilado", "Duena.Casa", "Cesante", "No_trabaja")


# A1. FUNCIÓN AUXILIAR - Estadísticas completas + outliers

estadisticas_completas <- function(df, variables, titulo = "") {
  cat("\n========================================\n")
  cat("  ", titulo, "\n")
    for (v in variables) {
    x <- df[[v]]
    if (is.null(x) || !is.numeric(x)) { cat("  [OMITIDA]:", v, "\n"); next }
    x_c     <- x[!is.na(x)]
    n_na    <- sum(is.na(x))
    iqr_val <- IQR(x_c)
    li      <- quantile(x_c, 0.25) - 1.5 * iqr_val
    ls      <- quantile(x_c, 0.75) + 1.5 * iqr_val
    n_out   <- sum(x_c < li | x_c > ls)
    cat("────────────────────────────\n")
    cat("Variable:", v, "\n")
    if (n_na > 0) cat("  NAs:             ", n_na, "\n")
    cat("  Media:           ", round(mean(x_c), 3), "\n")
    cat("  Mediana:         ", round(median(x_c), 3), "\n")
    cat("  Desv. Estándar:  ", round(sd(x_c), 3), "\n")
    cat("  Coef. Variación: ", round(sd(x_c)/mean(x_c)*100, 1), "%\n")
    cat("  Mínimo:          ", min(x_c), "\n")
    cat("  Máximo:          ", max(x_c), "\n")
    cat("  Q1 (25%):        ", round(quantile(x_c, 0.25), 3), "\n")
    cat("  Q3 (75%):        ", round(quantile(x_c, 0.75), 3), "\n")
    cat("  Percentil 95:    ", round(quantile(x_c, 0.95), 3), "\n")
    cat("  Asimetría:       ", round(skewness(x_c), 3), "\n")
    cat("  Curtosis:        ", round(kurtosis(x_c), 3), "\n")
    cat("  Outliers (IQR):  ", n_out,
        "(", round(n_out/length(x_c)*100, 1), "% del total)\n")
  }
}


# B. VARIABLE DEPENDIENTE (Y)

estadisticas_completas(datos, "viajes_total", "VARIABLE DEPENDIENTE: viajes_total")

# Histograma
g1 <- ggplot(datos, aes(x = viajes_total)) +
  geom_histogram(binwidth = 1, fill = "steelblue", color = "white", alpha = 0.85) +
  geom_vline(xintercept = mean(datos$viajes_total),
             color = "red", linetype = "dashed", linewidth = 0.9) +
  geom_vline(xintercept = median(datos$viajes_total),
             color = "orange", linetype = "dashed", linewidth = 0.9) +
  annotate("text", x = mean(datos$viajes_total) + 0.6, y = Inf,
           vjust = 2, label = "Media", color = "red", size = 3.2) +
  annotate("text", x = median(datos$viajes_total) - 0.6, y = Inf,
           vjust = 2, label = "Mediana", color = "orange", size = 3.2) +
  labs(title = "Distribución de Viajes Totales (7:00-9:00)",
       x = "Número de viajes por hogar", y = "Frecuencia") +
  theme_bw()

# Boxplot
g2 <- ggplot(datos, aes(y = viajes_total)) +
  geom_boxplot(fill = "lightblue", outlier.color = "red", outlier.size = 1.5) +
  labs(title = "Boxplot - viajes_total",
       subtitle = "Rojo: outliers (IQR x 1.5)",
       y = "Número de viajes") +
  theme_bw() +
  theme(axis.text.x = element_blank())

guardar(
  arrangeGrob(g1, g2, ncol = 2, top = "EDA - Variable Dependiente"),
  "fig_01_VarDependiente.png", ancho = 12, alto = 5
)


# C. VARIABLES MÉTRICAS INDEPENDIENTES

estadisticas_completas(datos, vars_num,       "VARIABLES NUMÉRICAS (composición hogar)")
estadisticas_completas(datos, vars_ocupacion, "VARIABLES OCUPACIONALES")

# Panel: composición del hogar y vehículos
plots_panel1 <- lapply(vars_num, function(v) {
  ggplot(datos, aes(x = .data[[v]])) +
    geom_histogram(binwidth = 1, fill = "steelblue", color = "white", alpha = 0.8) +
    geom_vline(xintercept = mean(datos[[v]], na.rm = TRUE),
               color = "red", linetype = "dashed", linewidth = 0.7) +
    labs(title = v, x = NULL, y = "Freq.") +
    theme_bw(base_size = 9) +
    theme(plot.title = element_text(face = "bold", size = 9))
})
guardar(
  do.call(arrangeGrob, c(plots_panel1, ncol = 4,
                          list(top = "Análisis Univariado - Variables Numéricas del Hogar"))),
  "fig_02_VarsNumericas.png", ancho = 14, alto = 7
)

# Panel: variables ocupacionales
plots_ocup <- lapply(vars_ocupacion, function(v) {
  ggplot(datos, aes(x = .data[[v]])) +
    geom_bar(fill = "#7B3FA0", color = "white", alpha = 0.8) +
    labs(title = v, x = "N° personas", y = "Hogares") +
    theme_bw(base_size = 8) +
    theme(plot.title = element_text(face = "bold", size = 7))
})
guardar(
  do.call(arrangeGrob, c(plots_ocup, ncol = 4,
                          list(top = "Análisis Univariado - Composición Ocupacional"))),
  "fig_03_VarsOcupacionales.png", ancho = 16, alto = 10
)


# D. VARIABLES CATEGÓRICAS

cat("\n========================================\n")
cat("   VARIABLES CATEGÓRICAS\n")

# Tablas de frecuencia
cat("\nIPROPI - Tenencia de vivienda:\n")
print(data.frame(
  Categoria  = names(table(datos$vivienda_f)),
  Frecuencia = as.integer(table(datos$vivienda_f)),
  Porcentaje = round(prop.table(table(datos$vivienda_f)) * 100, 1)
), row.names = FALSE)

cat("\nILIQME - Tramo de ingreso mensual:\n")
print(data.frame(
  Categoria  = names(table(datos$ingreso_f)),
  Frecuencia = as.integer(table(datos$ingreso_f)),
  Porcentaje = round(prop.table(table(datos$ingreso_f)) * 100, 1)
), row.names = FALSE)

# Gráfico de barras - tenencia de vivienda
g_viv <- ggplot(datos, aes(x = vivienda_f, fill = vivienda_f)) +
  geom_bar(alpha = 0.85, show.legend = FALSE) +
  geom_text(stat = "count",
            aes(label = paste0(round(after_stat(count)/nrow(datos)*100, 1), "%")),
            vjust = -0.4, size = 3.2, fontface = "bold") +
  scale_fill_brewer(palette = "Set2") +
  labs(title = "Tenencia de Vivienda (IPROPI)", x = NULL, y = "N° de hogares") +
  theme_bw()

# Gráfico de barras - tramo de ingreso
g_ing <- ggplot(datos, aes(x = ingreso_f)) +
  geom_bar(fill = "darkseagreen", color = "white", alpha = 0.85) +
  geom_text(stat = "count",
            aes(label = paste0(round(after_stat(count)/nrow(datos)*100, 1), "%")),
            hjust = -0.2, size = 3, fontface = "bold") +
  coord_flip() +
  labs(title = "Tramo de Ingreso Mensual (ILIQME)", x = NULL, y = "N° de hogares") +
  theme_bw()

guardar(
  arrangeGrob(g_viv, g_ing, ncol = 2,
               top = "Análisis Univariado - Variables Categóricas"),
  "fig_04_VarsCategoricas.png", ancho = 12, alto = 5
)


# ==============================================================================
# 2. Análisis Bivariado (Relaciones entre variables)
# ==============================================================================

cat("\n========================================\n")
cat("   FASE 1.2: ANÁLISIS BIVARIADO\n")

# A. MATRIZ DE CORRELACIÓN
# Incluye Total_Ocupados porque es predictor clave en los modelos
vars_biv <- c("viajes_total", "NPERS", "NVEHI", "Total_Ocupados",
              "Hombres", "Mujeres", "Lic_auto", "Empleado",
              "Estudiante", "Trab_Inestable")

matriz_cor <- cor(datos[, vars_biv], use = "complete.obs")

cat("\n=== Correlaciones con viajes_total (mayor a menor) ===\n")
print(round(sort(matriz_cor["viajes_total", -1], decreasing = TRUE), 4))

# Heatmap de correlación
mat_long <- as.data.frame(as.table(matriz_cor))
names(mat_long) <- c("Var1", "Var2", "Correlacion")

fig_cor <- ggplot(mat_long, aes(x = Var1, y = Var2, fill = Correlacion)) +
  geom_tile(color = "white", linewidth = 0.5) +
  geom_text(aes(label = round(Correlacion, 2)), size = 3, fontface = "bold",
            color = ifelse(abs(mat_long$Correlacion) > 0.5, "white", "black")) +
  scale_fill_gradient2(low = "#D73027", mid = "white", high = "#1A7A4A",
                       midpoint = 0, limits = c(-1, 1), name = "r de Pearson") +
  labs(title = "Matriz de Correlación - Viajes Hora Punta Mañana",
       x = NULL, y = NULL) +
  theme_bw(base_size = 10) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        panel.grid  = element_blank())
guardar(fig_cor, "fig_05_Correlacion.png", ancho = 10, alto = 8)


# B. ANÁLISIS VISUAL DE RELACIONES CLAVE

# Scatter plots Y vs X con r de Pearson anotado
vars_scatter <- c("NPERS", "NVEHI", "Total_Ocupados", "Lic_auto",
                  "Empleado", "Estudiante", "Hombres", "Trab_Inestable")
plots_scatter <- lapply(vars_scatter, function(v) {
  r_val <- round(cor(datos[[v]], datos$viajes_total, use = "complete.obs"), 3)
  ggplot(datos, aes(x = .data[[v]], y = viajes_total)) +
    geom_jitter(alpha = 0.08, color = "steelblue", size = 0.8, width = 0.2) +
    geom_smooth(method = "lm", color = "red", linewidth = 0.9, se = TRUE) +
    annotate("text", x = -Inf, y = Inf, hjust = -0.1, vjust = 1.5,
             label = paste0("r = ", r_val), color = "darkred",
             size = 3.2, fontface = "bold") +
    labs(title = v, x = v, y = "Viajes") +
    theme_bw(base_size = 9) +
    theme(plot.title = element_text(face = "bold", size = 9))
})
guardar(
  do.call(arrangeGrob, c(plots_scatter, ncol = 4,
                          list(top = "Bivariado - Dispersión Y vs X (r de Pearson)"))),
  "fig_06_Scatter.png", ancho = 16, alto = 8
)

# Tablas de viajes promedio por categoría
cat("\n=== VIAJES PROMEDIO POR TENENCIA DE VIVIENDA ===\n")
print(datos %>% group_by(vivienda_f) %>%
        summarise(N=n(), Media=round(mean(viajes_total),3),
                  Mediana=round(median(viajes_total),3),
                  SD=round(sd(viajes_total),3)) %>% arrange(desc(Media)))

cat("\n=== VIAJES PROMEDIO POR TRAMO DE INGRESO ===\n")
print(datos %>% group_by(ingreso_f) %>%
        summarise(N=n(), Media=round(mean(viajes_total),3),
                  Mediana=round(median(viajes_total),3),
                  SD=round(sd(viajes_total),3)))

# Función para barras de error (media ± error estándar)
se_manual <- function(x) data.frame(
  y    = mean(x, na.rm = TRUE),
  ymin = mean(x, na.rm = TRUE) - sd(x, na.rm = TRUE)/sqrt(sum(!is.na(x))),
  ymax = mean(x, na.rm = TRUE) + sd(x, na.rm = TRUE)/sqrt(sum(!is.na(x)))
)

# Boxplots de viajes por categoría
g_box_viv <- ggplot(datos, aes(x = vivienda_f, y = viajes_total, fill = vivienda_f)) +
  geom_boxplot(alpha = 0.75, outlier.color = "red",
               outlier.size = 0.8, show.legend = FALSE) +
  stat_summary(fun = mean, geom = "point", shape = 23,
               size = 3, fill = "white", color = "black") +
  scale_fill_brewer(palette = "Set2") +
  labs(title = "Viajes por Tenencia de Vivienda (IPROPI)",
       subtitle = "Diamante blanco: media por categoría",
       x = NULL, y = "Viajes hora punta mañana") + theme_bw()

g_box_ing <- ggplot(datos, aes(x = ingreso_f, y = viajes_total, fill = ingreso_f)) +
  geom_boxplot(alpha = 0.75, outlier.color = "red",
               outlier.size = 0.8, show.legend = FALSE) +
  stat_summary(fun = mean, geom = "point", shape = 23,
               size = 3, fill = "white", color = "black") +
  scale_fill_brewer(palette = "Blues") +
  labs(title = "Viajes por Tramo de Ingreso (ILIQME)",
       subtitle = "Diamante blanco: media por categoría",
       x = NULL, y = "Viajes hora punta mañana") + theme_bw() +
  theme(axis.text.x = element_text(angle = 25, hjust = 1))

guardar(
  arrangeGrob(g_box_viv, g_box_ing, ncol = 2,
               top = "Bivariado - Viajes por Variables Categóricas"),
  "fig_07_BoxCategoricas.png", ancho = 14, alto = 5
)

# Viajes promedio vs tamaño del hogar
g_rel1 <- ggplot(datos, aes(x = factor(NPERS), y = viajes_total)) +
  stat_summary(fun = mean, geom = "bar", fill = "steelblue", alpha = 0.7) +
  stat_summary(fun.data = se_manual, geom = "errorbar", width = 0.2) +
  labs(title = "Viajes promedio vs Tamaño del Hogar",
       x = "Personas en el hogar", y = "Promedio de Viajes") +
  theme_bw()

# Viajes promedio vs tramo de ingreso
g_rel2 <- ggplot(datos, aes(x = ingreso_f, y = viajes_total)) +
  stat_summary(fun = mean, geom = "point", size = 3, color = "darkred") +
  stat_summary(fun = mean, geom = "line", aes(group = 1), color = "darkred") +
  stat_summary(fun.data = se_manual, geom = "errorbar",
               width = 0.3, color = "darkred") +
  labs(title = "Viajes promedio por Tramo de Ingreso",
       x = "Ingreso", y = "Promedio de Viajes") +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

guardar(
  arrangeGrob(g_rel1, g_rel2, ncol = 2,
               top = "Viajes por hogar en la hora pico de la mañana"),
  "fig_08_TendenciasClave.png", ancho = 14, alto = 5
)


# ==============================================================================
# 3. ESTIMACIÓN DE LOS 5 MODELOS
# De lo simple a lo complejo
# ==============================================================================

# Modelo 1: Base simple - Tamaño del hogar y Motorización
M1 <- lm(viajes_total ~ NPERS + NVEHI, data = train_data)

# Modelo 2: Incluye autos - Generadores directos + dummy binaria de motorización
M2 <- lm(viajes_total ~ NPERS + Total_Ocupados + Estudiante + Tiene_Auto,
         data = train_data)

# Modelo 3: Incluye estrato en dummies
# Desagrega motorización (D1_Auto, D2_Mas_Auto) e ingreso (Bajo, Medio)
M3 <- lm(viajes_total ~ NPERS + Total_Ocupados + Estudiante +
           D1_Auto + D2_Mas_Auto + Ingreso_Bajo + Ingreso_Medio,
         data = train_data)

# Modelo 4: Interacciones - TAM_H x AUTOS (NPERS x NVEHI)
# El efecto del tamaño del hogar cambia según la motorización
M4 <- lm(viajes_total ~ NPERS + Total_Ocupados + Estudiante +
           Tiene_Auto + NPERS:NVEHI, data = train_data)

# Modelo 5: Transformación de Y - sqrt(viajes_total) para estabilizar varianza
M5 <- lm(sqrt(viajes_total) ~ NPERS + Total_Ocupados +
           Estudiante + Tiene_Auto + Ingreso_Alto,
         data = train_data)

cat("\n--- RESUMEN MODELO 1 ---\n"); print(summary(M1))
cat("\n--- RESUMEN MODELO 2 ---\n"); print(summary(M2))
cat("\n--- RESUMEN MODELO 3 ---\n"); print(summary(M3))
cat("\n--- RESUMEN MODELO 4 ---\n"); print(summary(M4))
cat("\n--- RESUMEN MODELO 5 ---\n"); print(summary(M5))


# ==============================================================================
# 4. EVALUACIÓN Y GRÁFICO COMPARATIVO DE MODELOS
# ==============================================================================

# 1. Función para calcular métricas en la base de prueba (test_data)
# RMSE, MAE, MAPE, AIC, BIC
# Maneja automáticamente la transformación sqrt(Y)
obtener_metricas <- function(modelo, nombre) {
  pred_raw  <- predict(modelo, newdata = test_data)
  # Si el modelo usó sqrt(Y), reconvertir predicciones a escala original
  es_transf <- grepl("sqrt", deparse(formula(modelo)[[2]]))
  pred      <- if (es_transf) pred_raw^2 else pred_raw
  reales    <- test_data$viajes_total
  
  rmse_val <- sqrt(mean((reales - pred)^2, na.rm = TRUE))
  mae_val  <- mean(abs(reales - pred), na.rm = TRUE)
  
  # MAPE: filtrar reales > 0 para evitar errores de división
  mape_val <- mean(abs((reales[reales > 0] - pred[reales > 0]) /
                         reales[reales > 0]), na.rm = TRUE) * 100
  data.frame(
    Modelo = nombre,
    R2_Adj = round(summary(modelo)$adj.r.squared, 4),
    RMSE   = round(rmse_val, 4),
    MAE    = round(mae_val, 4),
    MAPE   = paste0(round(mape_val, 2), "%"),
    AIC    = round(AIC(modelo), 2),
    BIC    = round(BIC(modelo), 2)
  )
}

# 2. Generar tabla comparativa - ranking por menor RMSE
# El ranking es dinámico: si los resultados cambian, el top-3 se actualiza solo
ranking_tab <- rbind(
  obtener_metricas(M1, "M1: Tamaño y Motorización"),
  obtener_metricas(M2, "M2: Actividades y Auto"),
  obtener_metricas(M3, "M3: Dummies e Ingreso"),
  obtener_metricas(M4, "M4: Interacción TAMxVEH"),
  obtener_metricas(M5, "M5: Transformación sqrt(Y)")
) %>% arrange(RMSE) %>% mutate(Ranking = row_number())

cat("\n--- COMPARACIÓN EN LA MUESTRA DE PRUEBA ---\n")
print(ranking_tab)

# 3. Gráfico comparativo de desempeño RMSE - menor es mejor
g_rmse <- ggplot(ranking_tab,
                 aes(x = reorder(Modelo, RMSE), y = RMSE)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  geom_text(aes(label = round(RMSE, 3)), vjust = -0.5, fontface = "bold") +
  labs(title = "Comparación de Modelos: Error Cuadrático Medio (RMSE)",
       subtitle = "Muestra de Prueba (30%) - Menor RMSE = Mejor Desempeño",
       x = "Modelos Propuestos", y = "RMSE (Menor es mejor)") +
  theme_minimal()
guardar(g_rmse, "fig_09_ComparacionRMSE.png", ancho = 10, alto = 6)

# 4. Gráfico comparativo AIC - menor es mejor
g_aic <- ggplot(ranking_tab,
                aes(x = reorder(Modelo, AIC), y = AIC)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  geom_text(aes(label = round(AIC, 1)), vjust = -0.4, fontface = "bold", size = 3.5) +
  labs(title = "Comparación de Modelos: AIC",
       subtitle = "Menor AIC = Mejor Equilibrio Ajuste-Parsimonia",
       x = "", y = "AIC") +
  theme_minimal()
guardar(g_aic, "fig_10_ComparacionAIC.png", ancho = 10, alto = 6)

# 5. Selección de los 3 mejores por menor RMSE
# El ranking es dinámico - si cambia, los finalistas se actualizan solos
nom_1 <- ranking_tab$Modelo[1]
nom_2 <- ranking_tab$Modelo[2]
nom_3 <- ranking_tab$Modelo[3]

# Mapa de nombre -> objeto de modelo
modelos_map <- list(
  "M1: Tamaño y Motorización"    = M1,
  "M2: Actividades y Auto"       = M2,
  "M3: Dummies e Ingreso"        = M3,
  "M4: Interacción TAMxVEH"      = M4,
  "M5: Transformación sqrt(Y)"   = M5
)

M_a <- modelos_map[[nom_1]]
M_b <- modelos_map[[nom_2]]
M_c <- modelos_map[[nom_3]]

cat(sprintf("\nTOP 3 seleccionados:\n  1° %s\n  2° %s\n  3° %s\n",
            nom_1, nom_2, nom_3))


# ==============================================================================
# 5. VERIFICACIÓN COMPLETA DE SUPUESTOS (LOS 3 MEJORES MODELOS)
# Cada supuesto se muestra por separado con su gráfica
# ==============================================================================

verificar_supuestos_separado <- function(modelo, nombre, color_h, prefijo_fig) {
  res <- residuals(modelo)
  fit <- fitted(modelo)
  ord <- seq_along(res)
  cat("\nSUPUESTOS:", nombre, "\n")
  
  # --- 5.1 Linealidad ---
  # Residuos vs Fitted: buscar línea naranja horizontal cerca de 0
  p51 <- ggplot(data.frame(fit = fit, res = res), aes(x = fit, y = res)) +
    geom_point(alpha = 0.15, color = "steelblue", size = 0.9) +
    geom_hline(yintercept = 0, color = "red", linetype = "dashed", linewidth = 0.9) +
    geom_smooth(se = FALSE, color = "orange", linewidth = 0.9, method = "loess") +
    labs(title = paste("5.1 Linealidad -", nombre),
         subtitle = "Línea naranja horizontal = 0 -> supuesto cumplido",
         x = "Valores ajustados", y = "Residuos") + theme_bw()
  guardar(p51, sprintf("%s_51_Linealidad.png", prefijo_fig), 8, 5)
  
  # --- 5.2 Independencia ---
  # Gráfico de residuos vs orden de observación
  p52 <- ggplot(data.frame(orden = ord, res = res), aes(x = orden, y = res)) +
    geom_line(alpha = 0.40, color = "steelblue") +
    geom_hline(yintercept = 0, color = "red", linetype = "dashed", linewidth = 0.9) +
    labs(title = paste("5.2 Independencia -", nombre),
         subtitle = "Sin patrón sistemático -> errores independientes",
         x = "Orden de observación", y = "Residuos") + theme_bw()
  guardar(p52, sprintf("%s_52_Independencia.png", prefijo_fig), 9, 4)
  
  cat("\n  Test Durbin-Watson:\n")
  print(dwtest(modelo))
  
  # --- 5.3 Homocedasticidad ---
  # Gráfico Scale-Location para ver varianza
  p53 <- ggplot(data.frame(fit = fit, raiz = sqrt(abs(res))), aes(x = fit, y = raiz)) +
    geom_point(alpha = 0.15, color = "steelblue", size = 0.9) +
    geom_smooth(se = FALSE, color = "orange", linewidth = 0.9, method = "loess") +
    labs(title = paste("5.3 Homocedasticidad -", nombre),
         subtitle = "Línea naranja horizontal -> varianza constante",
         x = "Valores ajustados", y = expression(sqrt("|Residuos|"))) + theme_bw()
  guardar(p53, sprintf("%s_53_Homocedasticidad.png", prefijo_fig), 8, 5)
  
  cat("\n  Test Breusch-Pagan:\n")
  print(bptest(modelo))
  
  # --- 5.4 Normalidad ---
  # Histograma de residuos
  p54a <- ggplot(data.frame(res = res), aes(x = res)) +
    geom_histogram(bins = 40, fill = color_h, color = "white", alpha = 0.85) +
    geom_vline(xintercept = 0, color = "red", linetype = "dashed", linewidth = 0.9) +
    labs(title = paste("5.4a Histograma de Residuos -", nombre),
         x = "Residuos", y = "Frecuencia") + theme_bw()
  
  # Q-Q Plot
  p54b <- ggplot(data.frame(res = res), aes(sample = res)) +
    stat_qq(alpha = 0.25, color = "steelblue") +
    stat_qq_line(color = "red", linewidth = 0.9) +
    labs(title = paste("5.4b Q-Q Plot -", nombre),
         x = "Cuantiles teóricos", y = "Cuantiles observados") + theme_bw()
  
  guardar(
    arrangeGrob(p54a, p54b, ncol = 2, top = paste("5.4 Normalidad -", nombre)),
    sprintf("%s_54_Normalidad.png", prefijo_fig), 12, 5
  )
  
  cat("\n  Test Shapiro-Wilk:\n")
  set.seed(42)
  print(shapiro.test(sample(res, min(4999, length(res)))))
  
  # --- 5.5 Multicolinealidad ---
  # VIF < 5 aceptable | 5-10 moderado | > 10 grave
  cat("\n  --- VIF (Factor de Inflación de Varianza) ---\n")
  tryCatch({
    tiene_int <- any(grepl(":", attr(terms(modelo), "term.labels")))
    vif_val   <- if (tiene_int) vif(modelo, type = "predictor") else vif(modelo)
    print(data.frame(Variable = names(vif_val),
                     VIF      = round(as.numeric(vif_val), 3)), row.names = FALSE)
  }, error = function(e) cat("  VIF: no calculable para este modelo\n"))
}

# Verificar supuestos del 1° mejor modelo
cat("\n--- Verificando supuestos:", nom_1, "---\n")
verificar_supuestos_separado(M_a, nom_1, "steelblue",    "fig_11a")

# Verificar supuestos del 2° mejor modelo
cat("\n--- Verificando supuestos:", nom_2, "---\n")
verificar_supuestos_separado(M_b, nom_2, "darkseagreen", "fig_11b")

# Verificar supuestos del 3° mejor modelo
cat("\n--- Verificando supuestos:", nom_3, "---\n")
verificar_supuestos_separado(M_c, nom_3, "indianred",    "fig_11c")

# Tabla resumen de tests estadísticos de supuestos
cat("\n--- TABLA RESUMEN: SUPUESTOS DE LOS 3 MEJORES MODELOS ---\n")
cat(sprintf("  %-26s %6s %7s | %8s %7s | %8s %7s | %7s\n",
            "Modelo","DW","p(DW)","BP","p(BP)","SW","p(SW)","VIF_max"))
for (item in list(list(nom_1,M_a), list(nom_2,M_b), list(nom_3,M_c))) {
  nm <- item[[1]]; mod <- item[[2]]; res <- residuals(mod)
  dw <- dwtest(mod); bp <- bptest(mod)
  set.seed(42); sw <- shapiro.test(sample(res, min(4999,length(res))))
  vif_max <- tryCatch({
    tiene_int <- any(grepl(":", attr(terms(mod),"term.labels")))
    v <- if (tiene_int) vif(mod, type="predictor") else vif(mod)
    # Si v[,1] falla (es vector, no matriz), usar v directamente
    v_num <- tryCatch(as.numeric(v[, 1]), error = function(e) as.numeric(v))
    max(v_num)
  }, error = function(e) NA)
  cat(sprintf("  %-26s %6.4f %7.4f | %8.4f %7.4f | %8.4f %7.4f | %7s\n",
              nm, dw$statistic, dw$p.value, bp$statistic, bp$p.value,
              sw$statistic, sw$p.value,
              ifelse(is.na(vif_max),"N/A",round(vif_max,2))))
}


# ==============================================================================
# 6. VALIDACIÓN CON BASE EXTERNA (n = 1.267 hogares)
# ==============================================================================

reales_ext <- verificacion$viajes_total

# 1. Función de métricas sobre base externa
metricas_ext <- function(pred, modelo, nombre) {
  mascara <- !is.na(pred) & !is.na(reales_ext)
  p <- pred[mascara]; r <- reales_ext[mascara]
  cat(sprintf("  %s -> n válidos = %d\n", nombre, sum(mascara)))
  rmse <- round(sqrt(mean((r - p)^2)), 4)
  mae  <- round(mean(abs(r - p)), 4)
  mape <- round(mean(abs((r[r>0]-p[r>0])/r[r>0]))*100, 2)
  data.frame(Modelo = nombre, MAE = mae, RMSE = rmse,
             MAPE = paste0(mape,"%"), AIC = round(AIC(modelo),2),
             BIC = round(BIC(modelo),2))
}

# 2. Predicciones de los 5 modelos sobre la base externa
# M5 usa sqrt(Y) -> reconvertir al cuadrado para escala original
pred_M1 <- predict(M1, newdata = verificacion)
pred_M2 <- predict(M2, newdata = verificacion)
pred_M3 <- predict(M3, newdata = verificacion)
pred_M4 <- predict(M4, newdata = verificacion)
pred_M5 <- predict(M5, newdata = verificacion)^2  # sqrt(Y) -> Y

# También guardar predicciones de los 3 finalistas para los gráficos
pred_M_a <- predict(M_a, newdata = verificacion)
pred_M_b <- predict(M_b, newdata = verificacion)
pred_M_c <- predict(M_c, newdata = verificacion)
if (grepl("sqrt", deparse(formula(M_a)[[2]]))) pred_M_a <- pred_M_a^2
if (grepl("sqrt", deparse(formula(M_b)[[2]]))) pred_M_b <- pred_M_b^2
if (grepl("sqrt", deparse(formula(M_c)[[2]]))) pred_M_c <- pred_M_c^2

# 3. Ranking Final con los 5 modelos
# NOTA: AIC/BIC de M5 no es comparable con M1-M4 por la transformación de Y
cat("\n--- Calculando métricas en base externa para los 5 modelos ---\n")
ranking_externo <- rbind(
  metricas_ext(pred_M1, M1, "M1: Tamaño y Motorización"),
  metricas_ext(pred_M2, M2, "M2: Actividades y Auto"),
  metricas_ext(pred_M3, M3, "M3: Dummies e Ingreso"),
  metricas_ext(pred_M4, M4, "M4: Interacción TAMxVEH"),
  metricas_ext(pred_M5, M5, "M5: Transformación sqrt(Y)")
) %>% arrange(RMSE) %>% mutate(Ranking = row_number())
cat("  NOTA: AIC/BIC de M5 no es comparable (distinta escala de Y)\n")

cat("\n--- RANKING FINAL ---\n")
print(ranking_externo)

# Gráfico ranking final
fig_rank <- ggplot(ranking_externo,
                   aes(x = reorder(Modelo, RMSE), y = RMSE)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  geom_text(aes(label = RMSE), vjust = -0.4, fontface = "bold", size = 4) +
  labs(title = "Ranking Final - Validación Base de Verificación Externa",
       subtitle = "n = 1.267 hogares | Menor RMSE = mejor modelo",
       x = "", y = "RMSE") + theme_bw(base_size = 11)
guardar(fig_rank, "fig_12_RankingFinal.png", ancho = 9, alto = 6)

# A. Gráfico de Dispersión: Real vs Predicho - modelo ganador (1°)
df_ganador <- data.frame(Real = reales_ext, Predicho = pred_M_a)

g_val1 <- ggplot(df_ganador, aes(x = Real, y = Predicho)) +
  geom_jitter(alpha = 0.3, color = "darkblue") +
  geom_abline(slope = 1, intercept = 0, color = "red",
              linetype = "dashed", linewidth = 1) +
  labs(title = paste("Desempeño Predictivo (BASE EXTERNA) -", nom_1),
       subtitle = "Base de verificación externa (n = 1.267 hogares)",
       x = "Viajes Reales", y = "Viajes Predichos") +
  theme_minimal()
guardar(g_val1, "fig_13_RealVsPredicho_Ganador.png", ancho = 7, alto = 5)

# B. Distribución del Error - modelo ganador
df_ganador$Error <- df_ganador$Real - df_ganador$Predicho

g_val2 <- ggplot(df_ganador, aes(x = Error)) +
  geom_histogram(bins = 25, fill = "seagreen", color = "white", alpha = 0.8) +
  geom_vline(xintercept = 0, color = "red", linetype = "dashed", linewidth = 1) +
  labs(title = "Distribución del Error de Predicción",
       subtitle = paste(nom_1, "- Base externa (Error = Real - Predicho)"),
       x = "Error (Viajes)", y = "Frecuencia (Hogares)") +
  theme_minimal()
guardar(g_val2, "fig_14_ErrorPrediccion.png", ancho = 7, alto = 5)

# C. Comparación dispersión de los 3 finalistas en base externa
df_comp <- data.frame(
  Real     = reales_ext,
  Modelo_1 = pred_M_a,
  Modelo_2 = pred_M_b,
  Modelo_3 = pred_M_c
)
# Renombrar columnas con los nombres reales de cada modelo
names(df_comp)[2] <- nom_1
names(df_comp)[3] <- nom_2
names(df_comp)[4] <- nom_3

g_comp1 <- ggplot(df_comp, aes(x = Real, y = .data[[nom_1]])) +
  geom_jitter(alpha = 0.3, color = "steelblue", size = 0.8) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "red") +
  labs(title = nom_1, x = "Real", y = "Predicho") + theme_bw(base_size = 9)

g_comp2 <- ggplot(df_comp, aes(x = Real, y = .data[[nom_2]])) +
  geom_jitter(alpha = 0.3, color = "darkseagreen", size = 0.8) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "red") +
  labs(title = nom_2, x = "Real", y = "Predicho") + theme_bw(base_size = 9)

g_comp3 <- ggplot(df_comp, aes(x = Real, y = .data[[nom_3]])) +
  geom_jitter(alpha = 0.3, color = "indianred", size = 0.8) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "red") +
  labs(title = nom_3, x = "Real", y = "Predicho") + theme_bw(base_size = 9)

guardar(
  arrangeGrob(g_comp1, g_comp2, g_comp3, ncol = 3,
               top = "Comparación Real vs Predicho - Modelos Finalistas (Base Externa)"),
  "fig_15_Comparativa_Finalistas.png", ancho = 14, alto = 5
)

# D. Error absoluto por modelo - boxplot comparativo
df_errores <- data.frame(
  Error = c(abs(reales_ext - pred_M_a),
            abs(reales_ext - pred_M_b),
            abs(reales_ext - pred_M_c)),
  Modelo = rep(c(nom_1, nom_2, nom_3),
               each = length(reales_ext))
)

g_err_box <- ggplot(df_errores, aes(x = Modelo, y = Error, fill = Modelo)) +
  geom_boxplot(alpha = 0.7, outlier.shape = NA, show.legend = FALSE) +
  coord_cartesian(ylim = c(0, quantile(df_errores$Error, 0.95))) +
  scale_fill_brewer(palette = "Set2") +
  labs(title = "Distribución del Error Absoluto por Modelo Finalista",
       subtitle = "Menor mediana -> mejor desempeño predictivo",
       x = "", y = "Error (Viajes)") +
  theme_minimal()
guardar(g_err_box, "fig_16_ErrorAbsoluto_Finalistas.png", ancho = 9, alto = 5)


# ==============================================================================
# 7. RANKING FINAL Y ANÁLISIS DE ELASTICIDADES
# ==============================================================================

# Función para calcular elasticidades en el punto medio
# Para sqrt(Y) se aplica factor 2 (regla de la cadena)
calcular_elasticidad <- function(modelo, nombre) {
  es_transf <- grepl("sqrt", deparse(formula(modelo)[[2]]))
  coefs     <- coef(modelo)[-1]  # Quitar el intercepto
  X_mat     <- model.matrix(modelo)[,-1, drop = FALSE]
  medias    <- colMeans(X_mat, na.rm = TRUE)
  media_y   <- if (es_transf) mean(sqrt(train_data$viajes_total), na.rm = TRUE) else
    mean(train_data$viajes_total, na.rm = TRUE)
  factor_k  <- if (es_transf) 2 else 1  # Corrección para sqrt(Y)
  elast     <- round(factor_k * coefs * (medias / media_y), 4)
  es_dummy  <- medias > 0 & medias < 1  # Identificar dummies
  data.frame(
    Variable    = names(coefs),
    Beta        = round(coefs, 4),
    Media_X     = round(medias, 4),
    Elasticidad = ifelse(es_dummy, NA_real_, elast),
    Efecto_pct  = ifelse(es_dummy,
                         paste0(round(coefs/media_y*factor_k*100, 2), "%"), "-"),
    Tipo        = ifelse(es_dummy, "Dummy - efecto discreto", "Elasticidad puntual"),
    stringsAsFactors = FALSE
  )
}

cat("\n--- ANÁLISIS DE ELASTICIDADES: MODELOS FINALISTAS ---\n")

cat("\n>>>", nom_1, "\n")
print(calcular_elasticidad(M_a, nom_1))

cat("\n>>>", nom_2, "\n")
print(calcular_elasticidad(M_b, nom_2))

cat("\n>>>", nom_3, "\n")
print(calcular_elasticidad(M_c, nom_3))
