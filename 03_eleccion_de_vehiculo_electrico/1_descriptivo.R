# Elección de vehículo eléctrico en Colombia, parte 1: datos y descriptivos
# Encuesta de preferencias declaradas en cinco ciudades
# Autores: Andrés David Pérez Yela y Deisy Daniela Usamag
# Curso Estadística Aplicada al Transporte, Universidad Nacional de Colombia, 2026-1

library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)
library(scales)
library(gridExtra)

# Carpeta de trabajo: la de este archivo. La encuesta va en datos/ (ver README)
ruta_datos    <- "datos/encuesta.xlsx"
ruta_graficos <- "graficos"
dir.create(ruta_graficos, showWarnings = FALSE)

# =============================================================================
# 1. CARGA Y LIMPIEZA DE DATOS
# =============================================================================

raw <- read_excel(ruta_datos, sheet = "Base de datos", skip = 1)

cat("=== ESTRUCTURA INICIAL ===\n")
cat("Filas:", nrow(raw), "| Columnas:", ncol(raw), "\n")
cat("IDs únicos:", n_distinct(raw$Id), "\n")
cat("Valores faltantes:", sum(is.na(raw)), "\n\n")

# Diccionario de etiquetas
city_lbl   <- c("1"="Barranquilla","2"="Bogota","3"="Bucaramanga","4"="Cali","5"="Medellin")
gender_lbl <- c("1"="Femenino","2"="Masculino","3"="Otro")
age_lbl    <- c("1"="18-24","2"="25-34","3"="35-44","4"="45-54","5"="55-62","6"="63+")
estrato_lbl<- c("1"="1","2"="2","3"="3","4"="4","5"="5","6"="6")
educ_lbl   <- c("1"="Bach. Incompleto","2"="Bach. Completo","3"="Tec-Tecnologo",
                "4"="Universitario","5"="Posgrado")
income_lbl <- c("1"="<$800k","2"="$800k-$1.6M","3"="$1.6M-$3.2M",
                "4"="$3.2M-$6.4M","5"="$6.4M-$9.6M","6"=">$9.6M")
nveh_lbl   <- c("1"="0","2"="1","3"="2","4"="3+")
choice_lbl <- c("1"="ICE","2"="HEV","3"="PHEV","4"="BEV")

# Base SP: todas las situaciones
db_sp <- raw %>%
  rename(situacion = 49) %>%   # columna 49 = Situacion
  mutate(
    choice    = as.integer(choice),
    Bloque    = as.integer(Bloque),
    situacion = as.integer(situacion),
    av_ICE    = 1L, av_HEV = 1L, av_PHEV = 1L, av_BEV = 1L
  )

# Base individual: un registro por encuestado
db_ind <- db_sp %>%
  distinct(Id, .keep_all = TRUE) %>%
  mutate(
    ciudad  = factor(Cd,  levels=1:5, labels=city_lbl),
    genero  = factor(S_1, levels=1:3, labels=gender_lbl),
    edad    = factor(S_2, levels=1:6, labels=age_lbl),
    estrato = factor(S_3, levels=1:6, labels=estrato_lbl),
    educ    = factor(S_6, levels=1:5, labels=educ_lbl),
    ingreso = factor(S_7, levels=1:6, labels=income_lbl),
    nveh    = factor(V_1, levels=1:4, labels=nveh_lbl)
  )

cat("=== BASE SP ===\n")
cat("Filas:", nrow(db_sp), "| Individuos:", n_distinct(db_sp$Id), "\n")
cat("Situaciones por individuo:\n")
print(table(db_sp %>% group_by(Id) %>% summarise(n=n()) %>% pull(n)))

# =============================================================================
# 2. ANALISIS DESCRIPTIVO - MUESTRA
# =============================================================================

cat("\n=== DISTRIBUCION DE LA MUESTRA ===\n")

cat("\nCiudad:\n")
print(db_ind %>% count(ciudad) %>% mutate(pct=round(n/sum(n)*100,1)) %>% arrange(desc(n)))

cat("\nGenero:\n")
print(db_ind %>% count(genero) %>% mutate(pct=round(n/sum(n)*100,1)))

cat("\nEdad:\n")
print(db_ind %>% count(edad) %>% mutate(pct=round(n/sum(n)*100,1)))

cat("\nNivel educativo:\n")
print(db_ind %>% count(educ) %>% mutate(pct=round(n/sum(n)*100,1)))

cat("\nIngreso familiar:\n")
print(db_ind %>% count(ingreso) %>% mutate(pct=round(n/sum(n)*100,1)))

cat("\nVehiculos en hogar:\n")
print(db_ind %>% count(nveh) %>% mutate(pct=round(n/sum(n)*100,1)))

cat("\nConocimiento EV (%):\n")
print(db_ind %>% summarise(
  HEV  = round(mean(VE_1==1)*100,1),
  PHEV = round(mean(VE_2==1)*100,1),
  BEV  = round(mean(VE_3==1)*100,1)
))

# =============================================================================
# 3. ANALISIS DESCRIPTIVO - ELECCION SP
# =============================================================================

cat("\n=== DISTRIBUCION DE ELECCIONES SP ===\n")
choice_dist <- db_sp %>%
  count(choice) %>%
  mutate(tecnologia = choice_lbl[as.character(choice)],
         pct = round(n/sum(n)*100,1))
print(choice_dist)

cat("\nEleccion por ciudad:\n")
choice_ciudad <- db_sp %>%
  mutate(ciudad     = city_lbl[as.character(Cd)],
         tecnologia = choice_lbl[as.character(choice)]) %>%
  count(ciudad, tecnologia) %>%
  group_by(ciudad) %>%
  mutate(pct = round(n/sum(n)*100,1)) %>%
  ungroup()
print(choice_ciudad %>% select(-n) %>%
        pivot_wider(names_from=tecnologia, values_from=pct))

# =============================================================================
# 4. ESTADISTICAS DE ATRIBUTOS SP
# =============================================================================

cat("\n=== ATRIBUTOS SP POR ALTERNATIVA ===\n")
atrib_summary <- data.frame(
  Alternativa  = c("ICE","HEV","PHEV","BEV"),
  Precio_M     = round(c(mean(db_sp$C_ICE),   mean(db_sp$C_HEV),
                         mean(db_sp$C_PHEV),  mean(db_sp$C_BEV)),1),
  Impuesto_M   = round(c(mean(db_sp$I_ICE),   mean(db_sp$I_HEV),
                         mean(db_sp$I_PHEV),  mean(db_sp$I_BEV)),2),
  Recarga_kCOP = round(c(mean(db_sp$R_ICE),   mean(db_sp$R_HEV),
                         mean(db_sp$R_PHEV),  mean(db_sp$R_BEV)),1),
  Autonomia_km = round(c(mean(db_sp$A_ICE),   mean(db_sp$A_HEV),
                         mean(db_sp$A_PHEV),  mean(db_sp$A_BEV)),0),
  CKM_pesos    = round(c(mean(db_sp$CKM_ICE), mean(db_sp$CKM_HEV),
                         mean(db_sp$CKM_PHEV),mean(db_sp$CKM_BEV)),0)
)
print(atrib_summary)

# =============================================================================
# 5. ESTADISTICAS ITEMS LIKERT
# =============================================================================

cat("\n=== ITEMS ACTITUDINALES (I_A_1 a I_A_9) ===\n")
items_a <- db_ind %>% select(I_A_1:I_A_9)
lbl_a <- c(
  "I_A_1"="Prefiero tecnologia limpia aunque costosa",
  "I_A_2"="Contaminacion del aire es problema grave",
  "I_A_3"="Desarrollo economico > proteccion ambiental",
  "I_A_4"="Ciencia puede resolver problemas ambientales",
  "I_A_5"="Actividad humana dania el ambiente",
  "I_A_6"="Prefiero tecnologias probadas",
  "I_A_7"="EVs tienen menor potencia",
  "I_A_8"="Incertidumbre de falla en EV",
  "I_A_9"="Soporte tecnico EV no es solido"
)
stats_a <- data.frame(
  Item        = names(lbl_a),
  Descripcion = unname(lbl_a),
  Media       = round(colMeans(items_a), 2),
  DE          = round(apply(items_a, 2, sd), 2)
)
print(stats_a)

cat("\n=== ITEMS PROCESO DE COMPRA (I_PC_1 a I_PC_7) ===\n")
items_pc <- db_ind %>% select(I_PC_1:I_PC_7)
lbl_pc <- c(
  "I_PC_1"="Publicidad TV/radio",
  "I_PC_2"="Publicidad Internet",
  "I_PC_3"="Recomendaciones amigos/familia",
  "I_PC_4"="Experiencia previa misma tecnologia",
  "I_PC_5"="Redes sociales/paginas especializadas",
  "I_PC_6"="Observar en calle",
  "I_PC_7"="Test Drive"
)
stats_pc <- data.frame(
  Item        = names(lbl_pc),
  Descripcion = unname(lbl_pc),
  Media       = round(colMeans(items_pc), 2),
  DE          = round(apply(items_pc, 2, sd), 2)
)
print(stats_pc)

# =============================================================================
# 6. GRAFICOS
# =============================================================================

col_tec <- c("ICE"="#E74C3C","HEV"="#F39C12","PHEV"="#3498DB","BEV"="#27AE60")
col_bar <- "#2C3E50"

# G1: Distribucion de elecciones
g1 <- ggplot(choice_dist, aes(x=reorder(tecnologia,-pct), y=pct, fill=tecnologia)) +
  geom_col(width=0.6, show.legend=FALSE) +
  geom_text(aes(label=paste0(pct,"%")), vjust=-0.4, size=4.5, fontface="bold") +
  scale_fill_manual(values=col_tec) +
  scale_y_continuous(limits=c(0,40), labels=function(x) paste0(x,"%")) +
  labs(title="Distribución de elecciones",
       subtitle="Total de situaciones de eleccion",
       x="Tecnología vehicular", y="Porcentaje elegido") +
  theme_minimal(base_size=13) +
  theme(plot.title=element_text(face="bold"))
ggsave(file.path(ruta_graficos,"g1_elecciones.png"), g1, width=7, height=5, dpi=150)

# G2: Eleccion por ciudad
g2 <- ggplot(choice_ciudad, aes(x=ciudad, y=pct, fill=tecnologia)) +
  geom_col(position="dodge", width=0.7) +
  scale_fill_manual(values=col_tec, name="Tecnologia") +
  scale_y_continuous(labels=function(x) paste0(x,"%")) +
  labs(title="Elección por ciudad", x="Ciudad", y="Porcentaje") +
  theme_minimal(base_size=12) +
  theme(plot.title=element_text(face="bold"),
        axis.text.x=element_text(angle=20, hjust=1))
ggsave(file.path(ruta_graficos,"g2_eleccion_ciudad.png"), g2, width=8, height=5, dpi=150)

# G3: Panel sociodemografico
plot_bar <- function(data, var, titulo) {
  data %>% count(!!sym(var)) %>%
    mutate(pct=n/sum(n)*100) %>%
    ggplot(aes(x=reorder(!!sym(var),-pct), y=pct)) +
    geom_col(fill=col_bar, width=0.65) +
    geom_text(aes(label=paste0(round(pct,1),"%")), vjust=-0.3, size=3.5) +
    scale_y_continuous(limits=c(0, max(data %>% count(!!sym(var)) %>%
                                         mutate(p=n/sum(n)*100) %>% pull(p))*1.15)) +
    labs(title=titulo, x=NULL, y="%") +
    theme_minimal(base_size=11) +
    theme(axis.text.x=element_text(angle=30, hjust=1, size=9))
}
g3a <- plot_bar(db_ind,"ciudad","Ciudad")
g3b <- plot_bar(db_ind,"genero","Genero")
g3c <- plot_bar(db_ind,"edad","Edad")
g3d <- plot_bar(db_ind,"educ","Nivel educativo")
g3e <- plot_bar(db_ind,"ingreso","Ingreso familiar")
g3f <- plot_bar(db_ind,"nveh","Vehiculos en hogar")
g3 <- arrangeGrob(g3a,g3b,g3c,g3d,g3e,g3f, ncol=3,
                  top="Caracterizacion socioeconomica de la muestra")
ggsave(file.path(ruta_graficos,"g3_sociodemografico.png"), g3, width=13, height=8, dpi=150)

# G4: Items actitudinales
g4 <- stats_a %>%
  ggplot(aes(x=reorder(Item, Media), y=Media)) +
  geom_col(fill="#2980B9", width=0.6) +
  geom_errorbar(aes(ymin=Media-DE, ymax=Media+DE), width=0.25, color="gray40") +
  geom_text(aes(label=round(Media,2)), hjust=-0.2, size=3.8) +
  coord_flip() +
  scale_y_continuous(limits=c(0,6)) +
  labs(title="Medias items actitudinales (I_A)",
       subtitle="Escala Likert 1-5 (barras = +/- 1 DE)",
       x=NULL, y="Media") +
  theme_minimal(base_size=12) +
  theme(plot.title=element_text(face="bold"))
ggsave(file.path(ruta_graficos,"g4_items_actitud.png"), g4, width=8, height=5, dpi=150)

# G5: Items proceso de compra
g5 <- stats_pc %>%
  ggplot(aes(x=reorder(Item, Media), y=Media)) +
  geom_col(fill="#8E44AD", width=0.6) +
  geom_errorbar(aes(ymin=Media-DE, ymax=Media+DE), width=0.25, color="gray40") +
  geom_text(aes(label=round(Media,2)), hjust=-0.2, size=3.8) +
  coord_flip() +
  scale_y_continuous(limits=c(0,6)) +
  labs(title="Medias items proceso de compra (I_PC)",
       subtitle="Escala Likert 1-5 (barras = +/- 1 DE)",
       x=NULL, y="Media") +
  theme_minimal(base_size=12) +
  theme(plot.title=element_text(face="bold"))
ggsave(file.path(ruta_graficos,"g5_items_compra.png"), g5, width=8, height=5, dpi=150)

# G6: Precios por alternativa
precios_long <- db_sp %>%
  select(C_ICE, C_HEV, C_PHEV, C_BEV) %>%
  pivot_longer(everything(), names_to="alt", values_to="precio") %>%
  mutate(tecnologia = gsub("C_","",alt),
         tecnologia = factor(tecnologia, levels=c("ICE","HEV","PHEV","BEV")))
g6 <- ggplot(precios_long, aes(x=tecnologia, y=precio, fill=tecnologia)) +
  geom_boxplot(alpha=0.8, outlier.size=1.2) +
  scale_fill_manual(values=col_tec, guide="none") +
  labs(title="Distribucion de precios por tecnologia",
       subtitle="Millones de COP",
       x="Tecnologia", y="Precio (M COP)") +
  theme_minimal(base_size=13) +
  theme(plot.title=element_text(face="bold"))
ggsave(file.path(ruta_graficos,"g6_precios.png"), g6, width=7, height=5, dpi=150)

# G7: Eleccion por estrato
choice_estrato <- db_sp %>%
  mutate(estrato    = paste0("E",S_3),
         tecnologia = choice_lbl[as.character(choice)]) %>%
  count(estrato, tecnologia) %>%
  group_by(estrato) %>%
  mutate(pct=round(n/sum(n)*100,1)) %>%
  ungroup()
g7 <- ggplot(choice_estrato, aes(x=estrato, y=pct, fill=tecnologia)) +
  geom_col(position="stack", width=0.7) +
  scale_fill_manual(values=col_tec, name="Tecnologia") +
  scale_y_continuous(labels=function(x) paste0(x,"%")) +
  labs(title="Elección por estrato socioeconomico",
       x="Estrato", y="Porcentaje") +
  theme_minimal(base_size=12) +
  theme(plot.title=element_text(face="bold"))
ggsave(file.path(ruta_graficos,"g7_eleccion_estrato.png"), g7, width=7, height=5, dpi=150)

# =============================================================================
# 7. GUARDAR BASES PARA FASES SIGUIENTES
# =============================================================================

saveRDS(db_sp,  "datos/db_sp.rds")
saveRDS(db_ind, "datos/db_ind.rds")
