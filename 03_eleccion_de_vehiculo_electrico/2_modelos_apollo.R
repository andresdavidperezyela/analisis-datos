# Elección de vehículo eléctrico en Colombia, parte 2: modelos en Apollo
# Logit multinomial, logit anidado, logit mixto, escenarios y elasticidades
# Autores: Andrés David Pérez Yela y Deisy Daniela Usamag
# Curso Estadística Aplicada al Transporte, Universidad Nacional de Colombia, 2026-1

library(apollo)
library(dplyr)
library(ggplot2)
library(tidyr)

# Carpeta de trabajo: la de este archivo. Correr antes 1_descriptivo.R
ruta_graficos <- "graficos"
for (d in c(ruta_graficos, "modelos")) dir.create(d, showWarnings = FALSE)

# =============================================================================
# PREPARACION DE DATOS
# =============================================================================

db_sp <- readRDS("datos/db_sp.rds")

database <- db_sp %>%
  rename(ID = Id) %>%
  mutate(
    av_ICE     = 1L, av_HEV = 1L, av_PHEV = 1L, av_BEV = 1L
  ) %>%
  arrange(ID, situacion) %>%
  as.data.frame()

cat("=== BASE APOLLO ===\n")
cat("Filas:", nrow(database), "| Individuos:", n_distinct(database$ID), "\n")
cat("Elecciones: ICE=", sum(database$choice==1),
    "HEV=", sum(database$choice==2),
    "PHEV=", sum(database$choice==3),
    "BEV=", sum(database$choice==4), "\n\n")

# Paleta de colores del proyecto
col_tec <- c("ICE"="#E74C3C","HEV"="#F39C12","PHEV"="#3498DB","BEV"="#27AE60")

# Funcion para calcular cuotas con softmax directo (rapido y estable)
calcular_cuotas <- function(db, b) {
  V_ICE  <- b["asc_ICE"] +b["b_precio"]*db$C_ICE +b["b_impuest"]*db$I_ICE +b["b_ckm"]*db$CKM_ICE +b["b_aut"]*db$A_ICE
  V_HEV  <- b["asc_HEV"] +b["b_precio"]*db$C_HEV +b["b_impuest"]*db$I_HEV +b["b_ckm"]*db$CKM_HEV +b["b_aut"]*db$A_HEV
  V_PHEV <- b["asc_PHEV"]+b["b_precio"]*db$C_PHEV+b["b_impuest"]*db$I_PHEV+b["b_ckm"]*db$CKM_PHEV+b["b_aut"]*db$A_PHEV+b["b_aut_e"]*db$AE_PHEV+b["b_disp"]*db$D_PHEV
  V_BEV  <- b["asc_BEV"] +b["b_precio"]*db$C_BEV +b["b_impuest"]*db$I_BEV +b["b_ckm"]*db$CKM_BEV +b["b_aut"]*db$A_BEV +b["b_aut_e"]*db$AE_BEV +b["b_disp"]*db$D_BEV
  denom  <- exp(V_ICE)+exp(V_HEV)+exp(V_PHEV)+exp(V_BEV)
  round(c(ICE =mean(exp(V_ICE) /denom),
          HEV =mean(exp(V_HEV) /denom),
          PHEV=mean(exp(V_PHEV)/denom),
          BEV =mean(exp(V_BEV) /denom))*100, 2)
}

# ----------------------------------------------------------------------
# 1. MODELO LOGIT MULTINOMIAL (MNL)
# ----------------------------------------------------------------------


apollo_initialise()

apollo_control <- list(
  modelName       = "MNL_VEA_Colombia",
  modelDescr      = "MNL Preferencias VEA Colombia",
  indivID         = "ID",
  outputDirectory = "modelos",
  panelData       = TRUE,
  nCores          = 1
)

apollo_beta <- c(
  asc_ICE   =  0,
  asc_HEV   =  0,   asc_PHEV  =  0,   asc_BEV   =  0,
  b_precio  = -0.01, b_impuest = -0.10,
  b_ckm     = -0.001, b_aut    =  0.001,
  b_aut_e   =  0.001, b_disp   =  0.10
)
apollo_fixed <- "asc_ICE"

apollo_inputs <- apollo_validateInputs()

apollo_probabilities <- function(apollo_beta, apollo_inputs, functionality="estimate") {
  apollo_attach(apollo_beta, apollo_inputs)
  on.exit(apollo_detach(apollo_beta, apollo_inputs))
  P <- list(); V <- list()
  V[["ICE"]]  <- asc_ICE  + b_precio*C_ICE  + b_impuest*I_ICE  + b_ckm*CKM_ICE  + b_aut*A_ICE
  V[["HEV"]]  <- asc_HEV  + b_precio*C_HEV  + b_impuest*I_HEV  + b_ckm*CKM_HEV  + b_aut*A_HEV
  V[["PHEV"]] <- asc_PHEV + b_precio*C_PHEV + b_impuest*I_PHEV + b_ckm*CKM_PHEV + b_aut*A_PHEV + b_aut_e*AE_PHEV + b_disp*D_PHEV
  V[["BEV"]]  <- asc_BEV  + b_precio*C_BEV  + b_impuest*I_BEV  + b_ckm*CKM_BEV  + b_aut*A_BEV  + b_aut_e*AE_BEV  + b_disp*D_BEV
  mnl <- list(alternatives=c(ICE=1,HEV=2,PHEV=3,BEV=4),
              avail=list(ICE=av_ICE,HEV=av_HEV,PHEV=av_PHEV,BEV=av_BEV),
              choiceVar=choice, utilities=V)
  P[["model"]] <- apollo_mnl(mnl, functionality)
  P <- apollo_panelProd(P, apollo_inputs, functionality)
  P <- apollo_prepareProb(P, apollo_inputs, functionality)
  return(P)
}

cat("Estimando MNL...\n")
model_mnl <- apollo_estimate(apollo_beta, apollo_fixed, apollo_probabilities, apollo_inputs)

apollo_modelOutput(model_mnl, modelOutput_settings=list(printPVal=TRUE))

# Coeficientes y tabla
coef_mnl <- model_mnl$estimate
se_mnl   <- model_mnl$robse[names(coef_mnl)]
t_mnl    <- coef_mnl / se_mnl
p_mnl    <- 2*(1-pnorm(abs(t_mnl)))

tab_mnl <- data.frame(
  Parametro=names(coef_mnl), Estimado=round(coef_mnl,5),
  SE_Rob=round(se_mnl,5), t_rob=round(t_mnl,3), p_valor=round(p_mnl,4),
  Sig=ifelse(p_mnl<0.001,"***",ifelse(p_mnl<0.01,"**",ifelse(p_mnl<0.05,"*","ns")))
)
cat("\n--- Tabla MNL ---\n"); print(tab_mnl)

# WTP
b <- coef_mnl
cat("\n--- Disposicion al Pago (WTP) ---\n")
cat(sprintf("WTP reducir impuesto 1M COP = %.2f M COP equivalente en precio\n", -b["b_impuest"]/b["b_precio"]))
cat(sprintf("WTP por +1 km autonomia total = %.4f M COP\n", -b["b_aut"]/b["b_precio"]))
cat(sprintf("WTP por +1 km autonomia elect = %.4f M COP\n", -b["b_aut_e"]/b["b_precio"]))
cat(sprintf("WTP por +1 unidad estaciones  = %.4f M COP\n", -b["b_disp"]/b["b_precio"]))

# Ajuste
ll_mnl <- model_mnl$LLout; ll_0 <- model_mnl$LL0; k_mnl <- length(coef_mnl) - 1  # sin asc_ICE, que es fija
n_obs <- nrow(database)
cat(sprintf("\nLL(0)=%.2f  LL(final)=%.2f  Rho2=%.4f  AIC=%.2f\n",
            ll_0, ll_mnl, 1-ll_mnl/ll_0, -2*ll_mnl+2*k_mnl))

# Cuotas
cuotas_mnl <- calcular_cuotas(database, coef_mnl)
cuotas_obs <- round(prop.table(table(database$choice))*100, 1)
cat("\n--- Cuotas observadas vs predichas ---\n")
print(data.frame(Alternativa=c("ICE","HEV","PHEV","BEV"),
                 Observada=as.numeric(cuotas_obs),
                 Predicha=cuotas_mnl))

# Graficos MNL
res_plot <- tab_mnl %>%
  filter(Parametro != "asc_ICE") %>%
  mutate(Color=ifelse(p_valor<0.05,"Significativo","No significativo"),
         IC_lo=Estimado-1.96*SE_Rob, IC_hi=Estimado+1.96*SE_Rob)
g13 <- ggplot(res_plot, aes(x=reorder(Parametro,Estimado), y=Estimado, color=Color)) +
  geom_point(size=3.5) +
  geom_errorbar(aes(ymin=IC_lo,ymax=IC_hi), width=0.3, linewidth=0.8) +
  geom_hline(yintercept=0, linetype="dashed", color="gray40") +
  coord_flip() +
  scale_color_manual(values=c("Significativo"="#2C3E50","No significativo"="#BDC3C7"),name="") +
  labs(title="Coeficientes MNL", subtitle="IC 95% robusto", x=NULL, y="Estimado") +
  theme_minimal(base_size=12) + theme(plot.title=element_text(face="bold"),legend.position="bottom")
ggsave(file.path(ruta_graficos,"g13_mnl_coeficientes.png"), g13, width=8, height=5, dpi=150)

cuotas_long <- data.frame(Alternativa=c("ICE","HEV","PHEV","BEV"),
                          Observada=as.numeric(cuotas_obs), Predicha=cuotas_mnl) %>%
  pivot_longer(-Alternativa, names_to="Tipo", values_to="Pct")
g14 <- ggplot(cuotas_long, aes(x=Alternativa,y=Pct,fill=Tipo)) +
  geom_col(position="dodge",width=0.6) +
  geom_text(aes(label=paste0(Pct,"%")),position=position_dodge(0.6),vjust=-0.3,size=3.8,fontface="bold") +
  scale_fill_manual(values=c("Observada"="#2C3E50","Predicha"="#E67E22"),name="") +
  scale_y_continuous(limits=c(0,38),labels=function(x)paste0(x,"%")) +
  labs(title="Cuotas MNL: Observadas vs Predichas",x="Tecnologia",y="%") +
  theme_minimal(base_size=12) + theme(plot.title=element_text(face="bold"),legend.position="bottom")
ggsave(file.path(ruta_graficos,"g14_mnl_cuotas.png"), g14, width=7, height=5, dpi=150)

saveRDS(model_mnl, "modelos/model_mnl.rds")
saveRDS(database,  "datos/database_apollo.rds")

# ----------------------------------------------------------------------
# 2. NESTED LOGIT (NL)
# Nido 1 - Combustion: ICE
# Nido 2 - Electrico:  HEV, PHEV, BEV
# ----------------------------------------------------------------------


apollo_initialise()

apollo_control_nl <- list(
  modelName       = "NL_VEA_Colombia",
  modelDescr      = "Nested Logit VEA Colombia",
  indivID         = "ID",
  outputDirectory = "modelos",
  panelData       = TRUE,
  nCores          = 1
)

apollo_beta_nl <- c(
  asc_ICE     =  0,
  asc_HEV     = -0.26,  asc_PHEV    = -0.59,  asc_BEV     = -0.23,
  b_precio    = -0.006, b_impuest   = -0.130,
  b_ckm       = -0.002, b_aut       =  0.001,
  b_aut_e     =  0.001, b_disp      =  0.450,
  lambda_elec =  0.8    # parametro del nido electrico: esperado en (0,1]
)
apollo_fixed_nl <- "asc_ICE"

apollo_inputs_nl <- apollo_validateInputs(
  apollo_beta=apollo_beta_nl, apollo_fixed=apollo_fixed_nl,
  database=database, apollo_control=apollo_control_nl)

apollo_probabilities_nl <- function(apollo_beta, apollo_inputs, functionality="estimate") {
  apollo_attach(apollo_beta, apollo_inputs); on.exit(apollo_detach(apollo_beta, apollo_inputs))
  P <- list(); V <- list()
  V[["ICE"]]  <- asc_ICE  + b_precio*C_ICE  + b_impuest*I_ICE  + b_ckm*CKM_ICE  + b_aut*A_ICE
  V[["HEV"]]  <- asc_HEV  + b_precio*C_HEV  + b_impuest*I_HEV  + b_ckm*CKM_HEV  + b_aut*A_HEV
  V[["PHEV"]] <- asc_PHEV + b_precio*C_PHEV + b_impuest*I_PHEV + b_ckm*CKM_PHEV + b_aut*A_PHEV + b_aut_e*AE_PHEV + b_disp*D_PHEV
  V[["BEV"]]  <- asc_BEV  + b_precio*C_BEV  + b_impuest*I_BEV  + b_ckm*CKM_BEV  + b_aut*A_BEV  + b_aut_e*AE_BEV  + b_disp*D_BEV
  nl <- list(alternatives=c(ICE=1,HEV=2,PHEV=3,BEV=4),
             avail=list(ICE=av_ICE,HEV=av_HEV,PHEV=av_PHEV,BEV=av_BEV),
             choiceVar=choice, utilities=V,
             nlNests     = list(root=1, combustion=lambda_elec, electrico=lambda_elec),
             nlStructure = list(root=c("combustion","electrico"),
                                combustion=c("ICE"), electrico=c("HEV","PHEV","BEV")))
  P[["model"]] <- apollo_nl(nl, functionality)
  P <- apollo_panelProd(P, apollo_inputs, functionality)
  P <- apollo_prepareProb(P, apollo_inputs, functionality)
  return(P)
}

cat("Estimando Nested Logit...\n")
model_nl <- apollo_estimate(apollo_beta_nl, apollo_fixed_nl,
                            apollo_probabilities_nl, apollo_inputs_nl)

apollo_modelOutput(model_nl, modelOutput_settings=list(printPVal=TRUE))

# Test lambda
lambda_est <- model_nl$estimate["lambda_elec"]
lambda_se  <- model_nl$robse["lambda_elec"]
cat("\n--- Test lambda (nido electrico) ---\n")
cat(sprintf("lambda = %.4f  SE = %.4f\n", lambda_est, lambda_se))
cat(sprintf("H0: lambda=1 (=MNL): t = %.3f -> %s\n",
            (lambda_est-1)/lambda_se,
            ifelse(abs((lambda_est-1)/lambda_se)<1.96,
                   "No se rechaza: NL equivale al MNL",
                   "Se rechaza: NL difiere del MNL")))

# Comparacion MNL vs NL
ll_nl  <- model_nl$LLout; k_nl  <- length(model_nl$estimate) - 1
lrt_nl <- -2*(ll_mnl - ll_nl)
cat("\n--- Comparacion MNL vs NL ---\n")
comp_nl <- data.frame(
  Modelo=c("MNL","Nested Logit"),
  LL    =round(c(ll_mnl, ll_nl), 2),
  Params=c(k_mnl, k_nl),
  AIC   =round(c(-2*ll_mnl+2*k_mnl, -2*ll_nl+2*k_nl), 2),
  Rho2  =round(c(1-ll_mnl/ll_0,     1-ll_nl/ll_0),     4)
)
print(comp_nl)
cat(sprintf("LRT: chi2=%.4f df=%d p=%.4f\n",
            lrt_nl, k_nl-k_mnl, 1-pchisq(lrt_nl, k_nl-k_mnl)))

saveRDS(model_nl, "modelos/model_nl.rds")

# ----------------------------------------------------------------------
# 3. MIXED LOGIT (MMNL)
# Parametros aleatorios:
#   b_precio ~ Lognormal negativa
#   asc_BEV  ~ Normal
#   b_disp   ~ Normal
# ----------------------------------------------------------------------


apollo_initialise()

apollo_control_mmnl <- list(
  modelName       = "MMNL_VEA_Colombia",
  modelDescr      = "Mixed Logit VEA Colombia",
  indivID         = "ID",
  outputDirectory = "modelos",
  panelData       = TRUE,
  mixing          = TRUE,
  nCores          = 1
)

# mu_log_b_precio: log(0.00658) = -5.02 (punto de partida desde MNL)
apollo_beta_mmnl <- c(
  asc_ICE            =  0,
  asc_HEV            = -0.26,   asc_PHEV           = -0.59,
  mu_asc_BEV         = -0.23,   sigma_asc_BEV      =  0.50,
  mu_log_b_precio    = -5.02,   sigma_log_b_precio =  0.50,
  b_impuest          = -0.13,
  b_ckm              = -0.002,  b_aut   =  0.0004,  b_aut_e =  0.0002,
  mu_b_disp          =  0.45,   sigma_b_disp       =  0.30
)
apollo_fixed_mmnl <- "asc_ICE"

apollo_draws_mmnl <- list(
  interDrawsType = "halton", interNDraws    = 500,
  interUnifDraws = c(),      interNormDraws = c("draws_precio","draws_BEV","draws_disp"),
  intraDrawsType = "halton", intraNDraws    = 0,
  intraUnifDraws = c(),      intraNormDraws = c()
)

apollo_randCoeff_mmnl <- function(apollo_beta, apollo_inputs) {
  randcoeff <- list()
  randcoeff[["b_precio"]] <- -exp(mu_log_b_precio + sigma_log_b_precio * draws_precio)
  randcoeff[["asc_BEV"]]  <- mu_asc_BEV  + sigma_asc_BEV  * draws_BEV
  randcoeff[["b_disp"]]   <- mu_b_disp   + sigma_b_disp   * draws_disp
  return(randcoeff)
}

apollo_inputs_mmnl <- apollo_validateInputs(
  apollo_beta=apollo_beta_mmnl, apollo_fixed=apollo_fixed_mmnl,
  database=database, apollo_control=apollo_control_mmnl,
  apollo_draws=apollo_draws_mmnl, apollo_randCoeff=apollo_randCoeff_mmnl)

apollo_probabilities_mmnl <- function(apollo_beta, apollo_inputs, functionality="estimate") {
  apollo_attach(apollo_beta, apollo_inputs); on.exit(apollo_detach(apollo_beta, apollo_inputs))
  P <- list(); V <- list()
  V[["ICE"]]  <- asc_ICE  + b_precio*C_ICE  + b_impuest*I_ICE  + b_ckm*CKM_ICE  + b_aut*A_ICE
  V[["HEV"]]  <- asc_HEV  + b_precio*C_HEV  + b_impuest*I_HEV  + b_ckm*CKM_HEV  + b_aut*A_HEV
  V[["PHEV"]] <- asc_PHEV + b_precio*C_PHEV + b_impuest*I_PHEV + b_ckm*CKM_PHEV + b_aut*A_PHEV + b_aut_e*AE_PHEV + b_disp*D_PHEV
  V[["BEV"]]  <- asc_BEV  + b_precio*C_BEV  + b_impuest*I_BEV  + b_ckm*CKM_BEV  + b_aut*A_BEV  + b_aut_e*AE_BEV  + b_disp*D_BEV
  mnl <- list(alternatives=c(ICE=1,HEV=2,PHEV=3,BEV=4),
              avail=list(ICE=av_ICE,HEV=av_HEV,PHEV=av_PHEV,BEV=av_BEV),
              choiceVar=choice, utilities=V)
  P[["model"]] <- apollo_mnl(mnl, functionality)
  P <- apollo_panelProd(P, apollo_inputs, functionality)
  P <- apollo_avgInterDraws(P, apollo_inputs, functionality)
  P <- apollo_prepareProb(P, apollo_inputs, functionality)
  return(P)
}

cat("Estimando Mixed Logit (2-5 minutos)...\n")
model_mmnl <- apollo_estimate(apollo_beta_mmnl, apollo_fixed_mmnl,
                              apollo_probabilities_mmnl, apollo_inputs_mmnl)

apollo_modelOutput(model_mmnl, modelOutput_settings=list(printPVal=TRUE))

# Distribucion de b_precio
mu_p  <- model_mmnl$estimate["mu_log_b_precio"]
sig_p <- abs(model_mmnl$estimate["sigma_log_b_precio"])
cat("\n--- Distribucion b_precio (lognormal negativa) ---\n")
cat(sprintf("mu_log=%.4f  sigma_log=%.4f\n", mu_p, sig_p))
cat(sprintf("Media   = -exp(mu+sigma2/2) = %.6f\n", -exp(mu_p+sig_p^2/2)))
cat(sprintf("Mediana = -exp(mu)          = %.6f\n", -exp(mu_p)))

# Comparacion de los tres modelos
ll_mmnl <- model_mmnl$LLout; k_mmnl <- length(model_mmnl$estimate) - 1
lrt_mmnl <- -2*(ll_mnl-ll_mmnl)
cat("\n--- Comparacion MNL vs NL vs Mixed Logit ---\n")
comp_all <- data.frame(
  Modelo =c("MNL","Nested Logit","Mixed Logit"),
  LL     =round(c(ll_mnl, ll_nl, ll_mmnl), 2),
  Params =c(k_mnl, k_nl, k_mmnl),
  AIC    =round(c(-2*ll_mnl+2*k_mnl, -2*ll_nl+2*k_nl, -2*ll_mmnl+2*k_mmnl), 2),
  Rho2   =round(c(1-ll_mnl/ll_0, 1-ll_nl/ll_0, 1-ll_mmnl/ll_0), 4)
)
print(comp_all)
cat(sprintf("LRT MNL vs MMNL: chi2=%.3f df=%d p=%.4f\n",
            lrt_mmnl, k_mmnl-k_mnl, 1-pchisq(lrt_mmnl, k_mmnl-k_mnl)))

# Grafico comparacion de modelos
g_comp <- ggplot(comp_all, aes(x=reorder(Modelo,Rho2), y=Rho2, fill=Modelo)) +
  geom_col(width=0.5, show.legend=FALSE) +
  geom_text(aes(label=sprintf("%.4f",Rho2)), vjust=-0.3, size=4, fontface="bold") +
  scale_fill_manual(values=c("MNL"="#BDC3C7","Nested Logit"="#E67E22","Mixed Logit"="#2980B9")) +
  labs(title="Comparacion Rho2: MNL vs NL vs Mixed Logit",
       x=NULL, y="Rho2 vs partes iguales") +
  theme_minimal(base_size=13) + theme(plot.title=element_text(face="bold"))
ggsave(file.path(ruta_graficos,"g_comp_modelos.png"), g_comp, width=7, height=5, dpi=150)

saveRDS(model_mmnl, "modelos/model_mmnl.rds")

# ----------------------------------------------------------------------
# 4. ESCENARIOS DE POLITICA PUBLICA
# Basados en coeficientes MNL (modelo base para simulacion)
# ----------------------------------------------------------------------


b <- model_mnl$estimate
cuotas_base <- calcular_cuotas(database, b)
cat("Cuotas base:\n"); print(cuotas_base)

# E1: Subsidio 20% en precio BEV
c1 <- calcular_cuotas(database %>% mutate(C_BEV = C_BEV * 0.80), b)

# E2: Exención total impuesto BEV
c2 <- calcular_cuotas(database %>% mutate(I_BEV = 0), b)

# E3: Duplicar disponibilidad de estaciones PHEV y BEV
c3 <- calcular_cuotas(database %>% mutate(D_PHEV=pmin(D_PHEV*2,1), D_BEV=pmin(D_BEV*2,1)), b)

# E4: Exención impuesto BEV y PHEV
c4 <- calcular_cuotas(database %>% mutate(I_BEV=0, I_PHEV=0), b)

# E5: Política combinada
c5 <- calcular_cuotas(database %>% mutate(
  C_BEV =C_BEV *0.80, C_PHEV=C_PHEV*0.90,
  I_BEV =0,           I_PHEV=I_PHEV*0.50,
  D_PHEV=pmin(D_PHEV*2,1), D_BEV=pmin(D_BEV*2,1)), b)

# Tabla resumen
escenarios <- data.frame(
  Escenario = c("Base (modelo)","E1: Subsidio 20% precio BEV",
                "E2: Exención impuesto BEV","E3: 2x disponibilidad estaciones",
                "E4: Exención impuesto BEV+PHEV","E5: Política combinada"),
  ICE  = c(cuotas_base["ICE"], c1["ICE"],c2["ICE"],c3["ICE"],c4["ICE"],c5["ICE"]),
  HEV  = c(cuotas_base["HEV"], c1["HEV"],c2["HEV"],c3["HEV"],c4["HEV"],c5["HEV"]),
  PHEV = c(cuotas_base["PHEV"],c1["PHEV"],c2["PHEV"],c3["PHEV"],c4["PHEV"],c5["PHEV"]),
  BEV  = c(cuotas_base["BEV"], c1["BEV"],c2["BEV"],c3["BEV"],c4["BEV"],c5["BEV"])
)
escenarios$EV_total <- escenarios$HEV + escenarios$PHEV + escenarios$BEV

cat("\n=== TABLA RESUMEN ESCENARIOS ===\n")
print(escenarios)

# G17: Cuotas por escenario (barras apiladas)
esc_long <- escenarios %>%
  select(Escenario,ICE,HEV,PHEV,BEV) %>%
  pivot_longer(-Escenario, names_to="Tecnologia", values_to="Cuota") %>%
  mutate(Tecnologia=factor(Tecnologia,levels=c("BEV","PHEV","HEV","ICE")),
         Escenario=factor(Escenario, levels=rev(escenarios$Escenario)))

g17 <- ggplot(esc_long, aes(x=Escenario, y=Cuota, fill=Tecnologia)) +
  geom_col(position="stack", width=0.72) +
  geom_text(aes(label=paste0(round(Cuota,1),"%")),
            position=position_stack(vjust=0.5), size=3.2, color="white", fontface="bold") +
  coord_flip() +
  scale_fill_manual(values=col_tec, name="") +
  scale_y_continuous(labels=function(x) paste0(x,"%"), limits=c(0,105)) +
  labs(title="Cuotas de mercado por escenario de política pública",
       subtitle="Modelo MNL | Encuesta en 5 ciudades de Colombia",
       x=NULL, y="Cuota de mercado (%)") +
  theme_minimal(base_size=12) +
  theme(plot.title=element_text(face="bold"), legend.position="bottom")
ggsave(file.path(ruta_graficos,"g17_escenarios_cuotas.png"), g17, width=11, height=6, dpi=150)

# G18: Incremento en adopcion EV por escenario
esc_delta <- escenarios[-1,] %>%
  mutate(Delta_EV = EV_total - escenarios$EV_total[1],
         Esc_lbl  = c("Subsidio 20%\nprecio BEV","Exención imp.\nBEV",
                      "2x estaciones\nPHEV y BEV","Exención imp.\nBEV + PHEV",
                      "Política\ncombinada"))

g18 <- ggplot(esc_delta, aes(x=reorder(Esc_lbl,Delta_EV), y=Delta_EV)) +
  geom_col(width=0.6, fill="#27AE60") +
  geom_text(aes(label=paste0("+",sprintf("%.2f",Delta_EV)," pp")),
            hjust=-0.1, size=4, fontface="bold", color="#2C3E50") +
  coord_flip() +
  scale_y_continuous(limits=c(0, max(esc_delta$Delta_EV)*1.4)) +
  labs(title="Impacto sobre adopcion de vehiculos electricos",
       subtitle="Cambio en puntos porcentuales vs base | EV total = HEV+PHEV+BEV",
       x=NULL, y="Incremento cuota EV (pp)") +
  theme_minimal(base_size=12) +
  theme(plot.title=element_text(face="bold"))
ggsave(file.path(ruta_graficos,"g18_escenarios_delta_ev.png"), g18, width=9, height=5, dpi=150)

# =============================================================================
# 5. ELASTICIDADES DIRECTAS Y CRUZADAS (MNL)
# =============================================================================

cat("ELASTICIDADES PRECIO DE COMPRA - MNL\n")

# En MNL la elasticidad directa es:  e_ii = b_precio * x_i * (1 - P_i)
# La elasticidad cruzada es:         e_ij = -b_precio * x_j * P_j
# Donde x_i es el nivel del atributo y P_i la probabilidad de eleccion

b     <- model_mnl$estimate
b_p   <- b["b_precio"]

# Calcular probabilidades promedio
V_ICE  <- b["asc_ICE"]+b["b_precio"]*database$C_ICE +b["b_impuest"]*database$I_ICE +b["b_ckm"]*database$CKM_ICE +b["b_aut"]*database$A_ICE
V_HEV  <- b["asc_HEV"]+b["b_precio"]*database$C_HEV +b["b_impuest"]*database$I_HEV +b["b_ckm"]*database$CKM_HEV +b["b_aut"]*database$A_HEV
V_PHEV <- b["asc_PHEV"]+b["b_precio"]*database$C_PHEV+b["b_impuest"]*database$I_PHEV+b["b_ckm"]*database$CKM_PHEV+b["b_aut"]*database$A_PHEV+b["b_aut_e"]*database$AE_PHEV+b["b_disp"]*database$D_PHEV
V_BEV  <- b["asc_BEV"]+b["b_precio"]*database$C_BEV +b["b_impuest"]*database$I_BEV +b["b_ckm"]*database$CKM_BEV +b["b_aut"]*database$A_BEV +b["b_aut_e"]*database$AE_BEV +b["b_disp"]*database$D_BEV
denom  <- exp(V_ICE)+exp(V_HEV)+exp(V_PHEV)+exp(V_BEV)

P_ICE  <- mean(exp(V_ICE) /denom)
P_HEV  <- mean(exp(V_HEV) /denom)
P_PHEV <- mean(exp(V_PHEV)/denom)
P_BEV  <- mean(exp(V_BEV) /denom)

X_ICE  <- mean(database$C_ICE)
X_HEV  <- mean(database$C_HEV)
X_PHEV <- mean(database$C_PHEV)
X_BEV  <- mean(database$C_BEV)

# Matriz de elasticidades
# Diagonal = directas, fuera diagonal = cruzadas
# Para MNL: e_ij (j != i) = -b_precio * X_j * P_j (igual para todo i != j)
alts   <- c("ICE","HEV","PHEV","BEV")
probs  <- c(P_ICE, P_HEV, P_PHEV, P_BEV)
precios<- c(X_ICE, X_HEV, X_PHEV, X_BEV)

mat_elas <- matrix(NA, 4, 4, dimnames=list(
  paste0("Demanda_",alts), paste0("Precio_",alts)))

for (i in 1:4) {
  for (j in 1:4) {
    if (i == j) {
      # Elasticidad directa
      mat_elas[i,j] <- round(b_p * precios[j] * (1 - probs[i]), 3)
    } else {
      # Elasticidad cruzada (MNL: igual para todos i != j)
      mat_elas[i,j] <- round(-b_p * precios[j] * probs[j], 3)
    }
  }
}

cat("Matriz de elasticidades precio de compra:\n")
cat("  Filas = cambio en demanda de alternativa X\n")
cat("  Cols  = ante cambio de 1% en precio de alternativa Y\n\n")
print(mat_elas)

cat("\nInterpretacion:\n")
cat(sprintf("  Diagonal (directas): aumento 1%% precio ICE -> demanda ICE cambia %.3f%%\n",
            mat_elas["Demanda_ICE","Precio_ICE"]))
cat(sprintf("  Cruzada:             aumento 1%% precio BEV -> demanda ICE cambia %.3f%%\n",
            mat_elas["Demanda_ICE","Precio_BEV"]))
cat(sprintf("  Cruzada:             aumento 1%% precio BEV -> demanda HEV cambia %.3f%%\n",
            mat_elas["Demanda_HEV","Precio_BEV"]))

# Grafico de elasticidades
elas_df <- as.data.frame(mat_elas) %>%
  mutate(Demanda = rownames(mat_elas)) %>%
  pivot_longer(-Demanda, names_to="Precio_alt", values_to="Elasticidad") %>%
  mutate(Tipo = ifelse(gsub("Demanda_","",Demanda)==gsub("Precio_","",Precio_alt),
                       "Directa","Cruzada"),
         Demanda    = gsub("Demanda_","",Demanda),
         Precio_alt = gsub("Precio_","",Precio_alt))

g_elas <- ggplot(elas_df, aes(x=Precio_alt, y=Demanda, fill=Elasticidad)) +
  geom_tile(color="white", linewidth=0.8) +
  geom_text(aes(label=sprintf("%.3f", Elasticidad)),
            size=4.5, fontface="bold",
            color=ifelse(abs(elas_df$Elasticidad)>0.3,"white","black")) +
  scale_fill_gradient2(low="#C0392B", mid="white", high="#2980B9",
                       midpoint=0, name="Elasticidad") +
  labs(title="Matriz de elasticidades precio de compra (MNL)",
       subtitle="Filas = demanda afectada | Columnas = precio que cambia 1%",
       x="Precio que cambia 1%", y="Demanda afectada") +
  theme_minimal(base_size=13) +
  theme(plot.title=element_text(face="bold"))
ggsave(file.path(ruta_graficos,"g_elasticidades_precio.png"),
       g_elas, width=7, height=5, dpi=150)
