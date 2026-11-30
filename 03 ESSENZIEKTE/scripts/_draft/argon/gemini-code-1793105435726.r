# ==============================================================================
# 02_Essenziekte_modelbouw_uitgebreid.R
# Uitgebreide statistische modelbouw:
#   1. Datacleaning & correctie van overlevingsintervallen
#   2. Survival analyse: Mixed-Effects Cox (coxme) & Discrete-Time cloglog (glmmTMB)
#   3. Trendmodellen:
#      - 3A. Standaard Beta GLMM met Natural Splines & AR(1)
#      - 3B. Ordered Beta GLMM (ordbeta) op exacte [0, 1] schaal (zonder squeezing!)
#      - 3C. Hiërarchisch GAMM (mgcv::bam) met jaar als smoother
#      - 3D. Ordinaal Cumulative Link Mixed Model (ordinal::clmm) op de 5 EU-klassen
# ==============================================================================

library(tidyverse)
library(survival)
library(coxme)
library(glmmTMB)
library(mgcv)
library(ordinal)
library(splines)
library(ggeffects)
library(DHARMa)
library(broom)
library(broom.mixed)

conflicted::conflicts_prefer(dplyr::filter)
conflicted::conflicts_prefer(dplyr::select)
conflicted::conflicts_prefer(dplyr::lag)

# ------------------------------------------------------------------------------
# 1. DATA INLEZEN EN OPSCHONEN
# ------------------------------------------------------------------------------

pad_esmeting <- if (file.exists("df_esmeting.csv")) {
  "df_esmeting.csv"
} else {
  file.path("03 essenziekte", "interim", "df_esmeting.csv")
}

df_raw <- read_csv2(pad_esmeting, show_col_types = FALSE)

med_omtrek_pv36 <- df_raw |> 
  filter(proefvlak_nummer == 36, is.finite(omtrek)) |> 
  pull(omtrek) |> 
  median(na.rm = TRUE)

df_esmeting <- df_raw |> 
  # Verwijder 4 administratieve / links-gecensureerde records zonder tijdreeks
  filter(!boom_id %in% c("416_196", "416_213", "721_32", "214_181")) |> 
  mutate(
    # Corrigeer administratieve 30%-waarde na sterftejaar bij boom 1118_11
    bladverlies = ifelse(boom_id == "1118_11" & jaar > sterftejaar, 100, bladverlies),
    omtrek_clean = ifelse(is.infinite(omtrek) | is.na(omtrek), med_omtrek_pv36, omtrek),
    omtrek_m = omtrek_clean / 100,
    cjaar = jaar - min(jaar),
    fjaar = factor(jaar, levels = as.character(2014:2025)),
    proefvlak_f = factor(proefvlak_nummer),
    boom_f = factor(boom_id),
    waterbeschikbaarheid = factor(waterbeschikbaarheid, levels = c("droog", "nat")),
    textuurgroep = factor(textuurgroep, levels = c("ALG", "EU", "SP", "overige")),
    drainagegroep = factor(drainagegroep, levels = c("abcd", "efghi", "overige")),
    necrose_aanwezig = ifelse(!is.na(necrose_code) & necrose_code > 0, 1, 0),
    waterscheuten_aanwezig = ifelse(!is.na(waterscheuten_code) & waterscheuten_code > 0, 1, 0),
    
    # Schalen voor verschillende trendmodellen:
    prop_bv = bladverlies / 100,                                 # [0, 1] voor ordbeta()
    bladverlies_beta = 0.025 + (bladverlies / 100) * (0.975 - 0.025), # ]0, 1[ voor beta_family()
    bladverliesklasse_ord = factor(
      case_when(
        bladverlies <= 10 ~ "klasse 0 (0-10%)",
        bladverlies <= 25 ~ "klasse 1 (11-25%)",
        bladverlies <= 60 ~ "klasse 2 (26-60%)",
        bladverlies <= 99 ~ "klasse 3 (61-99%)",
        bladverlies == 100 ~ "klasse 4 (100%)"
      ),
      levels = c("klasse 0 (0-10%)", "klasse 1 (11-25%)", "klasse 2 (26-60%)", 
                 "klasse 3 (61-99%)", "klasse 4 (100%)"),
      ordered = TRUE
    )
  )

# ------------------------------------------------------------------------------
# 2. SURVIVAL ANALYSE (COXME & DISCRETE-TIME CLOGLOG)
# ------------------------------------------------------------------------------

df_esmeting_surv <- df_esmeting |> 
  filter(jaar <= sterftejaar) |> 
  group_by(proefvlak_nummer, boom_id) |> 
  arrange(jaar) |> 
  mutate(
    jaar_start = cjaar,
    jaar_stop  = lead(cjaar),
    dt         = jaar_stop - jaar_start,
    dood       = ifelse(lead(bladverlies) == 100 & bladverlies < 100, 1, 0),
    
    # Covariaten aan de start van het interval (t = jaar_start, boom leeft nog!)
    essenmijt_t      = coalesce(essenmijt_aanwezig, 0),
    essenmijt_vorig  = coalesce(lag(essenmijt_aanwezig), essenmijt_t),
    essenmijt_cum    = as.numeric(cummax(essenmijt_t) > 0),
    essenmijt_plot_t = coalesce(essenmijt_druk, 0),
    necrose_t        = coalesce(necrose_aanwezig, 0),
    bladverlies_t    = bladverlies
  ) |> 
  ungroup() |> 
  filter(!is.na(jaar_stop))

# 2.1 Essenmijt modellen (gecorrigeerd zonder lead()-scheiding)
fit_surv_nu        <- coxme(Surv(jaar_start, jaar_stop, dood) ~ essenmijt_t + (1 | proefvlak_nummer), data = df_esmeting_surv)
fit_surv_vorig     <- coxme(Surv(jaar_start, jaar_stop, dood) ~ essenmijt_vorig + (1 | proefvlak_nummer), data = df_esmeting_surv)
fit_surv_cum       <- coxme(Surv(jaar_start, jaar_stop, dood) ~ essenmijt_cum + (1 | proefvlak_nummer), data = df_esmeting_surv)
fit_surv_plot_nu   <- coxme(Surv(jaar_start, jaar_stop, dood) ~ essenmijt_plot_t + (1 | proefvlak_nummer), data = df_esmeting_surv)

# 2.2 Standplaats vs. Symptoompad modellen
fit_surv_site <- coxme(
  Surv(jaar_start, jaar_stop, dood) ~ waterbeschikbaarheid + omtrek_m + (1 | proefvlak_nummer),
  data = df_esmeting_surv
)

fit_surv_pathway <- coxme(
  Surv(jaar_start, jaar_stop, dood) ~ waterbeschikbaarheid + omtrek_m + 
    necrose_t + I(bladverlies_t / 10) + (1 | proefvlak_nummer),
  data = df_esmeting_surv
)

# 2.3 Discrete-Time Complementary Log-Log Survival Model (glmmTMB)
fit_surv_cloglog <- glmmTMB(
  dood ~ ns(jaar_start, df = 2) + waterbeschikbaarheid + omtrek_m + 
    necrose_t + offset(log(dt)) + (1 | proefvlak_nummer),
  family = binomial(link = "cloglog"),
  data = df_esmeting_surv
)

summary(fit_surv_site)
summary(fit_surv_pathway)
summary(fit_surv_cloglog)

# ------------------------------------------------------------------------------
# 3. TRENDMODELLEN VOOR BLADVERLIES
# ------------------------------------------------------------------------------

df_esmeting_ana2 <- df_esmeting |> 
  filter(jaar <= sterftejaar)

# --- 3A. Standaard Beta GLMM: Lineair vs. Spline (glmmTMB) ---
fit_beta_lin <- glmmTMB(
  bladverlies_beta ~ cjaar * waterbeschikbaarheid + omtrek_m + 
    (1 | proefvlak_nummer) + ar1(fjaar + 0 | boom_id),
  family = beta_family(link = "logit"),
  data = df_esmeting_ana2
)

fit_beta_spline <- glmmTMB(
  bladverlies_beta ~ ns(cjaar, df = 2) * waterbeschikbaarheid + omtrek_m + 
    (1 | proefvlak_nummer) + ar1(fjaar + 0 | boom_id),
  family = beta_family(link = "logit"),
  data = df_esmeting_ana2
)

anova(fit_beta_lin, fit_beta_spline)

# --- 3B. AANBEVOLEN ALTERNATIEF 1: Ordered Beta GLMM (ordbeta) ---
# Modelleert exacte proportie [0, 1] inclusief 100% (= 1.0) zonder kunstmatige herschaling!
fit_ordbeta_levend <- glmmTMB(
  prop_bv ~ ns(cjaar, df = 2) * waterbeschikbaarheid + omtrek_m + 
    (1 | proefvlak_nummer) + ar1(fjaar + 0 | boom_id),
  family = ordbeta(link = "logit"),
  data = df_esmeting_ana2
)

fit_ordbeta_volledig <- glmmTMB(
  prop_bv ~ ns(cjaar, df = 2) * waterbeschikbaarheid + omtrek_m + 
    (1 | proefvlak_nummer) + ar1(fjaar + 0 | boom_id),
  family = ordbeta(link = "logit"),
  data = df_esmeting
)

summary(fit_ordbeta_levend)
summary(fit_ordbeta_volledig)

# --- 3C. AANBEVOLEN ALTERNATIEF 2: Hiërarchisch GAMM (mgcv::bam) ---
# Implementeert '# TO DO: JAAR als smoother' met automatische penaliseringsselectie (fREML)
fit_hgam <- bam(
  bladverlies_beta ~ waterbeschikbaarheid + omtrek_m +
    s(jaar, by = waterbeschikbaarheid, k = 8, bs = "tp") +
    s(proefvlak_f, bs = "re") +
    s(boom_f, bs = "re"),
  family = betar(link = "logit"),
  data = df_esmeting_ana2,
  method = "fREML",
  discrete = TRUE
)

summary(fit_hgam)
plot(fit_hgam, pages = 1, shade = TRUE, trans = plogis, shift = coef(fit_hgam)[1])

# --- 3D. AANBEVOLEN ALTERNATIEF 3: Ordinaal Cumulative Link Mixed Model (clmm) ---
# Modelleert de 5 Europese bladverliesklassen (klasse 0 t.e.m. klasse 4) rechtstreeks
fit_clmm <- clmm(
  bladverliesklasse_ord ~ cjaar * waterbeschikbaarheid + omtrek_m + 
    (1 | proefvlak_f) + (1 | boom_f),
  data = df_esmeting_ana2,
  Hess = TRUE,
  nAGQ = 1
)

summary(fit_clmm)

# ------------------------------------------------------------------------------
# 4. DIAGNOSTIEK MET DHARMA
# ------------------------------------------------------------------------------
sim_ordbeta <- simulateResiduals(fittedModel = fit_ordbeta_levend, n = 250)
plot(sim_ordbeta)