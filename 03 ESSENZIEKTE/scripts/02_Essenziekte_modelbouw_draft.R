library(tidyverse)
library(coxme) #survival analyse
library(glmmTMB) #trendmodel
library(ggeffects)
library(readxl)

#TO DO: Data gebruiken maar enkel met het jaar een boom sterft, de 100% daarna negeren.
# JAAR als smoother


df_esmeting <- read_csv2(file.path("03 essenziekte",
                                   "interim",
                                   "df_esmeting.csv"))

# Survival analyse

df_esmeting_surv <- df_esmeting |> 
  group_by(proefvlak_nummer, boom_id) %>%
  arrange(jaar) |> 
  mutate(jaar_start = jaar, 
         jaar_stop = lead(jaar),
         dood = ifelse(lead(bladverlies) == 100 & bladverlies < 100, 1, 0),
         essenmijt_vorigjaar = ifelse(lead(essenmijt_aanwezig) == 1, 1, 0),
         essenmijt_plot = essenmijt_druk,
         essenmijt_plot_vorigjaar = lead(essenmijt_druk))


fit_surv_nu <- coxme(
  Surv(jaar_start, jaar_stop, dood) ~ essenmijt_aanwezig + (1 | proefvlak_nummer),
  data = df_esmeting_surv)

fit_surv_vorig <- coxme(
  Surv(jaar_start, jaar_stop, dood) ~ essenmijt_vorigjaar + (1 | proefvlak_nummer),
  data = df_esmeting_surv)


fit_surv_plot_nu <- coxme(
  Surv(jaar_start, jaar_stop, dood) ~ essenmijt_plot + (1 | proefvlak_nummer),
  data = df_esmeting_surv)

fit_surv_plot_vorig <- coxme(
  Surv(jaar_start, jaar_stop, dood) ~ essenmijt_plot_vorigjaar + (1 | proefvlak_nummer),
  data = df_esmeting_surv)


## Trendmodel (beta distributie)

df_esmeting_ana <- df_esmeting |> 
  mutate(bladverlies = 0.025 + (bladverlies / 100) * (0.975 - 0.025), #]0,1[
         cjaar = jaar - min(jaar),
         fjaar = factor(jaar),
         omtrek = omtrek / 100) |>  
  group_by(proefvlak_nummer, boom_id) |> 
  arrange(jaar) |>
  mutate(essenmijt_vorig = coalesce(lag(essenmijt_aanwezig),
                                        essenmijt_aanwezig),
         essenmijt_druk_vorig = coalesce(lag(essenmijt_druk),
                                             essenmijt_druk)) |> 
  filter(!is.na(omtrek) & omtrek < Inf)







#standaard mixed effect model

fit1full <- glmmTMB(bladverlies ~ 
                 cjaar + 
                 waterbeschikbaarheid + 
                 drainagegroep + 
                 textuurgroep +
                 omtrek + 
                 cjaar : waterbeschikbaarheid +
                 cjaar : drainagegroep + 
                 cjaar : textuurgroep +
                 cjaar: omtrek + 
                 drainagegroep: waterbeschikbaarheid + 
                  (1 | proefvlak_nummer) + 
                   ar1(fjaar + 0 | boom_id),
                family = beta_family(link = "logit"),
                data = df_esmeting_ana)


fit1sel <- glmmTMB(bladverlies ~ 
                      cjaar + 
                      waterbeschikbaarheid + 
                      #drainagegroep + 
                      #textuurgroep +
                      omtrek + 
                      cjaar : waterbeschikbaarheid +
                      #cjaar : drainagegroep + 
                      #cjaar : textuurgroep +
                      cjaar: omtrek + 
                      #drainagegroep: waterbeschikbaarheid + 
                      (1 | proefvlak_nummer) + 
                      ar1(fjaar + 0 | boom_id),
                    family = beta_family(link = "logit"),
                    data = df_esmeting_ana)
summary(fit1sel)

AIC(fit1full, fit1sel)
anova(fit1full, fit1sel)

### Met de bomen enkel het jaar ze sterven nog in de dataset te houden

df_esmeting_ana2 <- df_esmeting_ana |> 
  filter(jaar <= sterftejaar) #levende bomen hebben Inf

fit2full <- glmmTMB(bladverlies ~ 
                      cjaar + 
                      max_essenmijt_druk + 
                      waterbeschikbaarheid + 
                      textuurgroep +
                      omtrek + 
                      cjaar : waterbeschikbaarheid +
                      cjaar:max_essenmijt_druk + 
                      (1 | proefvlak_nummer) + 
                      ar1(fjaar + 0 | boom_id),
                    family = beta_family(link = "logit"),
                    data = df_esmeting_ana2)

fit2sel <- glmmTMB(bladverlies ~ 
                      cjaar + 
                      max_essenmijt_druk + 
                      waterbeschikbaarheid + 
                      #textuurgroep +
                      #omtrek + 
                      cjaar : waterbeschikbaarheid +
                      cjaar:max_essenmijt_druk + 
                      (1 | proefvlak_nummer) + 
                      ar1(fjaar + 0 | boom_id),
                    family = beta_family(link = "logit"),
                    data = df_esmeting_ana2)

anova(fit2full, fit2sel)


ggplot(data.frame(fitted = fitted(fit2sel),
                  residuals = residuals(fit2sel, type = "pearson")),
       aes(x = fitted, y = residuals)) +
  geom_point() +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(x = "Fitted values", y = "Pearson residuals") +
  geom_smooth() +
  theme_minimal()

hist(residuals(fit2sel, type = "pearson"), breaks = 30, main = "Histogram of Pearson residuals", xlab = "Pearson residuals")
qqnorm(residuals(fit2sel, type = "pearson"), main = "Q-Q Plot of Pearson residuals", xlab = "Theoretical Quantiles", ylab = "Sample Quantiles")
qqline(residuals(fit2sel, type = "pearson"), col = "red")

  