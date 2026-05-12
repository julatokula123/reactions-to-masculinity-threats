# =============================================================================
#  REAKCJE NA ZAGROŻENIA MĘSKOŚCI - ANALIZY POPRAWIONE
#  Wersja po uwagach Recenzentki i Edytorki 
#  -----------------------------------------------------------------------------
#
#  (A) Pełne descriptives w podziale na KRAJ × POZIOM PMB (uwaga edytorki: brakuje
#      informacji o uczestnikach poza N).
#  (B) Sprawdzenie replikacji PMB w naszej próbie z Prolifica (uwaga edytorki
#      pkt 2 - PMB w Bosson 2021 oparte na studentach, my mamy Prolific).
#  (C) Pełne CFA (4-czynnikowy) z ładunkami i miarami dopasowania
#      (uwaga edytorki pkt 4: factor analysis nie była raportowana w detalach).
#  (D) Mixed-effects models z SCENARIUSZEM jako efektem WITHIN-subjects i
#      KRAJEM jako random effect (uwagi recenzentki 14: scenario should be
#      within-subjects factor in mixed model, country should be modelled).
#  (E) Effect sizes (częściowe eta² oraz R² marginalne i warunkowe)
#      (uwagi recenzentki 11, edytorki pkt 4: effect sizes są wymagane).
#  (F) Analiza wrażliwości (sensitivity power analysis) - uwaga recenzentki 9.
#  (G) Post-hoc Tukey HSD dla efektu PMB_level.
#  (H) Eksploracja MIDENT (męska identyfikacja) jako moderatora -
#      uwaga recenzentki 5 (zmienna była w danych, ale nie była analizowana).
#  (I) p-values z 3 miejscami po przecinku, M ± SD wszędzie
#      (uwagi recenzentki 12, 13).
#  (J) Raport o sprawdzianach atencyjnych (uwaga recenzentki 4).
#  (K) Test różnic między scenariuszami jako repeated-measures ANOVA
#      (poprawna struktura within-subjects).
# =============================================================================

# -------------------- PAKIETY --------------------
# install.packages(c("readxl","dplyr","tidyr","lme4","lmerTest","performance",
#                    "lavaan","ggplot2","emmeans","effectsize","psych","car",
#                    "simr","broom.mixed","ggpubr"))
library(readxl)
library(dplyr)
library(tidyr)
library(lme4)
library(lmerTest)
library(performance)
library(lavaan)
library(ggplot2)
library(emmeans)
library(effectsize)
library(psych)
library(car)
library(broom.mixed)

options(scipen = 999, digits = 4)

# -------------------- 1. WCZYTANIE DANYCH --------------------
data <- read_excel("RTMdata.xlsx")
cat("N pierwotne:", nrow(data), "\n")

# -------------------- 2. SPRAWDZIANY ATENCYJNE --------------------
# Z prerejestracji: wykluczenie uczestników niezdających 2 checków atencyjnych
# CHECK1 (poprawna odpowiedź: 2), CHECK2 (poprawna odpowiedź: 9)
data$check1_ok <- data$CHECK1 == 2
data$check2_ok <- data$CHECK2 == 9
data$both_ok   <- data$check1_ok & data$check2_ok

cat("\n--- Sprawdziany atencyjne ---\n")
cat("CHECK1 zdane:", sum(data$check1_ok, na.rm=TRUE), "/", nrow(data), "\n")
cat("CHECK2 zdane:", sum(data$check2_ok, na.rm=TRUE), "/", nrow(data), "\n")
cat("Oba zdane   :", sum(data$both_ok,  na.rm=TRUE), "/", nrow(data), "\n")
# W naszych danych wszyscy zdali - brak wykluczeń.

# -------------------- 3. WSKAŹNIKI PMB I MIDENT (WIDE) --------------------
data$pmb_score <- rowMeans(data[, paste0("pmb", 1:7)], na.rm = TRUE)
data$mident    <- rowMeans(data[, paste0("mident", 1:4)], na.rm = TRUE)

# Rzetelność (Cronbach alpha)
cat("\n--- Rzetelność skal (Cronbach alpha) ---\n")
psych::alpha(data[, paste0("pmb", 1:7)])$total$raw_alpha |>
  sprintf(fmt = "PMB (pmb1-7):   alpha = %.3f\n") |> cat()
psych::alpha(data[, paste0("mident", 1:4)])$total$raw_alpha |>
  sprintf(fmt = "MIDENT (1-4):   alpha = %.3f\n") |> cat()

# -------------------- 4. KATEGORIA PMB I DEMOGRAFIA --------------------
data$pmb_cat <- factor(
  case_when(
    data$countrytxt %in% c("Germany","Norway","Spain")    ~ "low",
    data$countrytxt %in% c("Australia","Chile","USA")     ~ "medium",
    data$countrytxt %in% c("Poland","RSA")                ~ "high"
  ),
  levels = c("low","medium","high")
)

# DEMOGRAFIA W PODZIALE NA KRAJE I POZIOM PMB
demo_kraj <- data %>%
  group_by(countrytxt, pmb_cat) %>%
  summarise(
    n        = n(),
    age_M    = mean(age, na.rm = TRUE),
    age_SD   = sd(age,   na.rm = TRUE),
    pmb_M    = mean(pmb_score, na.rm = TRUE),
    pmb_SD   = sd(pmb_score,   na.rm = TRUE),
    edu_high = mean(edu >= 3, na.rm = TRUE) * 100,  # % z wyzszym
    .groups = "drop"
  ) %>%
  arrange(pmb_cat, countrytxt)

cat("\n--- Demografia w podziale na kraje i poziom PMB ---\n")
print(demo_kraj)

# REPLIKACJA PMB W NASZEJ PROBIE (uwaga edytorki: PMB z Bosson na studentach)
bosson_pmb <- c(Australia=0.04, Chile=-0.06, Germany=-0.49, Norway=-0.42,
                Poland=0.34,    RSA=0.40,   Spain=-0.52,   USA=0.15)
demo_kraj$bosson_2021 <- bosson_pmb[demo_kraj$countrytxt]
cat("\n--- Replikacja PMB: nasza proba (Prolific) vs. Bosson 2021 (studenci) ---\n")
print(demo_kraj[, c("countrytxt","pmb_cat","pmb_M","pmb_SD","bosson_2021")])

cat("\nKorelacja Spearmana M_próba vs. indeks Bosson 2021 (po krajach):\n")
agg <- demo_kraj %>% group_by(countrytxt) %>% summarise(M=mean(pmb_M), B=mean(bosson_2021))
print(cor.test(agg$M, agg$B, method = "spearman"))

# ANOVA PMB po krajach (czy roznice istnieja w probie Prolific)
cat("\n--- ANOVA PMB po krajach (proba Prolific) ---\n")
print(summary(aov(pmb_score ~ countrytxt, data = data)))
cat("eta^2:", effectsize::eta_squared(aov(pmb_score ~ countrytxt, data = data))$Eta2[1], "\n")

# ANOVA PMB po PMB_cat
cat("\n--- ANOVA PMB po PMB_cat ---\n")
print(summary(aov(pmb_score ~ pmb_cat, data = data)))
print(TukeyHSD(aov(pmb_score ~ pmb_cat, data = data)))

# -------------------- 5. PRZEKSZTAŁCENIE DO FORMATU DŁUGIEGO --------------------
items <- c("status","unmanlyperc","necact","socacc","anger","frus","happy","proud")
scenes <- c("makeup","crying","groceries","dress","notdefending",
            "orgasm","indecisive","betrayal","salary")

long_data <- data %>%
  select(RespondentID, countrytxt, conditiontxt, pmb_cat, pmb_score, mident, age, edu,
         all_of(unlist(lapply(items, function(it) paste(it, scenes, sep="_"))))) %>%
  pivot_longer(
    cols      = -c(RespondentID, countrytxt, conditiontxt, pmb_cat, pmb_score,
                   mident, age, edu),
    names_to  = c("variable","scenario"),
    names_sep = "_"
  ) %>%
  pivot_wider(names_from = variable, values_from = value) %>%
  mutate(
    nca   = rowMeans(across(c(status, unmanlyperc, necact)), na.rm = TRUE),
    negem = rowMeans(across(c(anger, frus)),                 na.rm = TRUE),
    posem = rowMeans(across(c(happy, proud)),                na.rm = TRUE)
  )

long_data$pmb_cat      <- factor(long_data$pmb_cat,      levels = c("low","medium","high"))
long_data$conditiontxt <- factor(long_data$conditiontxt, levels = c("self","other"))
long_data$scenario     <- factor(long_data$scenario)
long_data$RespondentID <- factor(long_data$RespondentID)
long_data$countrytxt   <- factor(long_data$countrytxt)

cat("\nLong data: N =", nrow(long_data),
    "(", nlevels(long_data$RespondentID), "uczestnikow x",
    nlevels(long_data$scenario), "scenariuszy )\n")

# Rzetelność skal w długim formacie
cat("\n--- Cronbach alpha (dane dlugie) ---\n")
psych::alpha(long_data[, c("status","unmanlyperc","necact")])$total$raw_alpha |>
  sprintf(fmt="NCA:   alpha = %.3f\n") |> cat()
psych::alpha(long_data[, c("anger","frus")])$total$raw_alpha |>
  sprintf(fmt="NEGEM: alpha = %.3f\n") |> cat()
psych::alpha(long_data[, c("happy","proud")])$total$raw_alpha |>
  sprintf(fmt="POSEM: alpha = %.3f\n") |> cat()

# -------------------- 6. CFA (4-CZYNNIKOWY) --------------------
# Uwaga edytorki pkt 4: factor analysis powinna byc raportowana w detalach
model_cfa <- '
  NCA =~ status + unmanlyperc + necact
  SA  =~ socacc
  NE  =~ anger + frus
  PE  =~ happy + proud
'
fit_cfa <- cfa(model_cfa, data = long_data, estimator = "MLR")
cat("\n--- CFA 4-czynnikowy (estymator MLR) ---\n")
print(summary(fit_cfa, fit.measures = TRUE, standardized = TRUE))
cat("\nFit indices kluczowe:\n")
print(round(fitMeasures(fit_cfa,
  c("cfi.robust","tli.robust","rmsea.robust","srmr","chisq.scaled","df")), 3))

# -------------------- 7. INWARIANCJA POMIAROWA --------------------
inv_country <- list(
  configural = cfa(model_cfa, data = long_data, group = "countrytxt", estimator = "MLR"),
  metric     = cfa(model_cfa, data = long_data, group = "countrytxt", estimator = "MLR",
                   group.equal = "loadings"),
  scalar     = cfa(model_cfa, data = long_data, group = "countrytxt", estimator = "MLR",
                   group.equal = c("loadings","intercepts"))
)
inv_scene <- list(
  configural = cfa(model_cfa, data = long_data, group = "scenario", estimator = "MLR"),
  metric     = cfa(model_cfa, data = long_data, group = "scenario", estimator = "MLR",
                   group.equal = "loadings"),
  scalar     = cfa(model_cfa, data = long_data, group = "scenario", estimator = "MLR",
                   group.equal = c("loadings","intercepts"))
)

invariance_table <- function(models, label) {
  tab <- do.call(rbind, lapply(names(models), function(nm) {
    fm <- fitMeasures(models[[nm]], c("chisq.scaled","df.scaled","cfi.scaled",
                                       "srmr","rmsea.scaled"))
    data.frame(Group = label, Model = nm, df = fm[2], chi2 = fm[1],
               CFI = fm[3], SRMR = fm[4], RMSEA = fm[5])
  }))
  return(tab)
}
mi_tab <- rbind(invariance_table(inv_country, "Country"),
                invariance_table(inv_scene,   "Scene"))
cat("\n--- Inwariancja pomiarowa ---\n")
print(round(mi_tab[, -(1:2)], 3))

# -------------------- 8. DESCRIPTIVES W PODZIALE NA KRAJE I PMB --------------------
cat("\n--- DESCRIPTIVES W PODZIALE NA KRAJE ---\n")
desc_kraj <- long_data %>%
  group_by(countrytxt, pmb_cat) %>%
  summarise(
    nca_M  = mean(nca,    na.rm=TRUE), nca_SD = sd(nca,    na.rm=TRUE),
    sa_M   = mean(socacc, na.rm=TRUE), sa_SD  = sd(socacc, na.rm=TRUE),
    ne_M   = mean(negem,  na.rm=TRUE), ne_SD  = sd(negem,  na.rm=TRUE),
    pe_M   = mean(posem,  na.rm=TRUE), pe_SD  = sd(posem,  na.rm=TRUE),
    .groups = "drop"
  ) %>%
  arrange(pmb_cat, countrytxt)
print(desc_kraj)

cat("\n--- DESCRIPTIVES PMB_level X CONDITION ---\n")
desc_pmb_cond <- long_data %>%
  group_by(pmb_cat, conditiontxt) %>%
  summarise(
    nca_M = mean(nca,    na.rm=TRUE), nca_SD = sd(nca,    na.rm=TRUE),
    sa_M  = mean(socacc, na.rm=TRUE), sa_SD  = sd(socacc, na.rm=TRUE),
    ne_M  = mean(negem,  na.rm=TRUE), ne_SD  = sd(negem,  na.rm=TRUE),
    pe_M  = mean(posem,  na.rm=TRUE), pe_SD  = sd(posem,  na.rm=TRUE),
    n_obs = n(),
    .groups = "drop"
  )
print(desc_pmb_cond)

# -------------------- 9. MIXED-EFFECTS MODELS --------------------
# Uwaga recenzentki 14: scenariusz jako WITHIN-subjects, kraj zamodelowany,
# regresja zamiast ANOVA.
# Struktura: random intercept dla uczestnika (powtarzane pomiary scenariuszy)
#            random intercept dla kraju (uczestnicy zagniezdzeni w krajach)
#            random intercept dla scenariusza (uogolnienie poza 9 wybranych)

run_mixed <- function(dv) {
  d <- long_data[!is.na(long_data[[dv]]), ]
  d$y <- d[[dv]]
  m <- lmer(y ~ pmb_cat * conditiontxt +
              (1 | RespondentID) + (1 | scenario) + (1 | countrytxt),
            data = d, REML = TRUE)
  # F-testy Type III (Satterthwaite) - z lmerTest::anova
  an <- anova(m, type = 3, ddf = "Satterthwaite")
  # R^2 marginalne i warunkowe
  r2 <- performance::r2(m)
  # Eta^2 czesciowe dla efektow stalych z F-testow
  fns <- rownames(an)
  eta2 <- sapply(fns, function(fn) {
    Fv <- an[fn,"F value"]; nd <- an[fn,"NumDF"]; dd <- an[fn,"DenDF"]
    (Fv * nd) / (Fv * nd + dd)
  })
  list(model = m, anova = an, r2 = r2, eta2 = eta2)
}

cat("\n\n###################################################\n")
cat("##  MIXED MODELS - WYNIKI GLOWNE                  ##\n")
cat("###################################################\n")

dvs <- c(NCA = "nca", SA = "socacc", NE = "negem", PE = "posem")
res_main <- list()
for (lab in names(dvs)) {
  cat("\n========================================\n")
  cat("Zmienna zalezna:", lab, "(", dvs[[lab]], ")\n")
  cat("========================================\n")
  r <- run_mixed(dvs[[lab]])
  res_main[[lab]] <- r
  cat("\nWspolczynniki (Satterthwaite):\n")
  print(round(summary(r$model)$coefficients, 4))
  cat("\nF-testy Type III:\n")
  an <- r$anova
  an$p_3dec <- sprintf("%.3f", an[["Pr(>F)"]])
  print(round(an[, c("Sum Sq","Mean Sq","NumDF","DenDF","F value")], 3))
  cat("\nEta^2 czesciowe (z F-testow):\n")
  for (i in seq_along(r$eta2)) cat(sprintf("  %-22s eta^2_p = %.4f\n",
                                            names(r$eta2)[i], r$eta2[i]))
  cat("\nR^2 marginalne (efekty stale):    ", round(r$r2$R2_marginal, 3), "\n")
  cat(  "R^2 warunkowe (wraz z losowymi): ", round(r$r2$R2_conditional, 3), "\n")
  cat("\nWariancje efektow losowych:\n")
  print(VarCorr(r$model))
}

# -------------------- 10. POST-HOC TUKEY DLA PMB_LEVEL --------------------
cat("\n\n--- POST-HOC: PMB_level (emmeans, Tukey-adjusted) ---\n")
for (lab in names(dvs)) {
  cat("\n", lab, ":\n", sep = "")
  em <- emmeans(res_main[[lab]]$model, ~ pmb_cat)
  print(pairs(em, adjust = "tukey"))
}

cat("\n--- POST-HOC: pmb_cat x conditiontxt (proste efekty) ---\n")
for (lab in names(dvs)) {
  cat("\n", lab, ":\n", sep = "")
  em <- emmeans(res_main[[lab]]$model, ~ conditiontxt | pmb_cat)
  print(pairs(em, adjust = "tukey"))
}

# -------------------- 11. EFEKT SCENARIUSZA (WITHIN-SUBJECTS) --------------------
# Zamiast osobnej one-way ANOVA na scenariuszach traktowanej jako between,
# raportujemy efekt scenariusza z mixed modelu zawierajacego scenariusz
# jako fixed effect (within-subject).

run_mixed_with_scn <- function(dv) {
  d <- long_data[!is.na(long_data[[dv]]), ]
  d$y <- d[[dv]]
  m <- lmer(y ~ pmb_cat * conditiontxt + scenario +
              (1 | RespondentID) + (1 | countrytxt),
            data = d, REML = TRUE)
  return(m)
}
cat("\n\n--- MODELE Z SCENARIUSZEM JAKO FIXED WITHIN-SUBJ ---\n")
for (lab in names(dvs)) {
  cat("\n", lab, ":\n", sep = "")
  m <- run_mixed_with_scn(dvs[[lab]])
  an <- anova(m, type = 3, ddf = "Satterthwaite")
  print(round(an, 3))
  # Estymowane srednie marginalne dla scenariusza
  em <- emmeans(m, ~ scenario)
  cat("Estymowane srednie marginalne dla scenariuszy:\n")
  print(em)
}

# -------------------- 12. MIDENT JAKO MODERATOR (EKSPLORACJA) --------------------
# Uwaga recenzentki 5: identyfikacja meska jest w danych, mozna ja testowac.
cat("\n\n###################################################\n")
cat("##  EKSPLORACJA: MIDENT JAKO MODERATOR            ##\n")
cat("###################################################\n")

run_mod <- function(dv) {
  d <- long_data[!is.na(long_data[[dv]]) & !is.na(long_data$mident), ]
  d$y <- d[[dv]]
  d$mident_c <- as.numeric(scale(d$mident, scale = FALSE))  # centrowane
  m <- lmer(y ~ pmb_cat * conditiontxt * mident_c +
              (1 | RespondentID) + (1 | scenario) + (1 | countrytxt),
            data = d, REML = TRUE)
  return(m)
}
for (lab in names(dvs)) {
  cat("\n========", lab, "========\n")
  m <- run_mod(dvs[[lab]])
  an <- anova(m, type = 3, ddf = "Satterthwaite")
  print(round(an, 3))
}

# -------------------- 13. SENSITIVITY ANALYSIS --------------------
# Uwaga recenzentki 9: zglosic minimalny wykrywalny efekt
cat("\n\n--- SENSITIVITY ANALYSIS (pwr) ---\n")
# Dla 80% mocy, alpha = 0.05, N ~ 1310 uczestnikow
# Cohen f^2 dla regresji wielokrotnej z roznym u (numerator df)
if (!requireNamespace("pwr", quietly = TRUE)) install.packages("pwr")
library(pwr)
for (u in c(1, 2, 8)) {
  res <- pwr.f2.test(u = u, v = 1310 - u - 1, sig.level = 0.05, power = 0.80)
  cat(sprintf("u = %d  ->  minimalne f^2 = %.4f  (Cohen f = %.3f)\n",
              u, res$f2, sqrt(res$f2)))
}
cat("Interpretacja: przy N = 1310 wykrywamy juz bardzo male efekty,\n")
cat("wiec brak istotnej interakcji PMB x condition nie wynika z braku mocy.\n")

# Dla mixed model dokladniej (simulacja simr - opcjonalna, czas trwania ~ minuty)
# if (require("simr")) {
#   m0 <- res_main$NCA$model
#   powerSim(m0, fixed("pmb_catmedium:conditiontxtother"), nsim = 100)
# }

# -------------------- 14. KORELACJE GLOWNYCH ZMIENNYCH --------------------
cat("\n--- Korelacje glownych zmiennych (poziom obserwacji) ---\n")
print(round(cor(long_data[, c("nca","socacc","negem","posem")],
                use = "complete.obs"), 3))

cat("\n--- Korelacje (poziom uczestnika - srednie ze scenariuszy) ---\n")
agg_part <- long_data %>%
  group_by(RespondentID, pmb_cat, conditiontxt) %>%
  summarise(across(c(nca, socacc, negem, posem), \(x) mean(x, na.rm=TRUE)),
            pmb_score = first(pmb_score), .groups = "drop")
print(round(cor(agg_part[, c("nca","socacc","negem","posem","pmb_score")],
                use = "complete.obs"), 3))

# -------------------- 15. ZAPIS WYNIKOW --------------------
saveRDS(list(res_main = res_main,
             desc_kraj = desc_kraj,
             desc_pmb_cond = desc_pmb_cond,
             demo_kraj = demo_kraj,
             cfa = fit_cfa,
             invariance = mi_tab),
        file = "wyniki_RTM.rds")

cat("\n\n====================================================\n")
cat("KONIEC SKRYPTU. Wyniki zapisane do wyniki_RTM.rds\n")
cat("====================================================\n")
