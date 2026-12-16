###########
##Library##
###########
library(dplyr)
library(emmeans)
library(ggsci)
library(ggplot2)
library(lmtest)   # bptest()  - install.packages("lmtest") hvis den mangler
library(car)      # vif()     - install.packages("car") hvis den mangler
library(showtext)
#font_add_google("EB Garamond", "garamond")   # download once per session
#showtext_auto()                              # use showtext for all plots

# Kildehenvisninger i kommentarer: Zar, Biostatistical Analysis, kap. 20
# (Multiple Regression and Correlation). Ligningsnumre er Zars.


#############
##Load Data##
#############
HbA1c_final <- readRDS("./GeneratedData/HbA1c_final.rds")


#####################
##Analysepopulation##
#####################
# Inkluder kun patienter, der har fuldført som planlagt og har komplette data
ancova_data <- HbA1c_final |>
  select(id_Patient, RandomiseringGruppeTekst, AfslutningMaadeTekst,
         Koen, HbA1cBaseline, HbA1cFollowUp) |>
  filter(AfslutningMaadeTekst == "Fuldført som planlagt",
         !is.na(HbA1cBaseline), !is.na(HbA1cFollowUp),
         !is.na(RandomiseringGruppeTekst), !is.na(Koen)) |>
  mutate(RandomiseringGruppeTekst = relevel(factor(RandomiseringGruppeTekst),
                                            ref = "Kontrol"),
         Koen = factor(Koen),
         hba1c_diff = HbA1cFollowUp - HbA1cBaseline)

nrow(ancova_data)                                        # 319
table(ancova_data$RandomiseringGruppeTekst)              # 156 kontrol / 163 intervention
table(ancova_data$Koen, ancova_data$RandomiseringGruppeTekst)


##########
##Model ##
##########
# Zar 20.2 (lign. 20.14): Y = a + b1*X1 + b2*X2 + ... + e
# Zar 20.10: Gruppe og køn er nominale variable med L = 2 niveauer -> L - 1 = 1 dummy hver (0/1)
# Zar 20.11 (lign. 20.44): Interaktionen baseline x gruppe indgår som et ekstra led X1*X2
#CFB~treatment (ref:soc)+sex(ref:mand/kvinde)+baseline+baseline:treatment
final_model <- lm(hba1c_diff ~ RandomiseringGruppeTekst + Koen + HbA1cBaseline +
                    HbA1cBaseline:RandomiseringGruppeTekst,
                  data = ancova_data)

# Kontrol af dummy-kodningen (Zar 20.10): Kontrol = 0 / Intervention = 1
contrasts(ancova_data$RandomiseringGruppeTekst)
contrasts(ancova_data$Koen)

# Zar 20.2: Der kræves mindst m + 2 observationer (m = antal uafhængige led)
m <- length(coef(final_model)) - 1
n <- nrow(ancova_data)
c(n = n, m = m, n_pr_variabel = n / m)   # Zar 20.4: anbefalet n:m mindst 15-20:1


################################################
##ANOVA for den samlede regression (Zar 20.3) ##
################################################
# H0: alle partielle regressionskoefficienter = 0 (lign. 20.18)
# Zar 20.4: Individuelle H0: b_i = 0 bør kun testes, hvis det samlede F er signifikant.
s <- summary(final_model)
F_total <- s$fstatistic
p_F     <- pf(F_total["value"], F_total["numdf"], F_total["dendf"], lower.tail = FALSE)

data.frame(
  F         = unname(F_total["value"]),
  DF1       = unname(F_total["numdf"]),
  DF2       = unname(F_total["dendf"]),
  p         = unname(p_F),
  R2        = s$r.squared,              # Determinationskoefficient (lign. 20.19)
  R2_adj    = s$adj.r.squared,          # Justeret R2 (lign. 20.23) - foretrækkes jf. Zar
  R         = sqrt(s$r.squared),        # Multipel korrelationskoefficient (lign. 20.24)
  SE_estim  = sigma(final_model)        # Standard error of estimate (lign. 20.26)
)

# Klassisk ANOVA-tabel (Zar tabel 20.1): total, regression og residual
SS_res <- sum(resid(final_model)^2)
SS_tot <- sum((ancova_data$hba1c_diff - mean(ancova_data$hba1c_diff))^2)
SS_reg <- SS_tot - SS_res
data.frame(Kilde = c("Regression", "Residual", "Total"),
           SS    = c(SS_reg, SS_res, SS_tot),
           DF    = c(m, n - m - 1, n - 1),
           MS    = c(SS_reg / m, SS_res / (n - m - 1), NA))


#######################################################
##Partielle regressionskoefficienter (Zar 20.4-20.7) ##
#######################################################
# t = b / s_b (lign. 20.27), 95% CI = b +/- t(0.05(2), v) * s_b (lign. 20.29)
koef <- as.data.frame(coef(s))
names(koef) <- c("b", "s_b", "t", "p")
koef <- cbind(koef, confint(final_model))

# Standardiserede partielle regressionskoefficienter b' = b * s_X / s_Y (Zar 20.5, lign. 20.30)
X <- model.matrix(final_model)[, -1]
koef$b_std <- c(NA, coef(final_model)[-1] * apply(X, 2, sd) / sd(ancova_data$hba1c_diff))

# Partiel korrelation r = sqrt(t^2 / (t^2 + v)) med v = residual DF (Zar 20.7, lign. 20.32)
v <- df.residual(final_model)
koef$r_partiel <- c(NA, sign(koef$t[-1]) * sqrt(koef$t[-1]^2 / (koef$t[-1]^2 + v)))

round(koef, 4)

# Interaktionen (Zar 20.11): H0: b3 = 0. Signifikant -> effekten af intervention
# afhænger af baseline HbA1c, og hældningen mod baseline er forskellig i de to grupper.
koef[grep(":", rownames(koef)), ]


#######################
##Endelige resultater##
#######################
# Justerede gennemsnit pr. gruppe og forskel (Intervention - Kontrol).
# Negativ forskel = lavere HbA1c ved intervention.
# Forskellen er beregnet ved gennemsnitlig baseline HbA1c.
emm <- emmeans(final_model, ~ RandomiseringGruppeTekst)
emm
summary(contrast(emm, method = "revpairwise"), infer = TRUE) #de endelige resultater

# Hældning mod baseline i hver gruppe
emtrends(final_model, ~ RandomiseringGruppeTekst, var = "HbA1cBaseline")


##############################################################
##Prædiktion ved udvalgte baseline-værdier (Zar 20.8)       ##
##############################################################
# Zar: prædiktion kun inden for det observerede interval af X (ingen ekstrapolation)
range(ancova_data$HbA1cBaseline)
baseline_vaerdier <- round(quantile(ancova_data$HbA1cBaseline, c(0.10, 0.50, 0.90)))

ny_data <- expand.grid(
  HbA1cBaseline            = baseline_vaerdier,
  RandomiseringGruppeTekst = levels(ancova_data$RandomiseringGruppeTekst),
  Koen                     = levels(ancova_data$Koen)[1]
)

# Konfidensinterval for den gennemsnitlige ændring (lign. 20.37)
cbind(ny_data, predict(final_model, ny_data, interval = "confidence"))
# Prædiktionsinterval for én ny patient (lign. 20.39) - bredere
cbind(ny_data, predict(final_model, ny_data, interval = "prediction"))

# Behandlingseffekt (Intervention - Kontrol) ved de samme baseline-værdier
emm_bl <- emmeans(final_model, ~ RandomiseringGruppeTekst | HbA1cBaseline,
                  at = list(HbA1cBaseline = baseline_vaerdier))
summary(contrast(emm_bl, method = "revpairwise"), infer = TRUE)


#########################################################
##Sammenligning af regressionsligninger (Zar 20.12)    ##
#########################################################
# Test af om kontrol- og interventionsgruppen kan beskrives med én fælles
# regressionsligning (lign. 20.45). k = 2 grupper, m = 2 variable (køn, baseline).
grp_model <- hba1c_diff ~ Koen + HbA1cBaseline
fits_sep  <- lapply(split(ancova_data, ancova_data$RandomiseringGruppeTekst),
                    function(d) lm(grp_model, data = d))
fit_pool  <- lm(grp_model, data = ancova_data)

SS_p  <- sum(sapply(fits_sep, function(f) sum(resid(f)^2)))   # poolet residual SS
DF_p  <- sum(sapply(fits_sep, df.residual))                    # poolet residual DF
SS_t  <- sum(resid(fit_pool)^2)                                # total (fælles ligning)
k     <- length(fits_sep)
m_grp <- 2
F_20.45  <- ((SS_t - SS_p) / ((m_grp + 1) * (k - 1))) / (SS_p / DF_p)
df1_20.45 <- (m_grp + 1) * (k - 1)
c(F = F_20.45, DF1 = df1_20.45, DF2 = DF_p,
  p = pf(F_20.45, df1_20.45, DF_p, lower.tail = FALSE))
# Signifikant -> grupperne følger forskellige regressionsligninger (dvs. der er en
# behandlingseffekt på niveau og/eller hældning).


######################################################
##Udvælgelse af variable (Zar 20.6) - kun kontrol   ##
######################################################
# Modellen er præspecificeret i SAP'en, så der foretages IKKE automatisk
# variabeludvælgelse (Zar fraråder det også selv). Backward elimination (20.6b)
# vises kun som tjek af, om interaktionsleddet bidrager:
drop1(final_model, test = "F")

# Sammenligning med modellen uden interaktion (justeret R2 bruges jf. Zar 20.3)
model_uden_int <- update(final_model, . ~ . - RandomiseringGruppeTekst:HbA1cBaseline)
anova(model_uden_int, final_model)
c(R2_adj_med_int  = summary(final_model)$adj.r.squared,
  R2_adj_uden_int = summary(model_uden_int)$adj.r.squared)


################
##Modelkontrol##
################
# Zar 20.3a - antagelser for multipel regression:
#   1. Y-værdierne er tilfældigt udtaget og uafhængige af hinanden
#   2. Normalfordeling af Y (dvs. af residualerne) for enhver kombination af X'er
#   3. Varianshomogenitet (homoskedasticitet): variansen af Y er den samme for alle
#      kombinationer af X'er. Residual MS (s^2_Y.1,2,...,m) er estimatet af denne fælles varians.
#   4. X'erne er målt uden fejl (eller med fejl, der er små ift. fejlen på Y)
# Zar: Regressionsanalyse er robust over for afvigelser, især når n er stor.

residualer <- resid(final_model)      # residual = observeret - prædikteret ændring (mmol/mol)
praed      <- fitted(final_model)     # prædikteret HbA1c-ændring (mmol/mol)
s_res      <- sigma(final_model)      # residualspredning = sqrt(residual MS) (Zar lign. 20.26), mmol/mol
gruppe     <- ancova_data$RandomiseringGruppeTekst
jco        <- pal_jco()(4)                               # JCO-palette fra ggsci (samme som scale_colour_jco)
farver     <- c(Kontrol = jco[1], Intervention = jco[2]) # samme gruppefarver som i slutplottet
linjefarve <- jco[4]                                     # JCO-rød til lowess- og Q-Q-linjer


# --- Antagelse 1 (Zar): Uafhængighed ---
# Sikres af designet (randomisering). Tjek at hver patient kun indgår én gang:
any(duplicated(ancova_data$id_Patient))   # skal være FALSE


# --- Antagelse 3 (Zar): Varianshomogenitet / homoskedasticitet (+ linearitet) ---
# Residualer mod prædikterede værdier, farvet efter gruppe:
#   Linearitet: lowess-kurverne skal ligge fladt omkring 0 (ingen krumning)
#   Konstant spredning: punkterne skal danne et jævnt bånd (ingen tragtform)
plot_lin_var <- function() {
  plot(praed, residualer, col = farver[as.character(gruppe)],
       xlab = "Predicted HbA1c change (mmol/mol)", ylab = "Residual (mmol/mol)",
       main = "Residuals vs. predicted")
  abline(h = 0, lty = 2)
  abline(h = c(-3, 3) * s_res, lty = 3, col = "grey50")            # +/- 3 x residualspredning
  lines(lowess(praed, residualer), col = linjefarve, lwd = 2)   # samlet
  for (g in levels(gruppe)) {                                        # pr. gruppe
    idx <- gruppe == g
    lines(lowess(praed[idx], residualer[idx]), col = farver[g], lwd = 2)
  }
  legend("topright", legend = c("Control", "Intervention", "All"),
         col = c(farver, linjefarve), lwd = 2, bty = "n", cex = 0.8)
}

plot_lin_var()

# Formelt supplement til linearitet: forbedrer et kvadratisk baseline-led modellen? (p > 0.05 = ok)
anova(final_model, update(final_model, . ~ . + I(HbA1cBaseline^2)))

# Fælles varians estimeret af modellen: residual MS = s^2_Y.1,2,...,m (Zar 20.3a)
c(residual_MS = sigma(final_model)^2, s_Y = sigma(final_model))

# Varians af residualerne i hver kombination af de nominale X'er (gruppe x køn).
# Bør være nogenlunde ens; tommelfingerregel: største/mindste varians < ca. 2-3
var_kombi <- tapply(resid(final_model), list(gruppe, ancova_data$Koen), var)
var_kombi
max(var_kombi) / min(var_kombi)

# Formelle tests (p > 0.05 = ingen evidens imod varianshomogenitet):
leveneTest(resid(final_model) ~ gruppe * ancova_data$Koen)   # på tværs af gruppe x køn
bptest(final_model)                                           # Breusch-Pagan: også ift. baseline

# Evt. outliers: residual mere end 3 x residualspredningen fra 0 (dvs. > 3 * s_res mmol/mol)
3 * s_res
ancova_data[abs(residualer) > 3 * s_res, c("id_Patient", "RandomiseringGruppeTekst",
                                  "HbA1cBaseline", "hba1c_diff")]


# --- Antagelse 2 (Zar): Normalfordelte residualer ---
# Histogram skal ligne normalfordelingskurven, punkterne i Q-Q plottet skal følge linjen.
# Med n = 319 vægtes plottene højere end Shapiro-Wilk-testet (Zar: robust ved stor n).
plot_normal <- function() {
  par(mfrow = c(1, 2))
  hist(residualer, breaks = 20, freq = FALSE, col = adjustcolor(farver[1], 0.4), border = "white",
       main = "Histogram of residuals", xlab = "Residual (mmol/mol)", ylab = "Density")
  curve(dnorm(x, mean = 0, sd = s_res), add = TRUE, lwd = 2, col = linjefarve)   # N(0, s_res)
  qqnorm(residualer, main = "Normal Q-Q plot", col = farver[1])
  qqline(residualer, col = linjefarve, lwd = 2)
  par(mfrow = c(1, 1))
}

plot_normal()
shapiro.test(resid(final_model))


# --- Antagelse 4 (Zar): X målt uden væsentlig fejl ---
# Gruppe og køn er registreret uden fejl. Baseline HbA1c er en laboratoriemåling med
# lille målefejl ift. variationen i ændringen - nævnes i diskussionen, kan ikke testes her.


# --- Multikollinearitet (Zar 20.4a) ---
# Korrelation mellem de uafhængige variable (Zar: > 0.80, især > 0.90, er problematisk)
X_hoved <- data.frame(
  Intervention  = as.numeric(ancova_data$RandomiseringGruppeTekst == "Intervention"),
  Koen          = as.numeric(ancova_data$Koen) - 1,
  HbA1cBaseline = ancova_data$HbA1cBaseline
)
round(cor(X_hoved), 3)

# VIF / tolerance (Zar 20.4a). type = "predictor" samler hver variabel med dens
# interaktion, da et interaktionsled altid korrelerer med sine hovedvirkninger.
# Zar 20.11: interaktion må ikke forveksles med multikollinearitet.
# Tommelfingerregel: GVIF^(1/(2*Df)) < ~2.2 (svarer til VIF < 5).
vif(final_model, type = "predictor")
vif(model_uden_int)            # almindelig VIF og tolerance = 1/VIF
1 / vif(model_uden_int)

# Zar 20.4a: Mistanke om multikollinearitet hvis koefficienterne ændrer sig meget,
# når en variabel fjernes. Sammenlign hovedvirkningerne med og uden interaktion:
cbind(med_interaktion  = coef(final_model)[names(coef(model_uden_int))],
      uden_interaktion = coef(model_uden_int))


# --- Sensitivitetsanalyse uden outliers ---
# Residualerne har tungere haler end normalfordelingen (se Q-Q plot) og enkelte
# outliers med residualer mere end 3 x residualspredningen fra 0. Zar 20.3a: regression er robust ved stor n,
# men vi tjekker, at behandlingseffekten ikke drives af outlierne.
outlier_id <- ancova_data$id_Patient[abs(residualer) > 3 * s_res]
outlier_id                                               # tjek disse patienter i rådata

ancova_uden_outliers <- ancova_data |> filter(!id_Patient %in% outlier_id)
nrow(ancova_uden_outliers)

model_uden_outliers <- update(final_model, data = ancova_uden_outliers)
summary(model_uden_outliers)

# Behandlingseffekt (Intervention - Kontrol) med og uden outliers
effekt <- function(model) {
  e <- summary(contrast(emmeans(model, ~ RandomiseringGruppeTekst),
                        method = "revpairwise"), infer = TRUE)
  e[, c("estimate", "SE", "lower.CL", "upper.CL", "p.value")]
}
rbind(Alle_patienter = effekt(final_model),
      Uden_outliers  = effekt(model_uden_outliers))
# Ændrer estimat og konklusion sig kun lidt, er resultatet robust over for outlierne.

# Residualer i modellen uden outliers (bør ligge tættere på normalfordelingen)
resid_uo <- resid(model_uden_outliers)
par(mfrow = c(1, 2))
hist(resid_uo, breaks = 20, freq = FALSE, col = adjustcolor(farver[1], 0.4), border = "white",
     main = "Residuals (outliers removed)", xlab = "Residual (mmol/mol)", ylab = "Density")
curve(dnorm(x, mean = 0, sd = sigma(model_uden_outliers)), add = TRUE, lwd = 2, col = linjefarve)
qqnorm(resid_uo, main = "Normal Q-Q plot (outliers removed)", col = farver[1])
qqline(resid_uo, col = linjefarve, lwd = 2)
par(mfrow = c(1, 1))


# --- Gem modelkontrol-figurer ---
pdf("Figures/linearitet_varians.pdf", width = 6, height = 4)
plot_lin_var()
dev.off()

pdf("Figures/residualer.pdf", width = 8, height = 4)
plot_normal()
dev.off()


#################
##Endeligt plot##
#################
# Linjerne beregnes ud fra den endelige model (hver gruppe har sin egen hældning).
# Køn holdes fast på referenceniveauet - skal nævnes i figurteksten.
plot_grid <- expand.grid(
  HbA1cBaseline = seq(min(ancova_data$HbA1cBaseline),
                      max(ancova_data$HbA1cBaseline), length.out = 100),
  RandomiseringGruppeTekst = levels(ancova_data$RandomiseringGruppeTekst),
  Koen = levels(ancova_data$Koen)[1]
)
plot_grid$hba1c_diff <- predict(final_model, newdata = plot_grid)

final_plot <- ggplot(ancova_data, aes(HbA1cBaseline, hba1c_diff,
                                      colour = RandomiseringGruppeTekst)) +
  geom_point(alpha = 0.4) +
  geom_line(data = plot_grid, linewidth = 1.1) +
  scale_colour_jco(breaks = c("Kontrol", "Intervention"),
                   labels = c("Standard of care (control)", "Telemonitoring (intervention)")) +
  guides(colour = guide_legend(nrow = 2)) +
  labs(x = "HbA1c baseline (mmol/mol)",
       y = "HbA1c change (mmol/mol)",
       colour = NULL) +
  theme_minimal(base_family = "serif") +
  theme(legend.position = "bottom")

final_plot
ggsave("Figures/ancova_plot.pdf", final_plot, width = 6, height = 5)
