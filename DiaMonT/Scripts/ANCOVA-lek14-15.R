################################################################################
## DiaMonT: Ændring i HbA1c - telemonitorering vs. standard of care
##
## Inspireret af:
##   - Session 15 "Marginalizing the problem" (arbejdsgangen trin 1-7 og RQ 1-4)
##   - Kursets R-eksempel (2-way ANOVA / rmANOVA): pakker, faktorer med labels,
##     aov(), emmeans, pairs(), confint() og plot af estimerede gennemsnit med 95% CI
##
## Arbejdsgang (session 15):
##   1. Videnskabeligt spørgsmål -> estimand
##   2. Estimator (model)
##   3. Hvad estimerede modellen? (koefficienter)
##   4. Hvilken størrelse vil vi formidle? (forudsigelser i mmol/mol)
##   5. For hvem? (bestemt patient / undergruppe / gennemsnitsperson / hele populationen)
##   6. Transformation af modellen -> estimat (marginale effekter)
##   7. Formidling i klinisk meningsfulde enheder
################################################################################


############
## Pakker ##
############
pkgs <- c("dplyr", "ggplot2", "car", "emmeans", "marginaleffects", "patchwork", "ggsci")
options(repos = c(CRAN = "https://cloud.r-project.org"))
to_get <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(to_get)) install.packages(to_get, dependencies = TRUE)

library(dplyr)
library(ggplot2)
library(car)              # leveneTest()
library(emmeans)          # estimated marginal means
library(marginaleffects)  # predictions(), avg_predictions(), avg_comparisons()
library(patchwork)        # flere plots i én figur
library(ggsci)            # JCO-farver

dir.create("Figures", showWarnings = FALSE)


##########
## Data ##
##########
HbA1c_final <- readRDS("./GeneratedData/HbA1c_final.rds")

# Analysepopulation: fuldført som planlagt og komplette data.
# Faktorer med labels (Control = reference).
data <- HbA1c_final |>
  filter(AfslutningMaadeTekst == "Fuldført som planlagt",
         !is.na(HbA1cBaseline), !is.na(HbA1cFollowUp),
         !is.na(RandomiseringGruppeTekst), !is.na(Koen)) |>
  mutate(
    Group    = factor(RandomiseringGruppeTekst, levels = c("Kontrol", "Intervention"),
                      labels = c("Control", "Intervention")),
    Sex      = factor(Koen),
    Baseline = HbA1cBaseline,                     # HbA1c ved baseline (mmol/mol)
    Change   = HbA1cFollowUp - HbA1cBaseline      # ændring i HbA1c (mmol/mol)
  ) |>
  select(id_Patient, Group, Sex, Baseline, Change)

nrow(data)
xtabs(~ Group + Sex, data = data)          # er designet balanceret?
tapply(data$Baseline, data$Group, mean)    # baseline pr. gruppe


######################################
## Trin 1: Estimand                 ##
######################################
# Vi er interesserede i den gennemsnitlige ændring i HbA1c (mmol/mol):
#   E(Change | Group, Baseline, Sex)
# og især forskellen mellem telemonitorering og standard of care.
# Forsøget er randomiseret, så forskellen kan tolkes kausalt.


######################################
## Trin 2: Estimator                ##
######################################
# Lineær model (ANCOVA): ændring ~ gruppe + køn + baseline + gruppe x baseline
#   Change = a + b1*Intervention + b2*Sex + b3*Baseline + b4*Intervention*Baseline + e
# Kovariaterne sættes før gruppe i aov(), så F-testet for gruppe er justeret for dem.
model <- aov(Change ~ Baseline + Sex + Group + Group:Baseline, data = data)
summary(model)


#######################################################
## Trin 3: Hvad estimerede modellen? (koefficienter) ##
#######################################################
coef_tab <- cbind(Estimate = coef(model), confint(model))
round(coef_tab, 3)

# Rookie mistake #1: Interceptet og koefficienten for Intervention gælder ved
# Baseline = 0 mmol/mol (pga. interaktionen). Ingen patienter har det, så
# koefficienten for Intervention er IKKE behandlingseffekten i vores data.
range(data$Baseline)

# Til forskel fra logistisk regression (session 15) er modellen lineær:
# koefficienterne er allerede i mmol/mol, og der er ingen odds at omregne
# (rookie mistake #2 og #3 gælder derfor ikke - kun interaktionen gør effekten
# afhængig af, hvor patienten starter).


##########################################################
## Trin 4: Forudsigelser for bestemte patienter         ##
##########################################################
# Som i session 15 regner vi først i hånden med koefficienterne...
b <- coef(model)
b

# Patient A: kvinde (referenceniveau), baseline 60 mmol/mol, telemonitorering
# Patient B: mand, baseline 80 mmol/mol, standard of care
names(b)   # tjek rækkefølgen af koefficienterne
linpred_A <- b["(Intercept)"] + b["Baseline"] * 60 + b["GroupIntervention"] * 1 +
             b["Baseline:GroupIntervention"] * 60
linpred_B <- b["(Intercept)"] + b["Baseline"] * 80 + b[grep("^Sex", names(b))] * 1
unname(c(A = linpred_A, B = linpred_B))   # forudsagt ændring i mmol/mol

# ...og derefter med predictions(), som giver det samme plus SE og 95% CI
grid <- data.frame(
  Group    = factor(c("Intervention", "Control"), levels = levels(data$Group)),
  Sex      = factor(levels(data$Sex)[c(1, 2)],   levels = levels(data$Sex)),
  Baseline = c(60, 80)
)
grid
predictions(model, newdata = grid)
# Identitets-link: type = "link" og type = "response" giver det samme i en lineær model.


##########################################################
## Trin 5-7: RQ 1-4 (for hvem estimerer vi effekten?)  ##
##########################################################

# --- RQ 1: Vores stikprøve som virkelighed ---
# "Har patienterne, der fik telemonitorering, et større fald i HbA1c end
#  patienterne, der fik standard of care?"
p <- predictions(model)          # én forudsigelse pr. patient
nrow(p)                          # samme antal rækker som data

# Alle forudsigelser visualiseret (histogram + empirisk kumulativ fordeling)
p1 <- ggplot(p) +
  geom_histogram(aes(estimate, fill = Group), bins = 30, alpha = 0.7, position = "identity") +
  scale_fill_jco() +
  labs(x = "Predicted HbA1c change (mmol/mol)", y = "Count", fill = NULL) +
  theme_minimal()
p2 <- ggplot(p) +
  stat_ecdf(aes(estimate, colour = Group)) +
  scale_colour_jco() +
  labs(x = "Predicted HbA1c change (mmol/mol)", y = "Cumulative probability", colour = NULL) +
  theme_minimal()
rq1_plot <- p1 + p2 + plot_layout(guides = "collect") & theme(legend.position = "bottom")
rq1_plot

# Marginalisering: gennemsnit af forudsigelserne
avg_predictions(model)                     # gennemsnitlig ændring i hele stikprøven
avg_predictions(model, by = "Group")       # pr. gruppe (= de observerede gruppegennemsnit)


# --- RQ 2: Effekt i en undergruppe ---
# "Hvad er effekten af telemonitorering hos patienter med højt HbA1c ved baseline
#  (70-90 mmol/mol), og er den forskellig for mænd og kvinder?"
grid_hoej <- datagrid(model = model,
                      Baseline = 70:90,
                      Sex      = unique,
                      Group    = unique)

avg_predictions(model, newdata = grid_hoej, by = c("Group", "Sex"))
avg_comparisons(model, variables = "Group", newdata = grid_hoej, by = "Sex")
# Effekten (forskellen mellem grupperne) er den samme for mænd og kvinder, fordi modellen
# ikke har en interaktion mellem gruppe og køn - køn flytter kun niveauet for begge grupper.

rq2_plot <- plot_predictions(model, newdata = grid_hoej, by = c("Group", "Sex")) +
  labs(y = "Predicted HbA1c change (mmol/mol)",
       title = "Patients with baseline HbA1c 70-90 mmol/mol") +
  theme_minimal()
rq2_plot


# --- RQ 3: "Gennemsnitspersonen" (balanceret grid) ---
# Lige mange mænd/kvinder og begge grupper ved baseline = gennemsnit - 1 SD,
# gennemsnit og gennemsnit + 1 SD. OBS: "Gennemsnitspersonen" findes ikke nødvendigvis!
bl_mean <- mean(data$Baseline)
bl_sd   <- sd(data$Baseline)

grid_bal <- datagrid(model = model,
                     Sex      = unique,
                     Group    = unique,
                     Baseline = c(bl_mean - bl_sd, bl_mean, bl_mean + bl_sd))

predictions(model, newdata = grid_bal, by = "Group")
avg_comparisons(model, variables = "Group", newdata = grid_bal)

rq3_plot <- plot_predictions(model, newdata = grid_bal, condition = c("Baseline", "Group")) +
  scale_colour_jco() + scale_fill_jco() +
  labs(x = "HbA1c baseline (mmol/mol)", y = "Predicted HbA1c change (mmol/mol)") +
  theme_minimal()
rq3_plot


# --- RQ 4: "What if" - kontrafaktisk (gennemsnitlig behandlingseffekt, ATE) ---
# "Hvad ville den gennemsnitlige ændring i HbA1c være, hvis ALLE patienter havde fået
#  telemonitorering, sammenlignet med hvis INGEN havde fået det?"
p_cf <- predictions(model, variables = list(Group = c("Control", "Intervention")))
nrow(p_cf)                       # dobbelt så mange rækker: hver patient i begge grupper

avg_predictions(model, variables = list(Group = c("Control", "Intervention")))
ate <- avg_comparisons(model, variables = "Group")   # forskel (Intervention - Control)
ate


##################################################################
## Estimerede gennemsnit med emmeans (som i kursets R-eksempel) ##
##################################################################
# Justerede gennemsnit pr. gruppe ved gennemsnitlig baseline
emm <- emmeans(model, ~ Group)
emm

# Parvis sammenligning med 95% CI (Intervention - Control)
pairs(emm, reverse = TRUE)
confint(pairs(emm, reverse = TRUE))
# Giver samme estimat som RQ 4, fordi modellen er lineær og køn ikke interagerer med gruppe

# Estimerede gennemsnit pr. gruppe og køn ved lav/middel/høj baseline
emm_plot_data <- as.data.frame(
  emmeans(model, ~ Group * Sex | Baseline,
          at = list(Baseline = round(c(bl_mean - bl_sd, bl_mean, bl_mean + bl_sd))))
)

emm_plot <- ggplot(emm_plot_data,
                   aes(x = factor(Baseline), y = emmean, colour = Group, group = Group)) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = lower.CL, ymax = upper.CL), width = 0.15, linewidth = 0.7) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  facet_wrap(~ Sex) +
  scale_colour_jco() +
  labs(title = "Estimated mean HbA1c change by group, sex and baseline",
       x = "HbA1c baseline (mmol/mol)",
       y = "Estimated mean HbA1c change (mmol/mol)",
       colour = NULL) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "bottom")
emm_plot


#########################
## Tjek af antagelser  ##
#########################
res <- residuals(model)

# Normalfordelte residualer: histogram og Q-Q plot
par(mfrow = c(1, 2))
hist(res, breaks = 20, main = "Histogram of residuals", xlab = "Residual (mmol/mol)")
qqnorm(res, main = "Normal Q-Q plot"); qqline(res, col = "red")
par(mfrow = c(1, 1))

# Konstant spredning: residualer mod forudsagt ændring
plot(fitted(model), res, xlab = "Predicted HbA1c change (mmol/mol)",
     ylab = "Residual (mmol/mol)", main = "Residuals vs. predicted")
abline(h = 0, lty = 2)

# Ens varians i grupperne
leveneTest(Change ~ Group, data = data)


##################
## Gem figurer  ##
##################
ggsave("Figures/rq1_forudsigelser.pdf",       rq1_plot, width = 9, height = 4)
ggsave("Figures/rq2_hoej_baseline.pdf",       rq2_plot, width = 6, height = 4.5)
ggsave("Figures/rq3_gennemsnitsperson.pdf",   rq3_plot, width = 6, height = 4.5)
ggsave("Figures/emm_gruppe_koen_baseline.pdf", emm_plot, width = 8, height = 5)


#####################################
## Trin 7: Klar formidling         ##
#####################################
cat(sprintf(paste0(
  "Hvis alle patienter havde fået telemonitorering, ville HbA1c i gennemsnit være ",
  "faldet %.1f mmol/mol %s end med standard of care (95%% CI for forskellen ",
  "%.1f til %.1f mmol/mol; p = %.3f)."),
  abs(ate$estimate), ifelse(ate$estimate < 0, "mere", "mindre"),
  ate$conf.low, ate$conf.high, ate$p.value), "\n")
