##Nedenstående er konstrueret på baggrund af
#  Lektion 11, 14 15
#  Tidligere kode herunder; ANCOVA.R og ANCOVA-lek14-15.R
#  Denne guide: https://www.datanovia.com/learn/biostatistics/anova/ancova-in-r

##Der er lavet få ændringer i HbA1c_final før dette script, så kør scriptet hvor dette datasæt konstrueres først, så det generede data opdateres


###########
##Library##
###########
library(dplyr)
library(ggplot2)
library(ggpubr)
library(car)              # leveneTest()
library(emmeans)          # estimated marginal means
library(marginaleffects)  # predictions(), avg_predictions(), avg_comparisons()
library(patchwork)        # flere plots i én figur
library(ggsci)            # JCO-farver

#############
##Load Data##
#############
HbA1c_final <- readRDS("./GeneratedData/HbA1c_final.rds")


#####################
##Analysepopulation##
#####################
# Inkluder kun patienter, der har fuldført som planlagt og har komplette data
ancova_data <- HbA1c_final |>
  filter(AfslutningMaadeTekst == "Fuldført som planlagt",
         !is.na(HbA1cBaseline), !is.na(HbA1cFollowUp),
         !is.na(RandomiseringGruppeTekst), !is.na(Koen)
  ) |>
  mutate(
    Group      = factor(RandomiseringGruppeTekst, levels = c("Kontrol", "Intervention"),
                      labels = c("Control", "Intervention")),
    Sex        = factor(Koen, levels = c("Mand", "Kvinde"),
                        labels = c("Male", "Female")),
    Baseline   = HbA1cBaseline,                     # HbA1c ved baseline (mmol/mol)
    FollowUp  = HbA1cFollowUp,                     # HbA1c ved follow-up (mmol/mol)
    Difference = HbA1c_diff                         # HbA1c difference fra baseline til follow-up (mmol/mol)
  )|>
  select(id_Patient, Group, Sex, Baseline, FollowUp, Difference)

ancova_data$Group <- relevel(ancova_data$Group, ref = "Control")

colSums(is.na(ancova_data))                      # kontrollerer at der ikke er manglende data
nrow(ancova_data)                                # 319
table(ancova_data$Group)                         # 156 kontrol / 163 intervention

by(ancova_data[, c("Sex", "Baseline","FollowUp", "Difference")], ancova_data$Group, summary) #Overblik over variabler i datasættet


View(ancova_data)

#Hurtig visualisering af linearitet mellem baseline og differencen i de 2 grupper
ggplot(ancova_data, aes(Baseline, Difference, colour = Group)) +
  geom_point() +
  geom_smooth(method = "lm")

#Fordi de har tydelig forskellig hældning tyder det på, at der er en interaktion


## Trin 1: Estimand

# Vi er interesserede i den gennemsnitlige ændring i HbA1c (mmol/mol):
#   E(Difference | Group, Baseline, Sex)
# og især forskellen mellem telemonitorering og standard of care.
# Forsøget er randomiseret, så forskellen kan tolkes kausalt.


## Trin 2: Estimator

# To carry out an one way ANCOVA use
# aov(dependent~independent(categorical)+indepedent(scale) )
# Lineær model (ANCOVA): ændring ~ gruppe + køn + baseline + gruppe x baseline
#   Difference = a + b1*Intervention + b2*Sex + b3*Baseline + b4*Intervention*Baseline + e
# Kovariaterne sættes før gruppe i aov(), så F-testet for gruppe er justeret for dem.
model_lm <- lm(Difference ~ Baseline + Group + Sex + Baseline:Group, data = ancova_data)
summary(model_lm)

model_aov <- aov(Difference ~ Baseline + Sex + Group + Baseline:Group, data = ancova_data)
summary(model_aov)

#jeg foreslår at vi både bruger aov og lm, da de fitter præcis den samme lineære model, men vi får flere informationer af at bruge begge
#lm er vigtig, fordi den har vores koefficienter, std. error, ci etc. og aov laver bare en f-est på vores variabler, der fortæller noget om, hvor signifikante variablerne er i forhold til HbA1c_diff
#aov er altså blot en forklaringsmekanisme, der ikke kan udredes nogle resultater fra, men som giver oplysninger om hvorvidt variablerne bidrager til forskellen i HbA1c fra baseline til followup
#F-statistic: 67.35 on 4 and 314 DF,  p-value: < 2.2e-16 i summary(model_lm) fortæller at modellen som helhed er signifikant, hvor aov fortæller præcis hvilke variabler der er signifikante


#prøver bare lige at vise her, at modellerne grafisk viser det samme, uagtet om man bruger aov eller lm, netop fordi aov er en lm der bare har et andet summary output
plot_predictions(
  model_aov,
  condition = c("Baseline", "Group", "Sex")
)

plot_predictions(
  model_lm,
  condition = c("Baseline", "Group", "Sex")
)

#Opsummerer vigtige parametre fra både aov og lm
#Det fotæller det samme som #trin 3 i "ANCOVA-lek-14-15", hvor "Estimate" der er "Coefficient" her, og mere til
model_params_aov <- model_aov |>
  parameters::model_parameters()
model_params_aov

model_params_lm <- model_lm |>
  parameters::model_parameters()
model_params_lm


#Daniel lavede nogle manuelle formler i lektion 11, og de vil i vores tilfælde se sådan ud.
#Man plotter basically bare koefficienterne ind i modellen.
#tror ikke det skal bruges til noget, lader det bare lige stå hvis det hjælper folk med at forstå sammenhængen.
#Difference = 19.95-0.37*Baseline+1.83*Group-0.17*Sex-0.15*Baseline:Group

#Kontrol = 2
#Difference = 19.95-0.37(Baseline)+1.83*2-0.17(Sex)-0.15*(Baseline*2)

#Intervention = 1
#Difference = 19.95-0.37(Baseline)+1.83*1-0.17(Sex)-0.15*(Baseline*1)

#Opdagede at det faktisk er det samme som sker i #trin 4 i "ANCOVA-lek-14-15", så sætter det lige ind, men forstår det ikke

## Trin 4: Forudsigelser for bestemte patienter
# Som i session 15 regner vi først i hånden med koefficienterne...
b <- coef(model_lm)
b

# Patient A: kvinde (referenceniveau), baseline 60 mmol/mol, telemonitorering
# Patient B: mand, baseline 80 mmol/mol, standard of care
names(b)   # tjek rækkefølgen af koefficienterne
linpred_A <- b["(Intercept)"] + b["Baseline"] * 60 + b["GroupIntervention"] * 1 +
  b["Baseline:GroupIntervention"] * 60
linpred_B <- b["(Intercept)"] + b["Baseline"] * 80 + b[grep("^Sex", names(b))] * 1
unname(c(A = linpred_A, B = linpred_B))   # forudsagt ændring i mmol/mol

# ...og derefter med predictions(), som giver det samme plus SE og 95% CI
grid <- data.frame( #dette virker ikke, har forsøgt at ændre i det, men kan ikke finde fejlen, så har bare sat det tilbage til det originale
  Group    = factor(c("Intervention", "Control"), levels = levels(data$Group)),
  Sex      = factor(levels(data$Sex)[c(1, 2)],   levels = levels(data$Sex)),
  Baseline = c(60, 80)
)
grid
predictions(model, newdata = grid)
# Identitets-link: type = "link" og type = "response" giver det samme i en lineær model.


##ASSUMTION ASSESMENTS##
# Ved ANCOVA antages følgende:
# 1. normalfordeling af residualer
# 2. homoskedacitet - af varians og regression slopes
# 3. linearitet - The covariate has a linear relationship with the dependent variable within each group.
# Tester normalfordeling af residualer med histogram og qq-plot, har lavet om i histogrammet
residuals <- residuals(model_lm)

par(mfrow = c(1, 2))
hist(residuals, breaks = 20, freq = FALSE,#normalfordelingen vises som en tæthedsskala; Tæthedsskala (density) betyder, at søjlernes areal viser andelen af observationer, ikke deres antal. Det samlede areal af alle søjlerne er 1 (altså 100 %).
     xaxs = "i", yaxs = "i",
     main = "Histogram of residuals", xlab = "Residual", ylab = "Density")
curve(dnorm(x, mean = mean(residuals), sd = sd(residuals)),
      col = "red", lwd = 2, add = TRUE)
qqnorm(residuals, main = "Q-Q plot of residuals")
qqline(residuals, col = "red")
par(mfrow = c(1, 1))

#Tester normalfordeling af residualer med shapiro-wilk test
shapiro_test <- shapiro.test(residuals)
print(shapiro_test) #W = 0.96143, p-value = 1.822e-07

#er W tæt på 1 kan der antages normalfordeling

#Tester homoskedacitet med leveneTest
leveneTest(residuals ~ ancova_data$Group)
#den er signifikant (F = 8,67, p = 0,0035). Variansen af modellens fejl er altså forskellig i Control og Intervention,
#så antagelsen om ens varians er IKKE opfyldt.

tapply(residuals(model_lm), ancova_data$Group, sd)

#Control Intervention
#8.724576     6.043697

#Undersøger linearitet for residualerne - har haft svært ved at finde standerdiserede metoder for dette
ancova_data$residuals <- residuals(model_lm)
ancova_data$fitted <- fitted(model_lm)

ggscatter(ancova_data, x = "fitted", y = "residuals",
          color = "Group", palette = "jco",
          add = "loess") +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(x = "Predicted difference in HbA1c (mmol/mol)",
       y = "Residual")

#Undersøger residualkurvernes afstand fra nul
for (g in levels(ancova_data$Group)) {
  d  <- subset(ancova_data, Group == g)
  lo <- loess(residuals ~ fitted, data = d)
  cat(g, ": max =", round(max(abs(fitted(lo))), 2),
      " median =", round(median(abs(fitted(lo))), 2),
      " RMS =", round(sqrt(mean(fitted(lo)^2)), 2), "\n")
}

#Control : max = 3.5  median = 0.4  RMS = 0.8
#Intervention : max = 3.19  median = 0.7  RMS = 1.02

#De største afvigelser ligger mellem 3.19-3.5, gennemsnitsafvigelsen ligger mellem 0.8-1.02 med en median mellem 0.4-0.7

##Post-hoc: compare the adjusted means
# Estimated marginal means, den forudsagte ændring i Hba1c for hver gruppe
emm <- emmeans(model_lm, ~ Group)
emm

#Group        emmean    SE  df lower.CL upper.CL
#Control       -3.68 0.644 314    -4.95    -2.42
#Intervention -11.46 0.603 314   -12.65   -10.28

# Pairwise comparisons, output er den justerede gruppeforskel ved gennemsnitlig baseline
pairs(emm, infer = TRUE)

#contrast               estimate    SE  df lower.CL upper.CL t.ratio p.value
#Control - Intervention     7.78 0.855 314      6.1     9.46   9.097 <0.0001

#Differencen i forhold til baseline
emtrends(model_lm, ~ Group, var = "Baseline", infer = TRUE)

#Group        Baseline.trend     SE  df lower.CL upper.CL t.ratio p.value
#Control              -0.369 0.0403 314   -0.448    -0.29  -9.164 <0.0001
#Intervention         -0.520 0.0456 314   -0.609    -0.43 -11.396 <0.0001

#Results are averaged over the levels of: Sex
#Confidence level used: 0.95

#Outputtet siger: Pr. enhed højere baseline HbA1c falder differencen med 0,369 i kontrolgruppen og 0,52 i interventionsgruppen.
#Desto højere baseline desto større fald. Der ses dog stejlere fald ved baseline.

##### Making a plot #####
b1_mean <- mean(ancova_data$Baseline)
b1_sd   <- sd(ancova_data$Baseline)
# Estimated marginal means
emm_plot <- emmeans(model_lm, ~ Group | Baseline,
                    at = list(Baseline = round(c(b1_mean - b1_sd, b1_mean, b1_mean + b1_sd)))) #min hjerne fatter ikke helt hvorfor vi gør det her

library(sandwich)
emm_rob <- emmeans(model_lm, ~ Group | Baseline,
                   at = list(Baseline = c(b1_mean - b1_sd, b1_mean, b1_mean + b1_sd)),
                   vcov. = vcovHC(model_lm, type = "HC3"))

pairs(emm_rob, infer = TRUE)

# Convert to dataframe
emm_df <- as.data.frame(emm_plot)


# Interaction plot - det er det som er lavet i "ANCOVA-lek14-15.R", dog uden køn da det ikke rigtig gav mening
emm_plot <- ggplot(emm_df,
                   aes(x = factor(Baseline), y = emmean, colour = Group, group = Group)) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = lower.CL, ymax = upper.CL), width = 0.15, linewidth = 0.7) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  #facet_wrap(~ Sex) +
  scale_colour_jco(breaks = c("Control", "Intervention"),
                   labels = c("Standard of care (control)", "Telemonitoring (intervention)")) +
  labs(title = "Estimated mean HbA1c change by group, sex and baseline",
       x = "HbA1c baseline (mmol/mol)",
       y = "Estimated mean HbA1c change (mmol/mol)",
       colour = NULL) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "bottom")
emm_plot

# Interaction plot - forsøger her at lave et plot ud fra det vi er blevet undervist i i lektion 15. Ser ud til er være lidt det samme som Simon havde lavet i ovenstående bare dette er formateret grimmere

emm_plot2 <- ggplot(emm_df,
       aes(x = Baseline, y = emmean, color = Group, group = Group)) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  geom_errorbar(
    aes(ymin = lower.CL, ymax = upper.CL),
    width = 0.15,
    linewidth = 0.7
  ) +
  scale_colour_jco(breaks = c("Control", "Intervention"),
                    labels = c("Standard of care (control)", "Telemonitoring (intervention)")) +
  labs(
    title = "Interaction between Baseline and Group",
    x = "Baseline HbA1c (mmol/mol)",
    y = "Estimated marginal mean change in HbA1c (mmol/mol)",
    color = "Group"
  ) +
  theme_minimal(base_size = 13)
emm_plot2

#Plot fra "ANCOVA-HbA1c.R", er nu usikker på hvad dette præcist fortæller, den inddrager vel slet ikke emmeans?
plot_grid <- expand.grid(
  Baseline = seq(min(ancova_data$Baseline),
                 max(ancova_data$Baseline), length.out = 100),
  Group    = levels(ancova_data$Group),
  Sex      = levels(ancova_data$Sex)[1]
)
plot_grid$Difference <- predict(model_lm, newdata = plot_grid)

final_plot <- ggplot(ancova_data, aes(Baseline, Difference, colour = Group)) +
  geom_point(alpha = 0.4) +
  geom_line(data = plot_grid, linewidth = 1.1) +
  scale_colour_jco(breaks = c("Control", "Intervention"),
                   labels = c("Standard of care (control)", "Telemonitoring (intervention)")) +
  guides(colour = guide_legend(nrow = 2)) +
  labs(x = "HbA1c baseline (mmol/mol)",
       y = "HbA1c change (mmol/mol)",
       colour = NULL) +
  theme_minimal(base_family = "serif") +
  theme(legend.position = "bottom")
final_plot

#####################################
## Trin 7: Klar formidling         ##
#####################################
avg_predictions(model_lm, variables = list(Group = c("Control", "Intervention")))
ate <- avg_comparisons(model_lm, variables = "Group")   # forskel (Intervention - Control)
ate

cat(sprintf(paste0(
  "Hvis alle patienter havde fået telemonitorering, ville HbA1c i gennemsnit være ",
  "faldet %.1f mmol/mol %s end med standard of care (95%% CI for forskellen ",
  "%.1f til %.1f mmol/mol; p = %.3f)."),
  abs(ate$estimate), ifelse(ate$estimate < 0, "mere", "mindre"),
  ate$conf.low, ate$conf.high, ate$p.value), "\n")
