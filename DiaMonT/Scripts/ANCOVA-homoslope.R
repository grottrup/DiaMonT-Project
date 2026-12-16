###########
##Library##
###########
library(dplyr)
library(emmeans)
library(ggsci)
library(ggplot2)
library(showtext)
#font_add_google("EB Garamond", "garamond")   # download once per session
#showtext_auto()                              # use showtext for all plots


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

final_model <- lm(hba1c_diff ~ RandomiseringGruppeTekst+Koen+HbA1cBaseline+HbA1cBaseline:RandomiseringGruppeTekst,
             data = ancova_data)
summary(final_model)
final_model <- aov(hba1c_diff ~ RandomiseringGruppeTekst+Koen+HbA1cBaseline+HbA1cBaseline:RandomiseringGruppeTekst,
             data = ancova_data)

summary(final_model)
confint(final_model)


#######################################################
## Trin 3: Hvad estimerede modellen? (koefficienter) ##
#######################################################
coef_tab <- cbind(Estimate = coef(final_model), confint(final_model))
round(coef_tab, 3)
 
# Rookie mistake #1: Interceptet og koefficienten for Intervention gælder ved
# Baseline = 0 mmol/mol (pga. interaktionen). Ingen patienter har det, så
# koefficienten for Intervention er IKKE behandlingseffekten i vores data.
range(ancova_data$HbA1cBaseline)
 
# Til forskel fra logistisk regression (session 15) er modellen lineær:
# koefficienterne er allerede i mmol/mol, og der er ingen odds at omregne
# (rookie mistake #2 og #3 gælder derfor ikke - kun interaktionen gør effekten
# afhængig af, hvor patienten starter).


# Justerede gennemsnit pr. gruppe og forskel (Intervention - Kontrol).
# Negativ forskel = lavere HbA1c ved intervention.
# Ved model 2 er forskellen beregnet ved gennemsnitlig baseline HbA1c.
emm <- emmeans(final_model, ~ RandomiseringGruppeTekst)
emm
summary(contrast(emm, method = "revpairwise"), infer = TRUE) #de endelige resultater

emtrends(final_model, ~ RandomiseringGruppeTekst, var = "HbA1cBaseline")

################
##Modelkontrol##
################
# Residualerne skal være ca. normalfordelte med konstant varians
residualer <- resid(final_model)
absresidualer <- abs(residualer)

par(mfrow = c(1, 2))
hist(residualer, breaks = 20,
     main = "Histogram of residuals", xlab = "Residual", ylab = "Count")
qqnorm(residualer, main = "Q-Q plot of residuals")
qqline(residualer, col = "red")
par(mfrow = c(1, 1))

# for at en lineær regressions model giver mening skal residualerne være normal fordelte... men der er undtagelser...
# hvis residualerne er normal fordelte så kan vi tolke på vores resultater på en meningsfuld måde
# Gem begge plots i én fil
pdf("Figures/residualer.pdf", width = 8, height = 4)
par(mfrow = c(1, 2))
hist(residualer, breaks = 20,
     main = "Histogram of residuals", xlab = "Residual", ylab = "Count")
qqnorm(residualer, main = "Normal Q-Q plot")
qqline(residualer, col = "red")
par(mfrow = c(1, 1))
dev.off()


#################
##Endeligt plot##
#################
# Linjerne beregnes ud fra den endelige model:
# model 1 giver parallelle linjer, model 2 giver linjer med hver sin hældning.
# Køn holdes fast på referenceniveauet.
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

# --- Antagelse 3 (Zar): Varianshomogenitet / homoskedasticitet (+ linearitet) ---
# Residualer mod prædikterede værdier, farvet efter gruppe:
#   Linearitet: lowess-kurverne skal ligge fladt omkring 0 (ingen krumning)
#   Konstant spredning: punkterne skal danne et jævnt bånd (ingen tragtform)

library(dplyr)
library(emmeans)
library(ggsci)
library(ggplot2)
library(lmtest)   # bptest()  - install.packages("lmtest") hvis den mangler
library(car)      # vif()     - install.packages("car") hvis den mangler
library(showtext)

praed      <- fitted(final_model)     # prædikteret HbA1c-ændring (mmol/mol)
s_res      <- sigma(final_model)      # residualspredning = sqrt(residual MS) (Zar lign. 20.26), mmol/mol
gruppe     <- ancova_data$RandomiseringGruppeTekst
jco        <- pal_jco()(4)                               # JCO-palette fra ggsci (samme som scale_colour_jco)
farver     <- c(Kontrol = jco[1], Intervention = jco[2]) # samme gruppefarver som i slutplottet
linjefarve <- jco[4]                                     # JCO-rød til lowess- og Q-Q-linjer

plot_lin_var <- function() {
  plot(praed, residualer, col = farver[as.character(gruppe)],
       xlab = "Predicted HbA1c change (mmol/mol)", ylab = "Residual (mmol/mol)",
       main = "Residuals (observered − predicted change) vs. predicted change")
  abline(h = 0, lty = 2)
  abline(h = c(-3, 3) * s_res, lty = 3, col = "grey50")            # +/- 3 x residualspredning
  for (g in levels(gruppe)) {                                        # pr. gruppe
    idx <- gruppe == g
    #lines(lowess(praed[idx], residualer[idx]), col = farver[g], lwd = 2)
  }
  #o      <- order(praed)
  #lok_sd <- sqrt(pmax(lowess(praed[o], residualer[o]^2, iter = 0)$y, 0))
  #lines(praed[o],  2 * lok_sd, col = linjefarve, lwd = 2)  # observeret lokal spredning
  #lines(praed[o], -2 * lok_sd, col = linjefarve, lwd = 2)
  legend("bottomright", ncol = 2,
         legend = c("Control", "Intervention",
                    "+/- 2 SD, constant (model assumption)"),
         col = c(farver, "grey50", "grey40"),
         pch = c(16, 16, 15, NA), pt.cex = c(1, 1, 2, NA),
         lty = c(NA, NA, NA, 3),
         bty = "n", cex = 0.8)
}




homoplot = plot_lin_var()


##########################################################

plot_abs <- function(k = 2, labels = c("Control", "Intervention")) {
  lv  <- levels(gruppe)
  col <- farver[lv]                                   # colours in factor order

  op <- par(mar = c(4.5, 4.8, 3.5, 1), las = 1, mgp = c(3, 0.7, 0),
            tcl = -0.3, cex.axis = 0.9, bty = "l")
  on.exit(par(op))

  ylim <- range(absresidualer, c(-1, 1) * (k + 0.5) * s_res)
  plot(praed, absresidualer, type = "n", ylim = ylim,
       xlab = "Predicted HbA1c change (mmol/mol)",
       ylab = "Residual, observed - predicted (mmol/mol)")

  # Constant-variance band (model assumption) and reference lines
  usr <- par("usr")
  rect(usr[1], -k * s_res, usr[2], k * s_res, col = grey(0.94), border = NA)
  abline(h = c(-k, k) * s_res, lty = 3, col = "grey50")
  abline(h = 0, lty = 2, col = "grey30")

  # Points, then one LOWESS trend per group (linearity check)
  points(praed, absresidualer, pch = 16, cex = 0.8,
         col = adjustcolor(farver[as.character(gruppe)], alpha.f = 0.5))
  box()

  title(main = "Residuals vs. predicted change", adj = 0, line = 2, cex.main = 1.1)
  mtext(sprintf("Shaded band: \u00B1%d SD of residuals (%.1f mmol/mol)", k, k * s_res),
        side = 3, line = 0.8, adj = 0, cex = 0.8, col = "grey30")

  legend("bottomright", bty = "n", cex = 0.8, ncol = 2, inset = 0.01,
         legend = c(paste(labels, "(LOWESS)"), "Zero",
                    sprintf("\u00B1%d SD (constant variance)", k)),
         col    = c(col, "grey30", "grey50"),
         pch    = c(16, 16, NA, NA),
         lty    = c(1, 1, 2, 3),
         lwd    = c(2.5, 2.5, 1, 1))
}

plot_abs()        # ±2 SD









absmodel = lm(absresidualer~praed)

a_pred = fitted(absmodel)

plot(a_pred~praed)


###########################################################################
plot_abs_gg <- function(k = 2, labels = c("Control", "Intervention")) {
  df <- data.frame(praed = praed, absres = absresidualer,
                   a_pred = a_pred, gruppe = gruppe)

  ggplot(df, aes(praed, absres)) +
    # Konstant-varians-bånd (modellens antagelse)
    annotate("rect", xmin = -Inf, xmax = Inf, ymin = -k * s_res, ymax = k * s_res,
             fill = grey(0.94)) +
    # Referencelinjer
    geom_hline(aes(yintercept = 0, linetype = "Zero"), colour = "grey30") +
    geom_hline(data = data.frame(y = c(-k, k) * s_res),
               aes(yintercept = y, linetype = "SD"), colour = "grey50") +
    # Punkter pr. gruppe
    geom_point(aes(colour = gruppe), alpha = 0.5, size = 1.8) +
    # Linjen fra absmodel <- lm(absresidualer ~ praed)
    geom_smooth(aes(colour = gruppe), method = "lm", formula = y ~ x,
                se = FALSE, linewidth = 1.2) +
    scale_colour_manual(values = farver, breaks = names(farver),
                        labels = labels, name = NULL) +
    scale_linetype_manual(name = NULL,
      values = c(Fit = "solid", Zero = "dashed", SD = "dotted"),
      breaks = c("Fit", "Zero", "SD"),
      labels = c("Linear fit of |residual| on predicted", "Zero",
                 sprintf("\u00B1%d SD (constant variance)", k))) +
    labs(x = "Predicted HbA1c change (mmol/mol)",
         y = "Residual, observed - predicted (mmol/mol)",
         title = "Residuals vs. predicted change",
         subtitle = sprintf("Shaded band: \u00B1%d SD of residuals (%.1f mmol/mol)",
                            k, k * s_res)) +
    theme_classic(base_size = 11) +
    theme(plot.title    = element_text(face = "bold"),
          plot.subtitle = element_text(colour = "grey30", size = 9),
          legend.position = "bottom", legend.box = "vertical")
}

absmodel <- lm(absresidualer ~ praed * gruppe)   # egen linje pr. gruppe (samme som i plottet)
a_pred   <- fitted(absmodel)

abs_plot <- plot_abs_gg()        # ±2 SD
abs_plot
ggsave("Figures/abs_residualer.pdf", abs_plot, width = 7, height = 5.5)


summary(absmodel)
