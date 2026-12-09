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
ancova_data <- HbA1c_final %>%
  select(id_Patient, RandomiseringGruppeTekst, AfslutningMaadeTekst,
         Koen, HbA1cBaseline, HbA1cFollowUp) %>%
  filter(AfslutningMaadeTekst == "Fuldført som planlagt",
         !is.na(HbA1cBaseline), !is.na(HbA1cFollowUp),
         !is.na(RandomiseringGruppeTekst), !is.na(Koen)) %>%
  mutate(RandomiseringGruppeTekst = relevel(factor(RandomiseringGruppeTekst),
                                            ref = "Kontrol"),
         Koen = factor(Koen))

nrow(ancova_data)                                        # 319
table(ancova_data$RandomiseringGruppeTekst)              # 156 kontrol / 163 intervention
table(ancova_data$Koen, ancova_data$RandomiseringGruppeTekst)


##################
##Model 1 og 2##
##################
# Model 1: ANCOVA – follow-up HbA1c justeret for baseline HbA1c og køn
model1 <- lm(HbA1cFollowUp ~ HbA1cBaseline + RandomiseringGruppeTekst + Koen,
             data = ancova_data)

# Model 2: Model 1 + interaktion mellem baseline HbA1c og gruppe
model2 <- lm(HbA1cFollowUp ~ HbA1cBaseline * RandomiseringGruppeTekst + Koen,
             data = ancova_data)


######################################
##F-test: hvilken model skal bruges?##
######################################
# Partial F-test: er linjerne parallelle (model 1) eller ej (model 2)?
f_test <- anova(model1, model2)
f_test

p_interaktion <- f_test$`Pr(>F)`[2]
interaktion   <- p_interaktion < 0.05

if (interaktion) {
  final_model <- model2
  model_navn  <- "Model 2 (HbA1cFollowUp ~ HbA1cBaseline * Group + Sex)"
  cat(sprintf("\nF-test: p = %.3f -> Signifikant interaktion. Effekten afhænger af baseline HbA1c.\nEndelig model: %s\n\n",
              p_interaktion, model_navn))
} else {
  final_model <- model1
  model_navn  <- "Model 1 (ANCOVA)"
  cat(sprintf("\nF-test: p = %.3f -> Ingen signifikant interaktion. Linjerne kan antages parallelle.\nEndelig model: %s\n\n",
              p_interaktion, model_navn))
}


#######################
##Endelige resultater##
#######################
summary(final_model)
confint(final_model)

# F-test for hver variabel i den endelige model
drop1(final_model, test = "F")

# Justerede gennemsnit pr. gruppe og forskel (Intervention - Kontrol).
# Negativ forskel = lavere HbA1c ved intervention.
# Ved model 2 er forskellen beregnet ved gennemsnitlig baseline HbA1c.
emm <- emmeans(final_model, ~ RandomiseringGruppeTekst)
emm
summary(contrast(emm, method = "revpairwise"), infer = TRUE)

# Ved model 2: hældningen for baseline HbA1c i hver gruppe
if (interaktion) {
  emtrends(final_model, ~ RandomiseringGruppeTekst, var = "HbA1cBaseline")
}


################
##Modelkontrol##
################
# Residualerne skal være ca. normalfordelte med konstant varians
residualer <- resid(final_model)

par(mfrow = c(1, 2))
hist(residualer, breaks = 20,
     main = "Histogram of residuals", xlab = "Residual", ylab = "Count")
qqnorm(residualer, main = "Normal Q-Q plot")
qqline(residualer, col = "red")
par(mfrow = c(1, 1))

# Gem begge plots i én fil
pdf("GeneratedData/residualer.pdf", width = 8, height = 4)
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
plot_grid$HbA1cFollowUp <- predict(final_model, newdata = plot_grid)

final_plot <- ggplot(ancova_data, aes(HbA1cBaseline, HbA1cFollowUp,
                                      colour = RandomiseringGruppeTekst)) +
  geom_point(alpha = 0.4) +
  geom_line(data = plot_grid, linewidth = 1.1) +
  scale_colour_jco(breaks = c("Kontrol", "Intervention"),
                        labels = c("Standard of care (control)", "Telemonitoring (intervention)")) +
  guides(colour = guide_legend(nrow = 2)) +
  labs(title = model_navn,
       x = "HbA1c baseline (mmol/mol)",
       y = "HbA1c follow-up (mmol/mol)",
       colour = NULL) +
  theme_minimal(base_family = "serif") +
  theme(legend.position = "bottom")

final_plot
ggsave("GeneratedData/ancova_plot.pdf", final_plot, width = 6, height = 5)
