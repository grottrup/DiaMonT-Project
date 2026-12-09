###########
##Library##
###########
library(dplyr)
library(emmeans)
library(ggplot2)


#############
##Load Data##
#############
HbA1c_final <- readRDS("../GeneratedData/HbA1c_final.rds")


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


###########
##Model 1##
###########
# ANCOVA: follow-up HbA1c justeret for baseline HbA1c og køn
model1 <- lm(HbA1cFollowUp ~ HbA1cBaseline + RandomiseringGruppeTekst + Koen,
             data = ancova_data)

summary(model1)
confint(model1)

# F-test for hver variabel (rækken RandomiseringGruppeTekst = test af gruppeeffekten)
drop1(model1, test = "F")

# Justerede gennemsnit pr. gruppe
emm1 <- emmeans(model1, ~ RandomiseringGruppeTekst)
emm1

# Justeret forskel: Intervention - Kontrol (negativ = lavere HbA1c ved intervention)
summary(contrast(emm1, method = "revpairwise"), infer = TRUE)


###########
##Model 2##
###########
# Model 1 + interaktion mellem baseline HbA1c og gruppe.
# Bruges KUN til at teste, om linjerne er parallelle (forudsætning for ANCOVA).
model2 <- lm(HbA1cFollowUp ~ HbA1cBaseline * RandomiseringGruppeTekst + Koen,
             data = ancova_data)

# Partial F-test: p > 0.05 -> linjerne er parallelle -> model 1 rapporteres
anova(model1, model2)

# KUN hvis F-testen er signifikant (p < 0.05):
# justeret forskel (Intervention - Kontrol) ved baseline 50, 60 og 70 mmol/mol
emm2 <- emmeans(model2, ~ RandomiseringGruppeTekst | HbA1cBaseline,
                at = list(HbA1cBaseline = c(50, 60, 70)))
summary(contrast(emm2, method = "revpairwise"), infer = TRUE)


##################
##Modelkontrol##
##################
# Residualerne skal være ca. normalfordelte med konstant varians
par(mfrow = c(2, 2))
plot(model1)
par(mfrow = c(1, 1))

hist(resid(model1), breaks = 20,
     main = "Histogram af residualer", xlab = "Residual")


########
##Plot##
########
# Punkter = patienter. Linjer = model 1 (parallelle linjer pr. gruppe)
ancova_data$fit1 <- fitted(model1)

ggplot(ancova_data, aes(HbA1cBaseline, HbA1cFollowUp,
                        colour = RandomiseringGruppeTekst)) +
  geom_point(alpha = 0.4) +
  geom_smooth(aes(y = fit1), method = "lm", se = FALSE, formula = y ~ x) +
  labs(x = "HbA1c ved baseline (mmol/mol)",
       y = "HbA1c ved follow-up (mmol/mol)",
       colour = NULL) +
  theme_minimal() +
  theme(legend.position = "bottom")

ggsave("ancova_plot.pdf", width = 6, height = 5)
