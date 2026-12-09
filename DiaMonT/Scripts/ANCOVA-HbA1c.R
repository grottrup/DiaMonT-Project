###########
##Library##
###########
library(dplyr)
library(emmeans)
library(ggplot2)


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


###########
##Model 1##
###########
# ANCOVA: follow-up HbA1c justeret for baseline HbA1c og køn
model1 <- lm(HbA1cFollowUp ~ HbA1cBaseline + RandomiseringGruppeTekst + Koen,
             data = ancova_data)

summary(model1)
confint(model1)

# Justeret forskel: Intervention - Kontrol (negativ = lavere HbA1c ved intervention)
emm1 <- emmeans(model1, ~ RandomiseringGruppeTekst)
emm1
summary(contrast(emm1, method = "revpairwise"), infer = TRUE)

# Modelkontrol: residualerne skal være ca. normalfordelte med konstant varians
par(mfrow = c(2, 2))
plot(model1)
par(mfrow = c(1, 1))


###########
##Model 2##
###########
# Model 1 + interaktion mellem baseline HbA1c og gruppe.
# OBS: gruppe-koefficienten i summary() er effekten ved baseline = 0 og skal
# ikke fortolkes. Brug F-testen og emmeans nedenfor.
model2 <- lm(HbA1cFollowUp ~ HbA1cBaseline * RandomiseringGruppeTekst + Koen,
             data = ancova_data)

summary(model2)

# Partial F-test: er model 2 bedre end model 1?
anova(model1, model2)

# Justeret forskel (Intervention - Kontrol) ved baseline 50, 60 og 70 mmol/mol
emm2 <- emmeans(model2, ~ RandomiseringGruppeTekst | HbA1cBaseline,
                at = list(HbA1cBaseline = c(50, 60, 70)))
summary(contrast(emm2, method = "revpairwise"), infer = TRUE)


########
##Plot##
########
# Punkter = patienter. Fuldt optrukne linjer = model 1. Stiplede = model 2.
ancova_data$fit1 <- fitted(model1)
ancova_data$fit2 <- fitted(model2)

ggplot(ancova_data, aes(HbA1cBaseline, HbA1cFollowUp,
                        colour = RandomiseringGruppeTekst)) +
  geom_point(alpha = 0.4) +
  geom_smooth(aes(y = fit1), method = "lm", se = FALSE, formula = y ~ x) +
  geom_smooth(aes(y = fit2), method = "lm", se = FALSE, formula = y ~ x,
              linetype = "dashed") +
  labs(x = "HbA1c ved baseline (mmol/mol)",
       y = "HbA1c ved follow-up (mmol/mol)",
       colour = NULL) +
  theme_minimal() +
  theme(legend.position = "bottom")

ggsave("ancova_plot.pdf", width = 6, height = 5)
