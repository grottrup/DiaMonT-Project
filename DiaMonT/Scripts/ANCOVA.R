###########
##Library##
###########
library(emmeans)

#############
##Load Data##
#############
HbA1c_final <- readRDS("../GeneratedData/HbA1c_final.rds")
View(HbA1c_final)

##########################
## Klargøring til ANCOVA##
##########################
#Opretter ANCOVA-datasæt med stamdata
ancova_data <- HbA1c_final %>%
  select(
    id_Patient,
    RandomiseringGruppeTekst,
    AfslutningMaadeTekst,
    Koen,
    HbA1cBaseline,
    HbA1cFollowUp
  )

#Undersøger datatyper og kategorier
str(ancova_data)
table(ancova_data$RandomiseringGruppeTekst, useNA = "ifany")
table(ancova_data$AfslutningMaadeTekst, useNA = "ifany")
table(ancova_data$Koen, useNA = "ifany")

colSums(is.na(ancova_data))

################################
##Opretter nyt komplet dataset##
################################
#Ekskluderer patienter afsluttet før tid samt patienter med manglende værdier
############################
## Create complete dataset
############################

ancova_complete <- ancova_data %>%
  filter(
    AfslutningMaadeTekst == "Fuldført som planlagt",
    !is.na(HbA1cBaseline),
    !is.na(HbA1cFollowUp),
    !is.na(RandomiseringGruppeTekst),
    !is.na(Koen)
  ) %>%
  mutate(
    RandomiseringGruppeTekst = factor(RandomiseringGruppeTekst),
    Koen = factor(Koen)
  ) %>%
  droplevels()

View(ancova_complete)

#Kontrollerer antal:
table(ancova_complete$RandomiseringGruppeTekst)
#Intervention      Kontrol
#   163          156

table(
  ancova_complete$AfslutningMaadeTekst,
  ancova_complete$RandomiseringGruppeTekst
)
#                        Intervention Kontrol
#Fuldført som planlagt          163     156


table(
  ancova_complete$Koen,
  ancova_complete$RandomiseringGruppeTekst
)
#  Intervention Kontrol
#Kvinde           62      40
#Mand            101     116

nrow(ancova_complete)
#Patienter i alt efter ekslusion = 319



##################
##ANCOVA Analyse##
##################
#Sætter kontrolgruppen som referencegruppe

ancova_complete$RandomiseringGruppeTekst <- relevel(
  ancova_complete$RandomiseringGruppeTekst,
  ref = "Kontrol"
)

ancova_model <- lm(
  HbA1cFollowUp ~ HbA1cBaseline +
    RandomiseringGruppeTekst +
    Koen,
  data = ancova_complete
)

summary(ancova_model)


######################
##Test Interaktionen##
######################

ancova_interaction <- lm(
  HbA1cFollowUp ~ HbA1cBaseline * RandomiseringGruppeTekst +
    Koen,
  data = ancova_complete
)

anova(ancova_model, ancova_interaction)

summary(ancova_interaction)

confint(ancova_interaction)

#########
##Plots##
#########
par(mfrow = c(2, 2))
plot(ancova_interaction)
par(mfrow = c(1, 1))


###########################################
#Beregning af de justerede gruppeforskelle#
###########################################
emmeans(
  ancova_interaction,
  pairwise ~ RandomiseringGruppeTekst,
  at = list(HbA1cBaseline = c(50, 60, 70))
)





