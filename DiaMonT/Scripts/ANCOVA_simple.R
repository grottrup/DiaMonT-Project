###########
##Library##
###########
library(dplyr)
library(emmeans)
library(ggsci)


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
         Koen = factor(Koen),
         hba1c_diff = HbA1cFollowUp - HbA1cBaseline)

nrow(ancova_data)                                        # 319
table(ancova_data$RandomiseringGruppeTekst)              # 156 kontrol / 163 intervention
table(ancova_data$Koen, ancova_data$RandomiseringGruppeTekst)

final_model <- lm(hba1c_diff ~ RandomiseringGruppeTekst+Koen+HbA1cBaseline+HbA1cBaseline:RandomiseringGruppeTekst,
             data = ancova_data)


#######################
##Endelige resultater##
#######################
summary(final_model)
confint(final_model)
