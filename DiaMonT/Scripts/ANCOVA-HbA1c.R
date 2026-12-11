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



##################
##Model 1 og 2##
##################
#ancova_data <- ancova_data |> 
#  mutate(hba1c_diff = HbA1cFollowUp-HbA1cBaseline)

#CFB~treatment (ref:soc)+sex(ref:mand/kvinde)+baseline+baseline:treatment
#model0 <- lm(hba1c_diff ~ RandomiseringGruppeTekst + Koen,
#             data = ancova_data)

final_model <- lm(hba1c_diff ~ RandomiseringGruppeTekst+Koen+HbA1cBaseline+HbA1cBaseline:RandomiseringGruppeTekst,
             data = ancova_data)


#######################
##Endelige resultater##
#######################
summary(final_model)
confint(final_model)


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

par(mfrow = c(1, 2))
hist(residualer, breaks = 20,
     main = "Histogram of residuals", xlab = "Residual", ylab = "Count")
qqnorm(residualer, main = "Q-Q plot of residuals")
qqline(residualer, col = "red")
par(mfrow = c(1, 1))

# for at en lineær regressions model giver mening skal residualerne være normal fordelte... men der er undtagelser...
# hvis residualerne er normal fordelte så kan vi tolke på vores resultater på en meningsfuld måde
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
ggsave("GeneratedData/ancova_plot.pdf", final_plot, width = 6, height = 5)
