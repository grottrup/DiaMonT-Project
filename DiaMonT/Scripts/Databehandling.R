###########
##Library##
###########

library(ggplot2)
library(car)
library(emmeans)



#############
##Load Data##
#############
Hb1ac_Vaerdier_samlet <- readRDS("../GeneratedData/Hb1ac_Vaerdier_samlet.rds")
View(Hb1ac_Vaerdier_samlet)




####################
##Data calculating##
####################
#Sammenligning af hhv. interventions- og kontrolgruppens gennemsnitlige HbA1c ved baseline VS endpoint

# Kontroller for dubletter
Hb1ac_Vaerdier_samlet %>%
  count(id_Patient, Tidspunkt) %>%
  filter(n > 1)

# Omdanner fra long til wide format
hb_wide <- Hb1ac_Vaerdier_samlet %>%
  select(
    id_Patient,
    RandomiseringGruppeTekst,
    AfslutningMaadeTekst,
    Tidspunkt,
    Hb1acResultat
  ) %>%
  pivot_wider(
    names_from = Tidspunkt,
    values_from = Hb1acResultat,
    names_glue = "Hb1ac_{Tidspunkt}"
  )

View(hb_wide)

#Fjerner de patinter der er afsluttet før tid
hb_analyse <- hb_wide %>%
  filter(
    AfslutningMaadeTekst != "Afsluttet før tid",
    !is.na(Hb1ac_Før),
    !is.na(Hb1ac_Efter),
    !is.na(RandomiseringGruppeTekst)
  )

# Antal patienter i hver gruppe
table(hb_analyse$RandomiseringGruppeTekst)

# Beregn gennemsnit for hver gruppe og tidspunkt
hb_plot_data <- hb_analyse %>%
  select(
    RandomiseringGruppeTekst,
    Hb1ac_Før,
    Hb1ac_Efter
  ) %>%
  pivot_longer(
    cols = c(Hb1ac_Før, Hb1ac_Efter),
    names_to = "Tidspunkt",
    values_to = "Hb1ac"
  ) %>%
  mutate(
    Tidspunkt = factor(
      Tidspunkt,
      levels = c("Hb1ac_Før", "Hb1ac_Efter"),
      labels = c("Baseline", "Endpoint")
    )
  ) %>%
  group_by(RandomiseringGruppeTekst, Tidspunkt) %>%
  summarise(
    n = n(),
    mean = mean(Hb1ac, na.rm = TRUE),
    sd = sd(Hb1ac, na.rm = TRUE),
    se = sd / sqrt(n),
    CI = qt(0.975, df = n - 1) * se,
    .groups = "drop"
  )

##############################
##Resultater fra hver gruppe##
##############################
#Intervention_baseline: n=	163, mean=	62.09816, SD=	12.942520, SE=	1.0137364, CI=	2.001841

#Intervention_endpoint: n=	163, mean=	51.53988, SD=	8.672537, SE=	0.6792856, CI=	1.341396

#Kontrol_baseline: n=156, mean=	65.58333, SD=	14.996756, SE=	1.2007014, CI=	2.371850

#Kontrol_endpoint: n=	156, mean =	61.28205, SD=	12.870970, SE=	1.0305023, CI=	2.035641




#################
##Visualisering##
#################

HbA1c_plot <- ggplot(
  hb_plot_data,
  aes(
    x = Tidspunkt,
    y = mean,
    color = RandomiseringGruppeTekst,
    group = RandomiseringGruppeTekst
  )
) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  geom_errorbar(
    aes(
      ymin = mean - CI,
      ymax = mean + CI
    ),
    width = 0.08
  ) +
  labs(
    title = "HbA1c ved baseline og endpoint",
    x = "Målingstidspunkt",
    y = "Gennemsnitlig HbA1c (mmol/mol)",
    color = "Randomiseringsgruppe"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5),
    legend.position = "bottom"
  )

ggsave("../Figures/HbA1c_plot.png", plot = HbA1c_plot, width = 8, height = 6, dpi = 300)


##########
##ANCOVA##
##########

#ANCOVA - undersøger om der er forskel i HbA1c ved endpoint mellem interventionsgruppen og kontrolgruppen, når der justeres for deres HbA1c ved baseline
# Sørger for at kontrolgruppen er referencegruppe
hb_analyse$RandomiseringGruppeTekst <- relevel(
  factor(hb_analyse$RandomiseringGruppeTekst),
  ref = "Kontrol"
)

# ANCOVA
ancova_model <- lm(
  Hb1ac_Efter ~ RandomiseringGruppeTekst + Hb1ac_Før,
  data = hb_analyse
)

#######################
#Resultater af ANCOVA##
#######################
summary(ancova_model)

#Call:
#lm(formula = Hb1ac_Efter ~ RandomiseringGruppeTekst + Hb1ac_Før,
#   data = hb_analyse)

#Residuals:
#  Min      1Q  Median      3Q     Max
#-31.257  -4.190   0.081   4.196  38.263

#Coefficients:
#  Estimate Std. Error t value Pr(>|t|)
#(Intercept)                          24.22243    2.08155  11.637   <2e-16 ***
#  RandomiseringGruppeTekstIntervention -7.77278    0.85347  -9.107   <2e-16 ***
#  Hb1ac_Før                             0.56508    0.03037  18.608   <2e-16 ***
  ---
#  Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

#Residual standard error: 7.561 on 316 degrees of freedom
#Multiple R-squared:  0.6023,	Adjusted R-squared:  0.5998
#F-statistic: 239.3 on 2 and 316 DF,  p-value: < 2.2e-16

##########################
##Statistisk Signifikans##
##########################
Anova(ancova_model, type = 2)

#########################################
##Beregning af forskel mellem grupperne##
#########################################

# Justerede gennemsnit
emmeans(ancova_model, ~ RandomiseringGruppeTekst)
#RandomiseringGruppeTekst emmean    SE  df lower.CL upper.CL
#Kontrol                    60.3 0.608 316     59.1     61.5
#Intervention               52.5 0.594 316     51.3     53.7
#Confidence level used: 0.95
y
# Forskel mellem grupperne
pairs(emmeans(ancova_model, ~ RandomiseringGruppeTekst))
#contrast               estimate    SE  df t.ratio p.value
#Kontrol - Intervention     7.77 0.853 316   9.107 <0.0001

# Test for interaktion mellem gruppe og baseline
ancova_interaktion <- lm(
  Hb1ac_Efter ~ Hb1ac_Før * RandomiseringGruppeTekst,
  data = hb_analyse
)

anova(ancova_model, ancova_interaktion)



