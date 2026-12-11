###########
##Library##
###########
library(emmeans)
library(ggplot2)
library(tidyr)

library(dplyr)


#############
##Load Data##
#############

HbA1c_final <- readRDS("../GeneratedData/HbA1c_final.rds")
View(HbA1c_final)

##############
##Data Clean##
##############

HbA1c_final <- HbA1c_final %>%
  mutate(
    RandomiseringGruppeTekst = dplyr::recode(
      RandomiseringGruppeTekst,
      "Kontrol" = "Control",
      "Intervention" = "Intervention"
    )
  )

View(HbA1c_final)

######################
##Visualisering plot##
######################
#HbA1c: Baseline vs Follow-up

#Omdanner datasættet til langt format
hb_plot_data <- HbA1c_final %>%
  select(
    RandomiseringGruppeTekst,
    HbA1cBaseline,
    HbA1cFollowUp
  ) %>%
  pivot_longer(
    cols = c(HbA1cBaseline, HbA1cFollowUp),
    names_to = "Time",
    values_to = "HbA1c"
  ) %>%
  mutate(
    Tidspunkt = factor(
      Time,
      levels = c("HbA1cBaseline", "HbA1cFollowUp"),
      labels = c("Baseline", "Follow-up")
    )
  )



#Beregner gennemsnittet for hver gruppe ved hvert tidspunkt
hb_plot_mean <- hb_plot_data %>%
  group_by(RandomiseringGruppeTekst, Tidspunkt) %>%
  summarise(
    mean = mean(HbA1c, na.rm = TRUE),
    sd = sd(HbA1c, na.rm = TRUE),
    n = sum(!is.na(HbA1c)),
    SE = sd / sqrt(n),
    CI = qt(0.975, df = n - 1) * SE,
    lower_CI = mean - CI,
    upper_CI = mean + CI,
    .groups = "drop"
  )

#Laver selve grafen
ggplot(
  hb_plot_mean,
  aes(
    x = Tidspunkt,
    y = mean,
    color = RandomiseringGruppeTekst,
    group = RandomiseringGruppeTekst
  )
) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +

  # 95% konfidensintervaller
  geom_errorbar(
    aes(
      ymin = lower_CI,
      ymax = upper_CI
    ),
    width = 0.08,
    linewidth = 0.8
  ) +

  labs(
    title = "HbA1c at baseline and follow-up",
    x = "Time",
    y = "Mean HbA1c (mmol/mol)",
    color = "Group"
  ) +
  scale_x_discrete(
    limits = c("Baseline", "Follow-up")
  ) +
  scale_y_continuous(
    limits = c(50, 70),
    breaks = seq(50, 70, by = 5)
  ) +
  theme_minimal(base_family = "serif") +
  scale_colour_jco(breaks = c("Control", "Intervention"),
                   labels = c("Control", "Intervention"))+
  theme(
    plot.title = element_text(hjust = 0.5),
    legend.position = "bottom"
  )

#Save plot
ggsave(
  "../Figures/HbA1c_baseline_followup.png",
  width = 8,
  height = 6,
  dpi = 300
)

