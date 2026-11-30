################
##Load Library##
################
library(haven)
library(dplyr)
library(tableone)

#############
##Load Data##
#############
#Langtidsblodsukker
cgm <- read_sas("Z:/diamont_completed/adapt_ano_cgm.sas7bdat")
View(cgm)

cgm_f <- read_sas("Z:/diamont_completed/adapt_ano_cgm_f.sas7bdat")
View(cgm_f)


#Blodprøver for Aalborg
labka_a <- read_sas("Z:/diamont_completed/adapt_ano_labka_a.sas7bdat")
View(labka_a)


#Spørgeskema fra Falster (Efter langtidsblodsukker)
spg_afs_f <- read_sas("Z:/diamont_completed/adapt_ano_redcap_spg_afs_f.sas7bdat")
View(spg_afs_f)

#Spørgeskema fra Falster (Før langtidsblodsukker)
spg_ink_f <- read_sas("Z:/diamont_completed/adapt_ano_redcap_spg_ink_f.sas7bdat")
View(spg_ink_f)


#Sprøgeskema fra Aalborg
spg_afs <- read_sas("Z:/diamont_completed/adapt_ano_redcap_spg_afs.sas7bdat")
View(spg_afs)

spg_ink <- read_sas("Z:/diamont_completed/adapt_ano_redcap_spg_ink.sas7bdat")
View(spg_ink)


#Stamdata Aalborg: Alder, gruppe, køn mm
stamdata <- read_sas("Z:/diamont_completed/adapt_ano_redcap_stamdata.sas7bdat")
View(stamdata)

#stamdata2 <- read_sas("Z:/diamont_completed/adapt_ano_redcap_stamdata2.sas7bdat")
#View(stamdata2)

#Stamdata Falster: Alder, gruppe, køn mm
stamdata_f <- read_sas("Z:/diamont_completed/adapt_ano_redcap_stamdata_f.sas7bdat")
View(stamdata_f)

#stamdata_f2 <- read_sas("Z:/diamont_completed/adapt_ano_redcap_stamdata_f2.sas7bdat")
#View(stamdata_f2)

#####################
### Data Cleaning ###
#####################


#Lav en kulonne fra med "Aalborg" i "adapt_Ano_labka_a" og en kulonne med "Falser" i "adapt_ano_redcap_spg_asf_f"
labka_a <- labka_a %>%
  mutate(By = "Aalborg")

spg_afs_f <- spg_afs_f %>%
  mutate(By = "Falster")
View(spg_afs_f)

spg_ink_f <- spg_ink_f %>%
  mutate(By = "Falster")
View(spg_ink_f)

#Ændrer navn på variabler, hvilket sørger for kontinuitet i variablerne så man undgår NA værdier
labka_a <- labka_a %>%
  rename(
  TidFraInkl = MaalingTidFraInkl,
  Hb1acResultat = ResultatTekst
)

labka_a <- labka_a %>%
  mutate (Hb1acResultat = as.numeric(Hb1acResultat)
)

View(labka_a)

spg_afs_f <- spg_afs_f %>%
  rename(
    Hb1acResultat = SvarKode
  )
View(spg_afs_f)

spg_ink_f <- spg_ink_f %>%
  rename(
    Hb1acResultat = SvarKode
  )
View(spg_ink_f)

#Nyt datasæt med falsters hæmoglobinværdier:
#Laver et nyt datasæt og tilføjer efter hæmoglobinværdier
Haemoglobin_Vaedier_f_efter <- spg_afs_f %>%
  filter(Spoergsmaal == "Hæmoglobin A1c gruppe; Hb(B) (mmol/L)") %>%
  mutate(Tidspunkt = "Efter",
         Hb1acResultat = as.numeric(Hb1acResultat)
  )
View(Haemoglobin_Vaedier_f_efter)

#Laver et nyt datasæt og tilføjer før hæmoglobinværdier
Haemoglobin_Vaedier_f_før <- spg_ink_f %>%
  filter(Spoergsmaal == "Hæmoglobin A1c gruppe; Hb(B) (mmol/L)") %>%
  mutate(Tidspunkt = "Før",
         Hb1acResultat = as.numeric(Hb1acResultat)
  )
View(Haemoglobin_Vaedier_f_før)


#Overfører Aalborgs hæmoglobinværdier samt Falsters før- og efter værdier til datasættet "Hb1ac_Vaedier_samlet"
Hb1ac_Vaerdier_samlet <- bind_rows(
  Haemoglobin_Vaedier_f_efter %>%
    select(id_Patient, TidFraInkl, Hb1acResultat, By, Tidspunkt),
  labka_a %>%
    select(id_Patient, TidFraInkl, Hb1acResultat, By),
  Haemoglobin_Vaedier_f_før %>%
    select(id_Patient, Hb1acResultat, By, Tidspunkt)
)
View(Hb1ac_Vaerdier_samlet)

#Samle målt hæmoglobin data i én kulonne ###Har jeg gjort anderledes ovenfor
#Haemoglobin_Vaedier_f_a <- Haemoglobin_Vaedier_f_a %>%
#  mutate(Haemoglobinvaerdier = coalesce(
#    as.character(SvarKode),
#    as.character(ResultatTekst),
#  ))
#View(Haemoglobin_Vaedier_f_a)

#Saml MaalingTidFraInkl og TidFraInkl i én kulonne ###Har jeg gjort anderledes ovenfor
#Haemoglobin_Vaedier_f_a <- Haemoglobin_Vaedier_f_a %>%
#  mutate(MaalingTidFraInkl_samlet = coalesce(
#    as.character(MaalingTidFraInkl),
#    as.character(TidFraInkl),
#  ))
#View(Haemoglobin_Vaedier_f_a)

#Laver en fælles enhed for (mmol/mol) for alle værdier:
Hb1ac_Vaerdier_samlet <- Hb1ac_Vaerdier_samlet %>%
  mutate(ResultatEnhed_faelles = "mmol/mol")
View(Hb1ac_Vaerdier_samlet)


#sletter unødvedige kulonner ###Har jeg gjort anderledes ovenfor
#Haemoglobin_Vaedier_f_a <- Haemoglobin_Vaedier_f_a %>%
#  select(-TidFraInkl, -Spoergeskema,-Spoergsmaal,-SvarKode,-SvarTekst,-MaalingTidFraInkl, -NPUKode,-Analysenavn,-Analysekode,-ResultatForholdstegn,-InterntResultatTekst,-InterntResultatNumerisk,-ResultatTekst,-ResultatEnhed)
#View(Haemoglobin_Vaedier_f_a)

#Nu vil jeg gerne udfylde før og efter efter numeriske værdier for Aalborg
#Kontrollér om kulonnen er alfabetisk eller numerisk:
class(Hb1ac_Vaerdier_samlet$TidFraInkl)
[1] "numeric"

###Jeg har åbenbart allerede gjort det numerisk på en eller anden måde, så jeg springer over nedenstående

#Konverter til numerisk:
#Haemoglobin_Vaedier_f_a <- Haemoglobin_Vaedier_f_a %>%
#  mutate(MaalingTidFraInkl_samlet = as.numeric(MaalingTidFraInkl_samlet))
#View(Haemoglobin_Vaedier_f_a)

#Her udfyldes om værdien fra Aalborg er før eller efter
Hb1ac_Vaerdier_samlet <- Hb1ac_Vaerdier_samlet %>%
  group_by(id_Patient) %>%
  mutate(
    Tidspunkt = case_when(
      By == "Aalborg" & TidFraInkl == min(TidFraInkl, na.rm = TRUE)~"Før",
      By == "Aalborg" & TidFraInkl == max(TidFraInkl, na.rm = TRUE)~"Efter",
      TRUE ~ Tidspunkt)
  )%>%
  ungroup()
View(Hb1ac_Vaerdier_samlet)


###Indsætter ift deres patientnummer, om de er i hhv. interventionsgruppen eller kontrolgruppen, samt alder, køn og om de er afsluttet før tid eller nej
#Tilføj hospital til stamdata fra Aalborg og til Falster:
Stamdata_aalborg <- stamdata %>%
  mutate(By = "Aalborg")
View(Stamdata_aalborg)
Stamdata_falster <- stamdata_f %>%
  mutate(By = "Falster")
View(Stamdata_falster)

#Samler de to data:
Stamdata_f_a <- bind_rows(
  Stamdata_aalborg,
  Stamdata_falster
)
View(Stamdata_f_a)

#Overfører stamdata til haemoglobindatasættet:
Hb1ac_Vaerdier_samlet <- Hb1ac_Vaerdier_samlet %>%
  left_join(
    Stamdata_f_a,
    by = c("id_Patient", "By")
  )
View(Hb1ac_Vaerdier_samlet)

#Alle Falsters "Før" TidFraInkl har NA-værdier, da de ikke har haft et målt tidspunkt. Derfor laver jeg dem om til 0 (baseline-værdi)
Hb1ac_Vaerdier_samlet <- Hb1ac_Vaerdier_samlet %>%
  mutate(
    TidFraInkl = ifelse(Tidspunkt == "Før" & is.na(TidFraInkl),0, TidFraInkl)
  )
View(Hb1ac_Vaerdier_samlet)

#Giver datasættet et nyt navn (pga stavefejl)
#HaemoglobinVaerdier_samlet_f_a <- Haemoglobin_Vaedier_f_a
#View(HaemoglobinVaerdier_samlet_f_a)

#Gemmer datasættet
getwd()
saveRDS(Hb1ac_Vaerdier_samlet, file = "GeneratedData/Hb1ac_Vaerdier_samlet.rds")

###############
###Table One###
###############

?CreateTableOne()
#Main function, create a table 1 or summary table
CreateTableOne(data = Hb1ac_Vaerdier_samlet)

#                                                 Overall
#n                                                       652
#id_Patient (mean (SD))                            323217.52 (145227.46)
#TidFraInkl (mean (SD))                           3979181.38 (4041220.36)
#Hb1acResultat (mean (SD))                             60.24 (13.77)
#By = Aalborg (%)                                        594 ( 91.1)
#Tidspunkt = Før (%)                                     331 ( 50.8)
#ResultatEnhed_faelles = mmol/mol (%)                    652 (100.0)
#AlderInklusionInterval (%)
#20-29 år                                                  2 (  0.3)
#30-39 år                                                 18 (  2.8)
#40-49 år                                                 69 ( 10.6)
#50-59 år                                                175 ( 26.8)
#60-69 år                                                237 ( 36.3)
#70-79 år                                                135 ( 20.7)
#80-89 år                                                 16 (  2.5)
#Koen = Mand (%)                                         442 ( 67.8)
#RandomiseringGruppeKode (mean (SD))                    1.50 (0.50)
#RandomiseringGruppeTekst = Kontrol (%)                  323 ( 49.5)
#AfslutningMaadeKode (mean (SD))                        1.02 (0.15)
#AfslutningMaadeTekst = Fuldført som planlagt (%)        638 ( 97.9)


####################
###Data beregning###
####################

#Primær
#Opdel intervention VS kontrol
#Opdel i før og efter langtidsblodsukker (baseline vs endpoint)
##Udelukker dem som ikke fra både intervention og kontrol som ikke har fulført forsøget (kode 2)
#Langtidsblodsukker



#Sekundær
#TIR (Sammenligning af kontrol og intervantionsgruppe)







#####################
### Visualizing   ###
#####################


#Saving a plot
