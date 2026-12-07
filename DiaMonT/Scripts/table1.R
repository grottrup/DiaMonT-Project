################
##Load Library##
################
library(haven)
library(dplyr)
library(tableone)
library(tidyr)
library(htmlTable)
library(gridExtra)

#############
##Load Data##
#############

#Spørgeskema fra Falster (Efter langtidsblodsukker)
#spg_afs_f <- read_sas("Z:/diamont_completed/adapt_ano_redcap_spg_afs_f.sas7bdat")
#View(spg_afs_f)

#Spørgeskema fra Falster (Før langtidsblodsukker)
spg_ink_f <- read_sas("Z:/diamont_completed/adapt_ano_redcap_spg_ink_f.sas7bdat")
#View(spg_ink_f)

#Sprøgeskema fra Aalborg
#spg_afs <- read_sas("Z:/diamont_completed/adapt_ano_redcap_spg_afs.sas7bdat")
#View(spg_afs)

spg_ink <- read_sas("Z:/diamont_completed/adapt_ano_redcap_spg_ink.sas7bdat")
#View(spg_ink)


#Stamdata Aalborg: Alder, gruppe, køn mm
stamdata <- read_sas("Z:/diamont_completed/adapt_ano_redcap_stamdata.sas7bdat")
#View(stamdata)

#stamdata2 <- read_sas("Z:/diamont_completed/adapt_ano_redcap_stamdata2.sas7bdat")
#View(stamdata2)

#Stamdata Falster: Alder, gruppe, køn mm
stamdata_f <- read_sas("Z:/diamont_completed/adapt_ano_redcap_stamdata_f.sas7bdat")
#View(stamdata_f)

#stamdata_f2 <- read_sas("Z:/diamont_completed/adapt_ano_redcap_stamdata_f2.sas7bdat")
#View(stamdata_f2)

#Det generede datasæt fra datacleaning
HbA1c_final <- readRDS("GeneratedData/HbA1c_final.rds")

#Samler stamdata
###Indsætter ift deres patientnummer, om de er i hhv. interventionsgruppen eller kontrolgruppen, samt alder, køn og om de er afsluttet før tid eller nej
#Tilføj by til stamdata fra Aalborg og til Falster:
Stamdata_aalborg <- stamdata %>%
  mutate(By = "Aalborg")
#View(Stamdata_aalborg)

Stamdata_falster <- stamdata_f %>%
  mutate(By = "Falster")
#View(Stamdata_falster)

#Samler de to data:
Stamdata_f_a <- bind_rows(
  Stamdata_aalborg,
  Stamdata_falster
)
#View(Stamdata_f_a)

#Samler spgskema data
###Indsætter ift deres patientnummer, om de er i hhv. interventionsgruppen eller kontrolgruppen, samt alder, køn og om de er afsluttet før tid eller nej
#Tilføj by til stamdata fra Aalborg og til Falster:

spg_ink_aalborg <- spg_ink %>%
  mutate(By = "Aalborg")
View(spg_ink_aalborg)

spg_ink_falster <- spg_ink_f %>%
  mutate(By = "Falster")
View(spg_ink_falster)

#Samler de to data:
spg_f_a <- bind_rows(
  spg_ink_aalborg,
  spg_ink_falster
)

#View(spg_f_a)

#Filtrerer de værdier fra spørgeskemaerne som vi gerne vil have med i table1
spg_udvalgt_f_a <- spg_f_a %>%
  filter(
    Spoergsmaal %in% c(
      "BMI",
      "Antal år med diabetes",
      "Hb1AcBaseline",
      "Har du haft svære hypoglykæmier de seneste 12 måneder?",
      "Komorbiditeter (choice=Hypertension)",
      "Komorbiditeter (choice=Kardiovaskulær sygdom)",
      "Komorbiditeter (choice=Overvægt)",
      "Komorbiditeter (choice=Hyperlipidæmi)",
      "Rygning",
      "Hvor mange genstande alkohol drikker du om ugen?",
      "Hvor mange timer motionerer du om ugen? (Inkluderer også f.eks. gåture, cykling til og fra arbejde)",
      "Har du oplevet at have lavt blodsukker (hypoglykæmi)?",
      "Antidiabetisk medicin (choice=Basal insulin)",
      "Antidiabetisk medicin (choice=Bolus insulin)",
      "Antidiabetisk medicin (choice=Mix insulin)",
      "Antidiabetisk medicin (choice=Metformin)",
      "Antidiabetisk medicin (choice=Sulfonylurea)",
      "Antidiabetisk medicin (choice=DPP-4)",
      "Antidiabetisk medicin (choice=GLP-1)",
      "Antidiabetisk medicin (choice=SGLT2)",
      "Antidiabetisk medicin (choice=Anden medicin)",
      "Hvilken type basal insulin?",
      "Hvor meget insulin tager du i døgnet? (basal + bolus + mix)"
    )
  )

View(spg_udvalgt_f_a)

#Omsætter datasættet så pt.id kun fremstår 1 gang
spg_wide_f_a <- spg_udvalgt_f_a %>%
  select(id_Patient, Spoergsmaal, SvarKode) %>%
  pivot_wider(
    names_from = Spoergsmaal,
    values_from = SvarKode
  )

View(spg_wide_f_a)

#Faktoriserer alle kategoriske værdier
spg_wide_f_a_chr <- spg_wide_f_a %>%
  mutate(
    `Har du haft svære hypoglykæmier de seneste 12 måneder?` =
      factor(
        `Har du haft svære hypoglykæmier de seneste 12 måneder?`,
        levels = c(1, 2),
        labels = c("Ja", "Nej")
      ),
    `Komorbiditeter (choice=Hypertension)` = factor(
      `Komorbiditeter (choice=Hypertension)`,
    levels = c(0, 1),
    labels = c("Nej", "Ja")
  ),
  `Komorbiditeter (choice=Kardiovaskulær sygdom)` = factor(
    `Komorbiditeter (choice=Kardiovaskulær sygdom)`,
    levels = c(0, 1),
    labels = c("Nej", "Ja")
  ),
  `Komorbiditeter (choice=Overvægt)` = factor(
    `Komorbiditeter (choice=Overvægt)`,
    levels = c(0, 1),
    labels = c("Nej", "Ja")
  ),
  `Komorbiditeter (choice=Hyperlipidæmi)` = factor(
    `Komorbiditeter (choice=Hyperlipidæmi)`,
    levels = c(0, 1),
    labels = c("Nej", "Ja")
  ),
    Rygning = factor(
      Rygning,
      levels = c(1, 2, 3),
      labels = c("Ja", "Tidligere", "Nej")
    ),
  `Hvor mange genstande alkohol drikker du om ugen?` = factor(
    `Hvor mange genstande alkohol drikker du om ugen?`,
    levels = c(1, 2, 3, 4, 5),
    labels = c("0-5", "6-10", "11-15", "16-20", ">20")
  ),
    `Hvor mange timer motionerer du om ugen? (Inkluderer også f.eks. gåture, cykling til og fra arbejde)` = factor(
      `Hvor mange timer motionerer du om ugen? (Inkluderer også f.eks. gåture, cykling til og fra arbejde)`,
      levels = c(1, 2, 3, 4, 5),
      labels = c("0-5", "6-10", "11-15", "16-20", ">20")
    ),
    `Har du oplevet at have lavt blodsukker (hypoglykæmi)?` = factor(
      `Har du oplevet at have lavt blodsukker (hypoglykæmi)?`,
      levels = c(1, 2),
      labels = c("Ja", "Nej")
    )
  #`Antidiabetisk medicin (choice=Basal insulin)`,
  #`Antidiabetisk medicin (choice=Bolus insulin)`,
  #`Antidiabetisk medicin (choice=Mix insulin)`,
  #`Antidiabetisk medicin (choice=Metformin)`,
  #`Antidiabetisk medicin (choice=Sulfonylurea)`,
  #`Antidiabetisk medicin (choice=DPP-4)`,
  #`Antidiabetisk medicin (choice=GLP-1)`,
  #`Antidiabetisk medicin (choice=SGLT2)`,
  #`Antidiabetisk medicin (choice=Anden medicin)`,
  #`Hvilken type basal insulin?`,
  )

View(spg_wide_f_a_chr)

#Merger spg skemaeer og stamdata til table1 data
table1_data <- Stamdata_f_a %>%
  left_join(
    HbA1c_final %>% select(-By, -AlderInklusionInterval, -Koen, -RandomiseringGruppeKode, -RandomiseringGruppeTekst, -AfslutningMaadeKode, -AfslutningMaadeTekst),
    by = "id_Patient"
  ) %>%
  left_join(
    spg_wide_f_a_chr,
    by = "id_Patient"
  )
View(table1_data)


#Gemmer data
getwd()
saveRDS(table1_data, file = "GeneratedData/table1_data.rds") #Har bare gemt data igen med denne linje efter datacleaning også, og så overwriter den
table1_data <- readRDS("GeneratedData/table1_data.rds")

###################
###Data cleaning###
###################

#Der er nogle meget lange titler på variablerne, det vil jeg gerne lige ændre, da det ser lidt træls ud, og man kan nok godt definere dem kortere

table1_data <- table1_data %>%
  rename(
    `Svær hypoglykæmi, seneste 12 mdr.` = `Har du haft svære hypoglykæmier de seneste 12 måneder?`,
    `Insulindosis (IE/døgn)` = `Hvor meget insulin tager du i døgnet? (basal + bolus + mix)`,
    Hypertension = `Komorbiditeter (choice=Hypertension)`,
    Overvægt = `Komorbiditeter (choice=Overvægt)`,
    `Kardiovaskulær sygdom` = `Komorbiditeter (choice=Kardiovaskulær sygdom)`,
    Hyperlipidæmi = `Komorbiditeter (choice=Hyperlipidæmi)`,
    `Alkoholforbrug (genstande/uge)` = `Hvor mange genstande alkohol drikker du om ugen?`,
    `Motion (timer/uge)` = `Hvor mange timer motionerer du om ugen? (Inkluderer også f.eks. gåture, cykling til og fra arbejde)`,
    Hypoglykæmi = `Har du oplevet at have lavt blodsukker (hypoglykæmi)?`
  )

View(table1_data)

#Kigger bare lige på de kolonner der er NA, ved ikke om eller hvordan vi skal bruge det
sum(is.na(table1_data)) #Samlet antal NA
#[1] 20
colSums(is.na(table1_data)) #Viser hvilke kolonner NA opstår og hvor hyppigt
which(is.na(table1_data$BMI)) #Viser hvilken række i kolonnen der er NA
#[1] 25 (ovenstående)
which(is.na(table1_data$`HbA1cFollowUp`))
which(is.na(table1_data$`Antal år med diabetes`))
#[1]  34  39  66 120 136 148 170 208 252 275 309 (ovenstående)
which(is.na(table1_data$`Svær hypoglykæmi, seneste 12 mdr.`))
which(is.na(table1_data$`Insulindosis (IE/døgn)`))
which(is.na(table1_data$Rygning))
which(is.na(table1_data$`Alkoholforbrug (genstande/uge)`))
which(is.na(table1_data$`Motion (timer/uge)`))
which(is.na(table1_data$Hypoglykæmi))
#[1] 252 (alle ovenstående)

table1_data <- table1_data %>%
  mutate(
    By = factor(By, levels = c("Falster", "Aalborg"))
  )

###############
###Table One###
###############

?CreateTableOne()

#Definerer variabler
vars <- c(
  "By",
  "AlderInklusionInterval",
  "Koen",
  "BMI",
  "Antal år med diabetes",
  "Rygning",
  "Svær hypoglykæmi, seneste 12 mdr.",
  "Insulindosis (IE/døgn)",
  "Hypertension",
  "Overvægt",
  "Kardiovaskulær sygdom",
  "Hyperlipidæmi",
  "Alkoholforbrug (genstande/uge)",
  "Motion (timer/uge)",
  "Hypoglykæmi"
)

#Definerer faktoriserede variabler
factorVars <- c(
  "By",
  "Koen",
  "Rygning",
  "Hypertension",
  "Overvægt",
  "Kardiovaskulær sygdom",
  "Hyperlipidæmi",
  "Hypoglykæmi"
)



(table1_final <- CreateTableOne(
  vars = vars,
  strata = "RandomiseringGruppeTekst",
  factorVars = factorVars,
  data = table1_data,
  addOverall = TRUE
))

#Printer en html tabel
tab1 <- print(
  table1_final,
  showAllLevels = TRUE,
  printToggle = FALSE
)

htmlTable(
  tab1,
  caption = "Baseline characteristics"
)

#Viser hhv grid og html tabel
grid.table(tab1)
htmlTable(tab1)

#Gemmer tabellen som en csv fil
write.csv(tab1,
          file = "./Tables/table1.csv")

###Bruger ikke nedenstående, men ville bare ikke lige slette det endnu###

#Main function, create a table 1 or summary table
CreateTableOne(data = Hb1ac_Vaerdier_samlet) #rå data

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

Table1data <- Hb1ac_Vaerdier_samlet %>%
  distinct(id_Patient, .keep_all = TRUE)

View(Table1data)

table1 <- CreateTableOne(
  vars = c(
    "AlderInklusionInterval",
    "Koen",
    "AfslutningMaadeTekst",
    "By"
  ),
  strata = "RandomiseringGruppeTekst",
  data = Table1data,
  addOverall = TRUE
)

print(table1, showAllLevels = TRUE)

unique(Hblac_Værdier_samlet$Spoergsmaal)

