################
##Load Library##
################
library(haven)
library(dplyr)
library(tableone)
library(tidyr)
library(htmlTable)

#############
##Load Data##
#############

spg_ink_f <- read_sas("./RawDataSecret/adapt_ano_redcap_spg_ink_f.sas7bdat") #Spørgeskema fra Falster (Før langtidsblodsukker)
spg_ink <- read_sas("./RawDataSecret/adapt_ano_redcap_spg_ink.sas7bdat")
stamdata <- read_sas("./RawDataSecret/adapt_ano_redcap_stamdata.sas7bdat") #Stamdata Aalborg: Alder, gruppe, køn mm
stamdata_f <- read_sas("./RawDataSecret/adapt_ano_redcap_stamdata_f.sas7bdat") #Stamdata Falster: Alder, gruppe, køn mm
HbA1c_final <- readRDS("GeneratedData/HbA1c_final.rds") #Det generede datasæt fra datacleaning

#Samler stamdata
###Indsætter ift deres patientnummer, om de er i hhv. interventionsgruppen eller kontrolgruppen, samt alder, køn og om de er afsluttet før tid eller nej
#Tilføj by til stamdata fra Aalborg og til Falster:

#Samler de to data:
stamdata_f_a <- bind_rows( #afsluttet før tid er i denne her del af sættet
  stamdata, #aalborg
  stamdata_f #falster
)
names(stamdata_f_a)


#Samler de to data:
spg_f_a <- bind_rows(
  spg_ink,
  spg_ink_f
)
names(spg_f_a)

#View(stamdata_f_a)
#View(spg_f_a)

names(HbA1c_final)

#############
##Concort flow chart (analyse dropouts and NA data)##
#############
# 1) Total number of NAs in the whole dataset
sum(is.na(HbA1c_final))
colSums(is.na(HbA1c_final))



count(stamdata_f_a) #Assessed for eligibility (n=331)
# Antal per afslutningsmåde
# Fordelt på intervention/kontrol
table(stamdata_f_a$AfslutningMaadeTekst,
      stamdata_f_a$RandomiseringGruppeTekst,
      useNA = "ifany")



#############
##Table 1
#############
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

#View(spg_udvalgt_f_a)

#Omsætter datasættet så pt.id kun fremstår 1 gang
spg_wide_f_a <- spg_udvalgt_f_a %>%
  select(id_Patient, Spoergsmaal, SvarKode) %>%
  pivot_wider(
    names_from = Spoergsmaal,
    values_from = SvarKode
  )

#View(spg_wide_f_a)

#Faktoriserer alle kategoriske værdier
spg_wide_f_a_chr <- spg_wide_f_a %>%
  mutate(
    `Har du haft svære hypoglykæmier de seneste 12 måneder?` =
      factor(
        `Har du haft svære hypoglykæmier de seneste 12 måneder?`,
        levels = c(1, 2),
        labels = c("Yes", "No")
      ),
    `Komorbiditeter (choice=Hypertension)` = factor(
      `Komorbiditeter (choice=Hypertension)`,
      levels = c(0, 1),
      labels = c("No", "Yes")
    ),
    `Komorbiditeter (choice=Kardiovaskulær sygdom)` = factor(
      `Komorbiditeter (choice=Kardiovaskulær sygdom)`,
      levels = c(0, 1),
      labels = c("No", "Yes")
    ),
    `Komorbiditeter (choice=Overvægt)` = factor(
      `Komorbiditeter (choice=Overvægt)`,
      levels = c(0, 1),
      labels = c("No", "Yes")
    ),
    `Komorbiditeter (choice=Hyperlipidæmi)` = factor(
      `Komorbiditeter (choice=Hyperlipidæmi)`,
      levels = c(0, 1),
      labels = c("No", "Yes")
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
      labels = c("Yes", "No")
    ),
    `Antidiabetisk medicin (choice=Basal insulin)` = factor(
    `Antidiabetisk medicin (choice=Basal insulin)`,
    levels = c(1, 0),
    labels = c("Yes", "No")
    ),
    `Antidiabetisk medicin (choice=Bolus insulin)` = factor(
      `Antidiabetisk medicin (choice=Bolus insulin)`,
      levels = c(1, 0),
      labels = c("Yes", "No")
    ),
    `Antidiabetisk medicin (choice=Mix insulin)` = factor(
      `Antidiabetisk medicin (choice=Mix insulin)`,
      levels = c(1, 0),
      labels = c("Yes", "No")
    ),
    `Antidiabetisk medicin (choice=Metformin)` = factor(
      `Antidiabetisk medicin (choice=Metformin)`,
      levels = c(1, 0),
      labels = c("Yes", "No")
    ),
    `Antidiabetisk medicin (choice=Sulfonylurea)` = factor(
      `Antidiabetisk medicin (choice=Sulfonylurea)`,
      levels = c(1, 0),
      labels = c("Yes", "No")
    ),
    `Antidiabetisk medicin (choice=DPP-4)` = factor(
      `Antidiabetisk medicin (choice=DPP-4)`,
      levels = c(1, 0),
      labels = c("Yes", "No")
    ),
    `Antidiabetisk medicin (choice=GLP-1)` = factor(
      `Antidiabetisk medicin (choice=GLP-1)`,
      levels = c(1, 0),
      labels = c("Yes", "No")
    ),
    `Antidiabetisk medicin (choice=SGLT2)` = factor(
      `Antidiabetisk medicin (choice=SGLT2)`,
      levels = c(1, 0),
      labels = c("Yes", "No")
    ),
    `Antidiabetisk medicin (choice=Anden medicin)` = factor(
      `Antidiabetisk medicin (choice=Anden medicin)`,
      levels = c(1, 0),
      labels = c("Yes", "No")
    ),
    `Hvilken type basal insulin?` = factor(
      `Hvilken type basal insulin?`,
      levels = c(1, 2, 3, 4, 5, 6),
      labels = c("Human insulin", "Insulin detemir", "Insulin glargine U100", " Insulin glargine U300", "Insulin degludec", "Other type")
      ),
    )


#View(spg_wide_f_a_chr)
names(spg_wide_f_a_chr)
#Merger spg skemaeer og stamdata til table1 data
table1_data <- stamdata_f_a %>%
  left_join(
    HbA1c_final %>% select(-AlderInklusionInterval, -Koen, -RandomiseringGruppeKode, -RandomiseringGruppeTekst, -AfslutningMaadeKode, -AfslutningMaadeTekst),
    by = "id_Patient"
  ) %>%
  left_join(
    spg_wide_f_a_chr,
    by = "id_Patient"
  )
#View(table1_data)
names(table1_data)

table1_data <- table1_data %>%
  mutate( By = factor(
    By,
    levels =c("Aalborg", "Falster"),
    labels = c("Steno AAUH", "Steno NFH")
  )
)


###################
###Data cleaning###
###################

#Der er nogle meget lange titler på variablerne, det vil jeg gerne lige ændre, da det ser lidt træls ud, og man kan nok godt definere dem kortere

table1_data <- table1_data %>%
  rename(
    Age = AlderInklusionInterval,
    Sex = Koen,
    GroupCode = RandomiseringGruppeKode,
    GroupText = RandomiseringGruppeTekst,
    FollowUpCode = AfslutningMaadeKode,
    FollowUpText = AfslutningMaadeTekst,
    City = By,
    HbA1cUnit = ResultatEnhed_faelles,
    `Years with diabetes` = `Antal år med diabetes`,
    `Severe hypoglycaemia, last 12 mths` = `Har du haft svære hypoglykæmier de seneste 12 måneder?`,
    `Insulin dosage (IU/day)` = `Hvor meget insulin tager du i døgnet? (basal + bolus + mix)`,
    Hypertension = `Komorbiditeter (choice=Hypertension)`,
    Obesity = `Komorbiditeter (choice=Overvægt)`,
    `Cardiovascular disease ` = `Komorbiditeter (choice=Kardiovaskulær sygdom)`,
    Hyperlipidemia= `Komorbiditeter (choice=Hyperlipidæmi)`,
    Smoking = Rygning,
    `Alcohol usage (bev/week)` = `Hvor mange genstande alkohol drikker du om ugen?`,
    `Excercise (hr/week)` = `Hvor mange timer motionerer du om ugen? (Inkluderer også f.eks. gåture, cykling til og fra arbejde)`,
    Hypoglycaemia = `Har du oplevet at have lavt blodsukker (hypoglykæmi)?`,
    `Basal insulin` = `Antidiabetisk medicin (choice=Basal insulin)`,
    `Bolus insulin` = `Antidiabetisk medicin (choice=Bolus insulin)`,
    `Mix insulin` = `Antidiabetisk medicin (choice=Mix insulin)`,
    Metformin = `Antidiabetisk medicin (choice=Metformin)`,
    Sulfonylurea = `Antidiabetisk medicin (choice=Sulfonylurea)`,
    `DPP-4`  = `Antidiabetisk medicin (choice=DPP-4)`,
    `GLP-1` = `Antidiabetisk medicin (choice=GLP-1)`,
    `SGLT2` = `Antidiabetisk medicin (choice=SGLT2)`,
    `Other medication` = `Antidiabetisk medicin (choice=Anden medicin)`,
    `Basal insulin type`= `Hvilken type basal insulin?`
  )

#View(table1_data)
names(table1_data)

#Kigger bare lige på de kolonner der er NA, ved ikke om eller hvordan vi skal bruge det
sum(is.na(table1_data)) #Samlet antal NA
#[1] 20
colSums(is.na(table1_data)) #Viser hvilke kolonner NA opstår og hvor hyppigt
which(is.na(table1_data$BMI)) #Viser hvilken række i kolonnen der er NA
#[1] 25 (ovenstående)
which(is.na(table1_data$`HbA1cFollowUp`))
which(is.na(table1_data$`Years with diabetes`))
#[1]  34  39  66 120 136 148 170 208 252 275 309 (ovenstående)
which(is.na(table1_data$`Severe hypoglycaemia, last 12 mths`))
which(is.na(table1_data$`Insulin dosage (IU/day)`))
which(is.na(table1_data$Smoking))
which(is.na(table1_data$`Alcohol usage (bev/week)`))
which(is.na(table1_data$`Excercise (hr/week)`))
which(is.na(table1_data$Hypoglycaemia))
#[1] 252 (alle ovenstående)

#Fjerner de deltagere, som er afsluttet før tid

table1_data <- table1_data %>%
  filter(
    FollowUpText == "Fuldført som planlagt",
    !is.na(HbA1cBaseline),
    !is.na(HbA1cFollowUp),
    !is.na(GroupText),
    !is.na(Sex)
  ) %>%
  mutate(
    GroupText = relevel(factor(GroupText),
                        ref = "Kontrol"),
    Sex = factor(Sex),
    HbA1c_diff = HbA1cFollowUp - HbA1cBaseline
  )

#View(table1_data)
#Der bør nu være 319 deltagere
nrow(table1_data)
names(table1_data)

#Gemmer data
getwd()
saveRDS(table1_data, file = "GeneratedData/table1_data.rds") #Har bare gemt data igen med denne linje efter datacleaning også, og så overwriter den
table1_data <- readRDS("GeneratedData/table1_data.rds")

View(table1_data)

###############
###Table One###
###############

?CreateTableOne()

#Definerer variabler
vars <- c(
  "City",
  "Age",
  "Sex",
  "BMI",
  "Years with diabetes",
  "Severe hypoglycaemia, last 12 mths",
  "Insulin dosage (IU/day)",
  "Basal insulin",
  "Basal insulin type",
  "Bolus insulin",
  #"Mix insulin",
  "Metformin",
  "Sulfonylurea",
  "DPP-4",
  "GLP-1",
  "SGLT2",
  #"Other medication",
  "Hypertension",
  "Obesity",
  "Cardiovascular disease ",
  "Hyperlipidemia",
  "HbA1cBaseline"
  #"HbA1cFollowUp",
  #"HbA1c_diff"
)

#Definerer faktoriserede variabler
factorVars <- c(
  "City",
  "Sex",
  "Basal insulin",
  "Basal insulin type",
  "Bolus insulin",
  #"Mix insulin",
  "Metformin",
  "Sulfonylurea",
  "DPP-4",
  "GLP-1",
  "SGLT2",
  #"Other medication",
  "Hypertension",
  "Obesity",
  "Cardiovascular disease ",
  "Hyperlipidemia"
)

(table1_final <- CreateTableOne(
  vars = vars,
  strata = "GroupText",
  factorVars = factorVars,
  data = table1_data,
  addOverall = TRUE,
  test = FALSE
))

#Printer en html tabel
tab1 <- print(
  table1_final,
  cramVars = c("City", "Sex"),
  #showAllLevels = TRUE,
  printToggle = TRUE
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
