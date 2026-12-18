library(dplyr)
library(ggplot2)
library(medisr)
library(splines)
library(caret)


data_train <- medisr::prostate_cancer_train 
data_train <- tibble::tibble(data_train) 
data_test <- medisr::prostate_cancer_test 
data_test <- tibble::tibble(data_test)

?medisr::prostate_cancer 
View(data_train)

data_train$cancer <- factor(
  data_train$cancer,
  levels = c(0, 1),
  labels = c("no", "yes")
)

data_test$cancer <- factor(
  data_test$cancer,
  levels = c(0, 1),
  labels = c("no", "yes")
)

tmp_data <- data_train %>% select(starts_with("bio"), cancer)


#Use the training data to train two logistic prediction models that diagnoses prostate cancer.
model1 <- glm(cancer ~ .,data=tmp_data,family=binomial)
data_test$risk1 <- predict(model1,type='response', newdata = data_test) # DCA vil have det i data frame

#Use appropriate techniques to avoid overfitting of the first model.
#step_model <- step(model, direction = "both") #variabel udvælgelse- finder model med mindste AIC... both tages i dag. ellers arkæisk eller for store datasæt med back/forwa
#summary(step_model)
#model <- glm(cancer ~ .,data=tmp_data,family=binomial)

forward_selection <- step(model1, direction = "forward") #starter med ingenting. tilføjer det bedste (bedste per? hvilke der er den mest signifikante ændring?). har kun intercept først. prøver at tilføje dem med den største skalar??
summary(forward_selection) # biomarker5+biomarker10 shows up first

#The second model should be train on a smaller set of biomarkers than the first model to reduce overall costs. 
# standardificerede koefficienter... en regression... tager de biomarkører der har den største standardificerede koefficent

# AIC: hvor meget kan denne her variabel predictere
model2 <- glm(cancer ~ biomarker5+biomarker10,data=tmp_data,family=binomial)
model3 <- glm(cancer ~ biomarker5+biomarker6,data=tmp_data,family=binomial)

data_test$risk2 <- predict(model2,type='response', newdata = data_test) # DCA vil have det i data frame
data_test$risk3 <- predict(model3,type='response', newdata = data_test) # DCA vil have det i data frame

# Use the test set to plot the receiver operator characteristics curve and estimate the corresponding c-index for both models. 
library(yardstick)
roc_curve(data_test, cancer, risk1, event_level = "second" ) |>
    autoplot()
roc_auc(data_test, cancer, risk1, event_level = "second" )

roc_curve(data_test, cancer, risk2, event_level = "second" ) |>
    autoplot()
roc_auc(data_test, cancer, risk2, event_level = "second" )

roc_curve(data_test, cancer, risk3, event_level = "second" ) |>
    autoplot()
roc_auc(data_test, cancer, risk3, event_level = "second" )

# Make joint DCA ananlysis

library(dcurves)



#Discuss the range of risk thresholds that may be relevant in a setting where the predictions are used to make patient-level decisions on proceeding with further diagnosis using biopsy.
# man skal have mere netbenefit end treat all


#Use the test set to conduct decision curve analysis on both models.
dca(cancer ~ risk1+risk2,
    data=data_test,
    label = list(
      risk1 = "Prediction Model 1 (all biomarkers)",
      risk2 = "Prediction Model 2 (biomarker 5+10)"
    ))

# for patientens perspektiv vil vi gerne have en tærskel på 0
# In prostate cancer biopsy decisions, relevant risk thresholds typically span ~5–20% predicted probability of cancer. Below ~5%, biopsy harm (infection, bleeding, overdiagnosis) usually outweighs benefit; above ~20%, biopsy is generally warranted. The 5–20% band is the decision-relevant zone where the model adds value, and DCA should be evaluated across this range (and sometimes up to 40%) to reflect varying patient/clinician tolerance for false positives vs. false negatives.

#the 5–20% range is a commonly used, clinically relevant zone for decision-curve analysis (DCA)
# A recent prostate-cancer biomarker study explicitly evaluated thresholds from 5% to 20%, describing below 5% as generally favoring foregoing biopsy and above 20% as generally justifying biopsy
# Evaluating DCA up to 40% is sensible—especially for csPCa—because some patients and clinicians are more biopsy-averse and may require greater certainty before accepting biopsy
