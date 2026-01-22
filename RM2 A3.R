library(readr)
assn3_2025_S2 <- read_csv("assn3_2025_S2.csv")

library(ggplot2) #ggplot
library(dplyr) #%>%
library(labelled) #set_variable_labels
library(gtsummary) #tbl_summary
library(forcats) #fct_recode
library(survival) #Surv
library(survminer) #ggsurvplot
library(gtools) #quantcut
library(tidyverse) 
library(flextable) #as_flex_table
library(car) #Boxplot

assn3_2025_S2 %>% generate_dictionary

# turning categorical variables into factors with levels
assn3_2025_S2 <- assn3_2025_S2 %>%
  mutate(sex=factor(sex, levels=1:2, labels = c("Male", "Female")), 
         bmicat=factor(bmicat, levels=1:6, labels = c("Underweight", "Healthy weight", "Overweight", "Obese I", "Obese II", "Obese III")),
         diabetes=factor(diabetes, levels=0:1, labels = c("no", "yes")),
         educ=factor(educ, levels=1:4, labels = c("0-11 years", "High School", "Some College", "College degree")))

# check for missing data
colSums(is.na(assn3_2025_S2))

# graphical analysis of continuous predictors
tbl_summary(assn3_2025_S2,
            by = death,
            statistic = list(all_categorical()~"{n}({p}%)",
                             all_continuous()~"{median} ({p25}, {p75}); {min}, {max}"),
            label = list(
              randid ~ "Patient ID",
              age ~ "Age",
              sex ~ "Gender",
              bmicat ~ "BMI Category",
              diabetes ~ "Diabetes Diagnosis",
              educ ~ "Education",
              timeap ~ "Angina Diagnosis (days)",
              timedth ~ "Time to death or censoring (days)")
            )
  # the subgroups in bmicat are not balanced
  # diabetes very unbalanced and little obsesrvations

assn3_2025_S2 <- assn3_2025_S2 %>%
  mutate(
    bmicat = fct_recode(bmicat,
                        "Obese" = "Obese I",
                        "Obese" = "Obese II",
                        "Obese" = "Obese III"))
  # collapsing bmicat Obese I-III into one subgroup

assn3_2025_S2 <- assn3_2025_S2 %>%
  filter(bmicat != "Underweight") %>%
  mutate(bmicat = fct_drop(bmicat)) 
  ## excluding underweight as too little observations

assn3_2025_S2 %>% 
  select(-randid) %>% 
  select(-death) %>%
  select(-timedth) %>%
  select(-diabetes) %>% 
  tbl_summary(by = NULL,
                            statistic = list(all_categorical()~"{n}({p}%)",
                                             all_continuous()~"{median} ({p25}, {p75}); {min}, {max}"),
                            label = list(
                              age ~ "Age",
                              sex ~ "Gender",
                              bmicat ~ "BMI Category",
                              educ ~ "Education",
                              timeap ~ "Angina Diagnosis (days)"))

# Kaplan-Meier Plots
assn3_2025_S2$y.surv <- Surv(assn3_2025_S2$timedth, assn3_2025_S2$death)


## age
assn3_2025_S2$agecat <- quantcut(assn3_2025_S2$ age, 3) 
table(assn3_2025_S2$agecat)
  # as it is continuous it needs to be turned into a factor with subgroups

survfitage <- survfit(y.surv ~ agecat, data = assn3_2025_S2)
plot1 <- ggsurvplot(survfitage, data = assn3_2025_S2,
                    conf.int = TRUE,
                    xlab = "Time to Death",
                    ylab = "Survival Probability",
                    pval = TRUE,
                    risk.table = TRUE,
                    legend.title = "Age Group",
                    legend.labs = c("33-44", "45-54", "55-68"),
                    ggtheme = theme_minimal())
plot1

## sex
survfitsex <- survfit(y.surv ~ sex, data = assn3_2025_S2)
plot2 <- ggsurvplot(survfitsex, data = assn3_2025_S2,
                    conf.int = TRUE,
                    xlab = "Time to Death",
                    ylab = "Survival Probability",
                    pval = TRUE,
                    risk.table = TRUE,
                    legend.title = "Gender",
                    legend.labs = c("Male", "Female"),
                    ggtheme = theme_minimal())
plot2

## bmi
survfitbmi <- survfit(y.surv ~ bmicat, data = assn3_2025_S2)
plot3 <- ggsurvplot(survfitbmi, data = assn3_2025_S2,
                    conf.int = TRUE,
                    xlab = "Time to Death",
                    ylab = "Survival Probability",
                    pval = TRUE,
                    risk.table = TRUE,
                    legend.title = "BMI Category",
                    legend.labs = c("Healthy Weight", "Overweight", "Obese"),
                    ggtheme = theme_minimal())
plot3

## education
survfitedu <- survfit(y.surv ~ educ, data = assn3_2025_S2)
plot4 <- ggsurvplot(survfitedu, data = assn3_2025_S2,
                    conf.int = TRUE,
                    xlab = "Time to Death",
                    ylab = "Survival Probability",
                    pval = TRUE,
                    risk.table = TRUE,
                    legend.title = "Education",
                    legend.labs = c("0-11 years", "High School", "Some College", "College degree"),
                    ggtheme = theme_minimal())
plot4

## angina
assn3_2025_S2 <- assn3_2025_S2 %>%
  mutate(timeapbin = if_else(timeap == 0 | (timeap == timedth + 1), 0, 1))
  # grouping by diagnosis during study, and not diagnosed during study
table(assn3_2025_S2$timeapbin)

survfitang <- survfit(y.surv ~ timeapbin, data = assn3_2025_S2)
plot5 <- ggsurvplot(survfitang, data = assn3_2025_S2,
                    conf.int = TRUE,
                    xlab = "Time to Death",
                    ylab = "Survival Probability",
                    pval = TRUE,
                    risk.table = TRUE,
                    legend.title = "Time of Angina Diagnosis",
                    legend.labs = c("No Diagnosis", "Diagnosis"),
                    ggtheme = theme_minimal())
plot5

ggarrange(plot1$plot, plot2$plot, plot3$plot, plot4$plot, plot5$plot, NULL,
          ncol = 2, nrow = 3)

# Survival probabilities table
table1 <- tbl_survfit(list(survfitage, survfitbmi, survfitedu, survfitsex, survfitang),
            label = list(agecat = "Age", sex = "Gender", bmicat = "BMI Category", educ = "Education", timeapbin = "Angina Diagnosis"),
            label_header = "1 Year",
            times=365)
table2 <- tbl_survfit(list(survfitage, survfitbmi, survfitedu, survfitsex, survfitang),
                      label = list(agecat = "Age", sex = "Gender", bmicat = "BMI Category", educ = "Education", timeapbin = "Angina Diagnosis"),
                      label_header = "20 Years",
                      times=7300)
table3 <- tbl_survfit(list(survfitage, survfitbmi, survfitedu, survfitsex, survfitang),
                      label = list(agecat = "Age", sex = "Gender", bmicat = "BMI Category", educ = "Education", timeapbin = "Angina Diagnosis"),
                      label_header = "Median Survival",
                      probs = 0.5) %>%
  add_p()
finaltable <- tbl_merge(list(table1, table2, table3)) %>%
  modify_spanning_header(everything() ~ "**Survival**")
finaltable

# Coxph regression
## univariate regression
assn3_2025_S2 %>%
  select(y.surv, age, sex, bmicat, educ, timeap) %>%
  tbl_uvregression(
  method = coxph,
  y = y.surv,
  exponentiate = TRUE,
  add_estimate_to_regerence_rows = TRUE,
  label = list(age ~ "Age", 
               sex ~ "Gender", 
               bmicat ~ "BMI Category", 
               educ ~ "Education",
               timeap ~ "Angina Diagnosis")) %>%
  add_global_p() %>%
  bold_labels() %>%
  as_flex_table()

## Check linearity for continuous variables
ggplot(assn3_2025_S2, aes(x=age)) +
  geom_histogram(binwidth = 1, fill="skyblue", color="black") +
  labs(title = "Histogram of Age",
       x = "Age (years)",
       y = "Frequency")

fit1 <- coxph(y.surv ~ pspline(age, df=4),
              data = assn3_2025_S2)
fit1 #linear term for age is appropriate

## multivariate regressions
fail.times <- unique(assn3_2025_S2$timedth[assn3_2025_S2$death==1])

data.split <- assn3_2025_S2 %>% 
  select(randid, age, sex, bmicat, educ, timeap, timedth, death, y.surv) %>% 
  survSplit(Surv(timedth, death) ~., 
            data = ., 
            cut = fail.times,
            start = "tstart",
            end = "tstop",
            event = "death")
  # split data set

data.split <- data.split %>%
  mutate(
    angdiag = as.integer(
      timeap == 0 |                            
        (tstart >= timeap & timeap < tstop + 1)))
  #create the time-dependent variable

model1 <- coxph(Surv(tstart, tstop, death) ~ age + factor(sex) + factor(bmicat) + factor(educ) + angdiag, data = data.split, ties = "efron")
model1
anova(model1) 
  # remove educ

model2 <- coxph(Surv(tstart, tstop, death) ~ age + factor(sex) + factor(bmicat) + angdiag, data = data.split)
model2
anova(model2)
summary(model2)
  #final model

# Diagnostics
testph <- cox.zph(model2)
par(mfrow = c(2,2))
plot(testph)
  # checks assumption that HR are constant over time - proportional hazards assumption

dfbetares <- residuals(model2, type = "dfbetas")
dfbetares <- data.frame(id=data.split$randid, dfbetares)
names(dfbetares)[2:6] <- c("Age", "Female", "BMI Overweight", "BMO Obese", "Angina Diagnosis")
dfbetares <- dfbetares %>%
  group_by(id) %>%
  summarise(
    across(where(is.numeric), ~ max(abs(.x), na.rm = TRUE)),
    .groups = "drop")
  # make sure there is one observation for each id
dfbetares <- dfbetares %>% 
  pivot_longer(cols = names(dfbetares)[2:6], names_to = "Variable", values_to = "DFBETA")
Boxplot(DFBETA ~ Variable, 
        data = dfbetares,
        id=list(labels=dfbetares$id))

  # look at potential influential observations
assn3_2025_S2 %>%
  filter(randid == 2188049 | randid == 1101060) %>%
  select(randid, death, timedth, age, sex, bmicat, timeap) #both died, ages smaller than range, 1101060 has small timedth and timeap values
assn3_2025_S2 %>% #ages smaller than range, 1101060 has small timedth and timeap values
  select(death, timedth, age, sex, bmicat, timeap) %>%
  tbl_summary(by = death)
with(assn3_2025_S2, table(age, death)) #not unusually young ages for people who died
assn3_2025_S2 %>% #1101060 also not unusually low for timeap and timedth
  select(death, timeap, timedth) %>%
  filter(death == 1) %>%
  summary()

# Estimate survival function of model
## model based estimates
newdata <- data.frame(age=mean(data.split$age, na.rm = TRUE), sex="Female", bmicat="Healthy weight", angdiag=c(0,1))
flextable(newdata)
modelfit <- survfit(model2, newdata = newdata)

plot6 <- ggsurvplot(modelfit, data = newdata,
           xlab = "Time to Death (Days)",
           ylab = "Survival Probability",
           conf.int = FALSE,
           legend.labs = c("No Diagnosis", "Diagnosis"),
           ggtheme = theme_minimal())
  # model based survival curve

model2 %>%
  tbl_regression(exponentiate = TRUE,
                 add_estimate_to_reference_rows = TRUE,
                 tidy_fun = broom.helpers::tidy_parameters,
                 label = list(
                   age ~ "Age",
                   "factor(sex)" ~ "Gender",
                   "factor(bmicat)" ~ "BMI Category",
                   angdiag ~ "Angina Diagnosis"
                 )) %>%
  add_global_p() %>%
  bold_labels() %>%
  as_flex_table()
  # model based estimates

