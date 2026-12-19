# Loading packages and dataset
library(readxl)
library(haven)
library(styler)
library(tidyverse)
library(knitr)
library(kableExtra)
library(tidyr)
library(janitor)
library(gtools)
library(ggridges)
library(ggfortify)
library(tableone)
library(pollster)
library(naniar)
library(survey)
library(survival)
library(biostat3)
library(Epi)
library(lubridate)
library(mice)
library(mitools)
library(VIM)
library(mitml)

options(scipen=999) 
tinytex::install_tinytex()
# Loading FinSote dataset
finsote2018 <- read_sas("~/mnt/groups4/Tobrisk_FinSote/Data and code/FinSote2018/data_f181.sas7bdat")
finsote2019 <- read_sas("~/mnt/groups4/Tobrisk_FinSote/Data and code/FinSote2019/data_f191.sas7bdat")
finsote2020 <- read_sas("~/mnt/groups4/Tobrisk_FinSote/Data and code/FinSote2020/data_f201.sas7bdat")
finsote2020_dates <- read_excel("~/mnt/groups4/Tobrisk_FinSote/Data and code/FinSote2020/F201_response_dates.xlsx")
finsote2020covid <- read_sas("~/mnt/groups4/Tobrisk_FinSote/Data and code/FinSote2020_covid/data_f201_koronamoduuli.sas7bdat")
ttr <- read_excel("~/mnt/groups4/Tobrisk_FinSote/Data and code/TTR/ttr_covid_f201_f191_f181.xlsx") ##linked until May 31
ttr2 <- read_excel("~/mnt/groups4/Tobrisk_FinSote/Data and code/TTR/ttr_covid_f201_f191_f181_23_08_2021.xlsx") ##linked until August 23
finsote2020_vaccination <- read_sas("~/mnt/groups4/Tobrisk_FinSote/Data and code/data_f201_vaccination.sas7bdat")

# FINSOTE 2018 and 2020
# Creating data id FinSote 2018 and subset with key variables
finsote2018_brief <- finsote2018 %>%
  dplyr::select(ID, GUMM85ID, consent_reg, maritalstatus, educ_years, IKA2, 
                involvement_attend_j, smoke_cur_never, smoke_altprod_snus, 
                smoke_altprod_nic_ecig, smoke_altprod_non_nic_ecig, 
                smoke_altprod_nic_substitute, smoke_altprod_recipe, smoke_altprod_other, 
                Sukupuoli, kieliryhma, fs_shp_koodi, fs_shp_nimi_fi, rg_N1, w_analysis1, 
                rg_stratum1, w_expansion1) %>%
  rename(rg_N_suomi = rg_N1) %>%
  rename(w_analysis_suomi = w_analysis1) %>%
  rename(rg_stratum_suomi = rg_stratum1) %>%
  rename(w_expansion_suomi = w_expansion1) %>%
  mutate(dataid = 2018) %>%
  mutate(age_cont = IKA2) %>%
  mutate(educ_tertiles = ntile(educ_years, 3)) %>% 
  filter(consent_reg == 1) ##This excludes participants who didn't agree on the linkage

# Appending datasets with different data types creates problems
finsote2018_brief$Sukupuoli <- as.factor(finsote2018_brief$Sukupuoli)

# Creating data id FinSote 2020 and subset with key variables
finsote2020_brief <- finsote2020 %>%
  dplyr::select(ID, GUMM85ID, maritalstatus, educ_years, IKA2,
                involvement_attend_j, smoke_cur_never, smoke_altprod_snus, 
                smoke_altprod_nic_ecig, smoke_altprod_non_nic_ecig, smoke_altprod_nic_substitute, 
                sukupuoli, kieliryhma, fs_shp_koodi, rg_N_suomi, w_analysis_suomi, 
                rg_stratum_suomi, w_expansion_suomi) %>%
  rename(Sukupuoli = sukupuoli) %>%
  mutate(dataid = 2020) %>%
  mutate(age_cont = IKA2) %>% 
  mutate(educ_tertiles = ntile(educ_years, 3))

# Appending datasets with different data types creates problems
finsote2020_brief$Sukupuoli <- as.factor(finsote2020_brief$Sukupuoli)

# Appending both datasets
finsote1820 <- bind_rows(finsote2018_brief, finsote2020_brief)  #dplyr works much 
#better than smartbind
print(miss_var_summary(finsote1820), n = 30)                                 #now looks good

finsote1820 <- finsote1820 %>%
  mutate(mother_tongue = kieliryhma) %>%
  mutate(sex = Sukupuoli)

# Checking class and levels of key variables
class(finsote1820$smoke_cur_never)  #numeric
class(finsote1820$maritalstatus)    #numeric
class(finsote1820$educ_years)       #numeric. ready for use
class(finsote1820$sex)              #factor
class(finsote1820$mother_tongue)    #numeric

# Tobacco use. Convert to factor, creating levels
## Smoking
finsote1820$smoking_status <- as.factor(finsote1820$smoke_cur_never)
finsote1820$smoking_status <-  recode_factor(finsote1820$smoking_status, 
                                             `1`="daily smoker", 
                                             `2`="occasional", 
                                             `3`="former smoker", 
                                             `4`="never smoker")

## Snus
finsote1820$snus_status <- as.factor(finsote1820$smoke_altprod_snus)
finsote1820$snus_status <-  recode_factor(finsote1820$snus_status, 
                                          `1`="daily user",
                                          `2`="occasional", 
                                          `3`="former user", 
                                          `4`="never user")

## E-cig with nicotine
finsote1820$ecig_nic_status <- as.factor(finsote1820$smoke_altprod_nic_ecig)
finsote1820$ecig_nic_status <-  recode_factor(finsote1820$ecig_nic_status,
                                              `1`="daily user", `2`="occasional",
                                              `3`="former user", `4`="never user")

## E-cig without nicotine
finsote1820$ecig_nonic_status <- as.factor(finsote1820$smoke_altprod_non_nic_ecig)
finsote1820$ecig_nonic_status <-  recode_factor(finsote1820$ecig_nonic_status,
                                                `1`="daily user", `2`="occasional",
                                                `3`="former user", `4`="never user")

## Nicotine replacement therapy 
finsote1820$nrt_status <- as.factor(finsote1820$smoke_altprod_nic_substitute)
finsote1820$nrt_status <-  recode_factor(finsote1820$nrt_status, `1`="daily user",
                                         `2`="occasional", `3`="former user", `4`="never user")

# Confounders
## Marital status. Convert to factor, create categorical levels
finsote1820$maritalstatus_bin <- as.factor(finsote1820$maritalstatus)
finsote1820$maritalstatus_bin <-  recode_factor(finsote1820$maritalstatus_bin,
                                                `1` = "married or cohabiting",
                                                `2` = "married or cohabiting", 
                                                `3` = "separated, single or widowed", 
                                                `4` = "separated, single or widowed",
                                                `5` = "separated, single or widowed")

## Mother tongue
finsote1820$mother_tongue <- as.factor(finsote1820$mother_tongue)
finsote1820$mother_tongue <-  recode_factor(finsote1820$mother_tongue, 
                                            `1`="finnish",
                                            `2`="swedish", 
                                            `3`="other", 
                                            `4`="other")

## Education level
finsote1820$educ_tertiles <- as.factor(finsote1820$educ_tertiles)
finsote1820$educ_tertiles <-  recode_factor(finsote1820$educ_tertiles, 
                                            `1`="low",
                                            `2`="medium", 
                                            `3`="high")



## Sex. Needs no modification. 1==male and 2==female
##Years of education. Needs no modification, continuous variable.

## Social participation
finsote1820$involvement_attend_j <- as.factor(finsote1820$involvement_attend_j)
finsote1820$involvement_attend_j <- recode_factor(finsote1820$involvement_attend_j,
                                                  `1`="no participation", 
                                                  `2`="active",
                                                  `3`="occasional")

# Convert complex survey variables
finsote1820$rg_N_suomi <- as.numeric(finsote1820$rg_N_suomi)
finsote1820$rg_stratum_suomi <- as.numeric(finsote1820$rg_stratum_suomi)
finsote1820$w_analysis_suomi <- as.numeric(finsote1820$w_analysis_suomi)
finsote1820$w_expansion_suomi <- as.numeric(finsote1820$w_expansion_suomi)
miss_var_summary(finsote2020_brief)

# Check variable types
class(finsote1820$maritalstatus_bin) #factor
class(finsote1820$sex) #factor  
class(finsote1820$rg_N_suomi) #numeric

# Dataset combining FinSote 2018 and 2020 ready

# Solving data type incompatibilities before appending
finsote1820$involvement_attend_j <- as.factor(finsote1820$involvement_attend_j)
finsote1820$educ_tertiles <- as.factor(finsote1820$educ_tertiles)

# Creating final baseline dataset
miss_var_summary(finsote1820) %>% 
  print(n = 33)

# Communicable Disease Registry
## Merging
finsote <- left_join(finsote1820, ttr2, by="GUMM85ID")

## Creating variable date
finsote <- finsote %>% 
  mutate(start_date = as.Date("2020-02-01"))

# ## Creates event variable
# finsote$Mikrobi
# finsote <- finsote %>%
#   mutate(event_confirmed = 0) %>%
#   mutate(event_confirmed = replace(event_confirmed, Mikrobi == "2439-98 Coronavirus", 1)) %>%
#   mutate(event_confirmed = replace(event_confirmed, Mikrobi == "NA", 1))

# vaccination data cleaning is in another file.
# vaccine2 data - change vaccine_date and arrange by id and vaccine_date
vaccine2 <- vaccine_final %>% 
  mutate(vaccine_date = ymd(vaccine_date)) %>% 
  arrange(gumm85id, vaccine_date) 
# Change gumm85id to upper case
names(vaccine2)[names(vaccine2) == "gumm85id"] <- "GUMM85ID"

# Creates a data frame for confirmed cases
confirmed_cases <- data.frame(rokote_valmistenimi = "confirmed", vaccine_date = ttr2$tilastointipvm, GUMM85ID = ttr2$GUMM85ID)
# Combines confirmed_cases with vaccine_date
confirmed_timepoints <- plyr::rbind.fill(confirmed_cases, vaccine2) %>% 
  arrange(GUMM85ID, vaccine_date) %>% 
  group_by(GUMM85ID) %>%  
  filter(any(rokote_valmistenimi == "confirmed") && all(!is.na(vaccine_date))) %>% 
  mutate(count = n()) %>% 
  subset(vaccine_date > as.Date("2020-02-01")) %>%   # Pandemic starts 
  subset(count > 1) %>%   # Find out those both infected and vaccinated
  summarise(
    case_before1stdose_2 = case_when(count > 2 & first(rokote_valmistenimi) == "confirmed" ~ 1,
                                   TRUE ~ 0),
    case_inbetween = case_when(count > 2 & (nth(rokote_valmistenimi, 2) == "confirmed") ~ 1,
                               TRUE ~ 0),
    case_before1stdose_1 = case_when(count > 1 & first(rokote_valmistenimi) == "confirmed" ~ 1,
                                     TRUE ~ 0)) %>% 
  distinct()

# In total, 146 infected people, have vaccinated, the result of the sample (440-146=294), 
#   they are infected, but no vaccination history in the registry
nrow(confirmed_timepoints)  
# 37 infected, before 1st dose, if they have at least 2 doses vaccine
table(confirmed_timepoints$case_before1stdose_2) 
# 3 infected in between 1st & 2nd dose, if they have at least 2 doses vaccine
table(confirmed_timepoints$case_inbetween)
# 101 infected before 1st, if they have at least 1 vaccine
table(confirmed_timepoints$case_before1stdose_1) 
# There is no more cases left, like 45 infected people, have at least 2 doses
#   and 146 left at least 1 doses

# Merge confirmed_timepoints with finsote data
finsote <- left_join(finsote, confirmed_timepoints, by = "GUMM85ID") 

# Have 1 dose
dose1 <- vaccine2 %>% 
  group_by(GUMM85ID) %>% 
  mutate(count = n(),
         diff = difftime(vaccine_date, first(vaccine_date), units = "days"),
         diff_days = as.numeric(diff, units = "days"), 
         dose_nro = row_number(),
         count = n(), 
         vaccine1 = case_when(count >= 1 ~ 1,
                              TRUE ~ 0)) 

# Get those have at least 2 doses
dose2 <- vaccine2 %>% 
  group_by(GUMM85ID) %>% 
  mutate(count = n(),
         diff = difftime(vaccine_date, first(vaccine_date), units = "days"),
         diff_days = as.numeric(diff, units = "days"), 
         dose_nro = row_number(),
         count = n(), 
         vaccine2 = case_when(count >= 2 ~ 1,
                              TRUE ~ 0)) 
# Have 3 doses
dose3 <- vaccine2 %>% 
  group_by(GUMM85ID) %>% 
  mutate(count = n(),
         diff = difftime(vaccine_date, first(vaccine_date), units = "days"),
         diff_days = as.numeric(diff, units = "days"), 
         dose_nro = row_number(),
         count = n(), 
         vaccine3 = case_when(count >= 3 ~ 1,
                              TRUE ~ 0)) 
# 1: 8374, 2: 33906, 3: 306, 4: 32, 5:25, 6:6
table(dose2$count)
# Check if the one has 6 doses, reasonable
dose2 %>% 
  subset(count == 6)
# Basically, it makes sense, he/she has 2nd dose (comirnaty) 31 days after 1st (spikevax), 3rd - 56 days (comirnaty), 4th - 79 days (vaxzevria)
#   5th - 84 days (spikevax), 6th - 107 days (comirnaty)

# Check if those have 5 doses make sense
dose2 %>% 
  subset(count == 5) %>% 
  print(n = 25)
# Some have their 2nd dose, few days after 1st, but it is another vaccine brand
# One have his/her 2nd dose 4 days after the 1st, and it is the same brand.

# Check when have 4 doses
dose2 %>% 
  subset(count == 4) %>% 
  print(n = 32)
# Look good as most have their 2nd dose, like after about 1 month

# Get the average days 1st - 2nd
interval1n2 <- dose2 %>% 
  group_by(GUMM85ID) %>% 
  subset(dose_nro == 2) %>% 
  ungroup() %>% 
  summarise(mean_days = mean(diff_days, na.rm = T))
interval1n2

interval2n3 <- dose2 %>% 
  group_by(GUMM85ID) %>% 
  subset(count >= 3) %>% 
  summarise(int_days = difftime(nth(vaccine_date, 3), nth(vaccine_date, 2), units = "days"),
            int_days = as.numeric(int_days)) %>% 
  distinct() %>% 
  ungroup() %>% 
  summarise(mean_days = mean(int_days, na.rm = T))
interval2n3

# vaccine2 is those have at least 2 doses, but need to remove duplicated cases
dose1.vac <- dose1 %>% 
  summarise(event_1dose = vaccine1) %>% 
  distinct()
# In total 25411 have at least 1 vaccine
table(dose1.vac$event_1dose)

dose2.vac <- dose2 %>% 
  summarise(event_2doses = vaccine2) %>% 
  distinct()
# 17037 have at least 2 vaccines
table(dose2.vac$event_2doses)

dose3.vac <- dose3 %>% 
  summarise(event_3doses = vaccine3) %>% 
  distinct()
# only 84 have at least 3 vaccines
table(dose3.vac$event_3doses)

# Combine event_1dose, event_2doses & event_3doses
dose_list <- list(dose1.vac, dose2.vac, dose3.vac)
dose <- Reduce(function(x, y) merge(x, y, all=TRUE), dose_list, accumulate=FALSE)

# Combine finsote data with dose2
#  and if event_2dose is missing in the register, 
#  then it should 0, which means they have not taken at least 2 doses of vaccine
finsote_dose <- left_join(finsote, dose, by = "GUMM85ID") %>% 
  replace_na(list(event_2doses = 0, 
                  case_before1stdose_1 = 0,
                  case_before1stdose_2 = 0,
                  case_inbetween = 0,
                  event_1dose = 0,
                  event_3doses = 0))
# event_2doses defined!
# table(finsote_dose$event_1dose)

# Now start analyzing
# Exploring missing data 
# There are 42935 participants
finsote_missing <- finsote_dose %>% 
  dplyr::select(dataid, rg_N_suomi, w_analysis_suomi, rg_stratum_suomi, fs_shp_koodi, 
                case_before1stdose_1, case_before1stdose_2, case_inbetween, event_1dose, event_3doses, event_2doses, age_cont, sex, 
                smoking_status, educ_tertiles, maritalstatus_bin, mother_tongue, 
                involvement_attend_j) 
finsote_missing %>%
  group_by(dataid) %>%
  miss_var_summary() %>% 
  print(n = 28)
# a small proportion of participants have missingness, like 8.4%
# educ_years, bmi, smoking_status, involvement_attend_j & maritalstatus_bin

prop_complete(finsote_missing)
pct_complete(finsote_missing)
pct_miss(finsote_missing)
pct_complete_case(finsote_missing)
pct_miss_case(finsote_missing)
miss_case_table(finsote_missing)

# Exploratory data analysis
# Exploratory cross tabs
## Exposures
table(finsote$smoking_status, finsote$dataid, exclude = NULL)
table(finsote$snus_status, finsote$dataid) #prevalence of snus use is (as we knew) low

## Confounders
table(finsote$age_cont, finsote$dataid)
table(finsote$sex, finsote$dataid)
table(finsote$maritalstatus_bin, finsote$dataid)
table(finsote$educ_tertiles, finsote$dataid) #??? the amount of educ_tertils is the same at each year
table(finsote$mother_tongue, finsote$dataid) 
table(finsote$involvement_attend_j, finsote$dataid)

## Mediators
table(finsote$case_before1stdose_1, finsote$dataid)
table(finsote$case_before1stdose_2, finsote$dataid)
table(finsote$case_inbetween, finsote$dataid)

#Ridgeplots for continuous variables
## Age
finsote$dataid <- as.factor(finsote$dataid) #this graphs require a factor variable
ggplot(finsote, aes(x =age_cont, y = dataid, fill = dataid)) +
  geom_density_ridges(scale = 2, rel_min_height = 0.01) +
  labs(title = 'Age')
ggsave(file="age.png", units="cm", width=25, height=15, dpi=600) #looks good

# Testing the need for splines - Age
# ??? Testing is not on imputed data, shall we ran the test based also on imputed data, 
#   or it is fine, to run it just in the main analysis?
des <- svydesign(id = ~1, 
                 fpc = ~rg_N_suomi, 
                 weights = ~w_analysis_suomi, 
                 strata =~rg_stratum_suomi, 
                 data = finsote_dose)

# Age
## Age as a linear function
poisson_agelinear <- svyglm(event_2doses ~ factor(sex) + age_cont, 
                            design = des, 
                            family = quasipoisson())
summary(poisson_agelinear)

## Age as a penalised smoothing spline
poisson_agespline <- svyglm(event_2doses ~ factor(sex) + pspline(age_cont), 
                            design = des,
                            family = quasipoisson())
summary(poisson_agespline)

## Compares coefficients
round(ci.exp(poisson_agelinear), 4)
round(ci.exp(poisson_agespline), 4)

## Likelihood ratio test
anova(poisson_agelinear, poisson_agespline, method = "Wald") #p=< 2.22e-16, better fit as a spline

# 
finsotecc <- finsote_dose %>% 
  dplyr::select(rg_N_suomi, w_analysis_suomi, rg_stratum_suomi, dataid, fs_shp_koodi,
                case_before1stdose_1, case_before1stdose_2, case_inbetween, event_1dose, event_2doses, event_3doses, age_cont, sex, smoking_status, snus_status,
                ecig_nic_status, ecig_nonic_status, nrt_status, educ_tertiles, maritalstatus_bin, mother_tongue, involvement_attend_j) %>%
  filter(complete.cases(rg_N_suomi, w_analysis_suomi, rg_stratum_suomi, fs_shp_koodi, case_before1stdose_1, case_before1stdose_2, case_inbetween, event_1dose,                                                   event_2doses, event_3doses, age_cont, sex, educ_tertiles, maritalstatus_bin, mother_tongue, 
                        involvement_attend_j)) # n = 40413
miss_var_summary(finsotecc) %>% print(n = 22)

# Combines daily and occasional users
table(finsotecc$snus_status, useNA = "ifany")
finsotecc$snus_status <- recode_factor(finsotecc$snus_status, "daily user" = "current user")
finsotecc$snus_status <- recode_factor(finsotecc$snus_status, "occasional" = "current user")

finsotecc$ecig_nic_status <- recode_factor(finsotecc$ecig_nic_status,
                                           "daily user" = "current user")
finsotecc$ecig_nic_status <- recode_factor(finsotecc$ecig_nic_status,
                                           "occasional" = "current user")
finsotecc$ecig_nonic_status <- recode_factor(finsotecc$ecig_nonic_status,
                                             "daily user" = "current user")
finsotecc$ecig_nonic_status <- recode_factor(finsotecc$ecig_nonic_status,
                                             "occasional" = "current user")
finsotecc$nrt_status <- recode_factor(finsotecc$nrt_status, "daily user" = "current user")
finsotecc$nrt_status <- recode_factor(finsotecc$nrt_status, "occasional" = "current user")

# Reference levels
finsotecc <- within(finsotecc, smoking_status <- relevel(smoking_status, ref = 'never smoker'))
finsotecc <- within(finsotecc, snus_status <- relevel(snus_status, ref = 'never user'))
finsotecc <- within(finsotecc, ecig_nic_status <- relevel(ecig_nic_status, ref = 'never user'))
finsotecc <- within(finsotecc, ecig_nonic_status <- relevel(ecig_nonic_status, ref = 'never user'))
finsotecc <- within(finsotecc, nrt_status <- relevel(nrt_status, ref = 'never user'))

# 
finsotecc$fs_shp_koodi <- as.factor(finsotecc$fs_shp_koodi)
# finsotecc$event_before1stdose <- as.factor(finsotecc$event_before1stdose)
# finsotecc$event_before2nddose <- as.factor(finsotecc$event_before2nddose)
# finsotecc$event_inbetween <- as.factor(finsotecc$event_inbetween)

# Multiple imputation
# mice use Polynomial Regression for multilevel variable
# Setting up survey design (weights, strata and FPC)
finsotecc_imp <- mice(finsotecc, m = 20, seed = 99, printFlag = F,
                      formulas = list(
                        smoking_status ~ dataid + fs_shp_koodi + age_cont + sex + snus_status + ecig_nic_status + ecig_nonic_status + nrt_status + educ_tertiles +
                          maritalstatus_bin + mother_tongue + involvement_attend_j,
                        snus_status ~ dataid + fs_shp_koodi + age_cont + sex + smoking_status + ecig_nic_status + ecig_nonic_status + nrt_status + educ_tertiles +
                          maritalstatus_bin + mother_tongue + involvement_attend_j,
                        ecig_nic_status ~ dataid + fs_shp_koodi + age_cont + sex + snus_status + smoking_status + ecig_nonic_status + nrt_status + educ_tertiles +
                          maritalstatus_bin + mother_tongue + involvement_attend_j,
                        ecig_nonic_status ~ dataid + fs_shp_koodi + age_cont + sex + snus_status + ecig_nic_status + smoking_status + nrt_status + educ_tertiles +
                          maritalstatus_bin + mother_tongue + involvement_attend_j,
                        nrt_status ~ dataid + fs_shp_koodi + age_cont + sex + snus_status + ecig_nic_status + ecig_nonic_status + smoking_status + educ_tertiles +
                          maritalstatus_bin + mother_tongue + involvement_attend_j
                      )) 

plot(finsotecc_imp)
 
# Check imputation convergence 
#  5 imputations seem not enough, more are needed but take longer time, 
#  we can try to increase imputations, when everything settled.
plot(finsotecc_imp)
# missing values visualization
matrixplot(finsotecc)
aggr(finsotecc, prop = FALSE, numbers = TRUE)
# Make it a survey.design object
imp_list <- imputationList(lapply(1:finsotecc_imp$m, function(n) mice::complete(finsotecc_imp, action = n)))
des_final <- svydesign(id = ~1, 
                       fpc = ~rg_N_suomi, 
                       weights = ~w_analysis_suomi, 
                       strata = ~rg_stratum_suomi, 
                       data = imp_list)
predmatrix <- finsotecc_imp$predictorMatrix
predmatrix[, 1:2] <- 0
predmatrix[, 4] <- 1
predmatrix[4, 4] <- 0

# Table 1
table(finsotecc$event_3doses, finsotecc$smoking_status)
table(finsotecc$smoking_status)

listVars <- c("case_before1stdose_1", "case_before1stdose_2", "case_inbetween","event_1dose", "event_2doses", "event_3doses", "sex", "age_cont", "maritalstatus_bin", "educ_tertiles",
              "mother_tongue", "involvement_attend_j")
catVars <- c("case_inbetween", "case_before1stdose_1", "case_before1stdose_2", "event_1dose", "event_2doses", "event_3doses", "sex", "maritalstatus_bin", "mother_tongue", "educ_tertiles")
table1 <- svyCreateTableOne(listVars, strata=c("smoking_status", "dataid"), factor=catVars,
                            test=FALSE, data=des_final$designs[[1]])
tab1 <- print(table1, printToggle=FALSE, nospaces=TRUE, format="p", contDigits=1)
kable(tab1, format.args=list(digits=1, nsmall=1, format))

table(finsotecc$smoking_status)

# Table S2 for snus
table(finsotecc$event_2doses, finsotecc$snus_status)
table(finsotecc$snus_status)

listVars <- c("sex", "age_cont", "maritalstatus_bin", "educ_years", "mother_tongue",
              "involvement_attend_j", "bmi")
catVars <- c("sex", "maritalstatus_bin", "mother_tongue")
table1 <- svyCreateTableOne(listVars, strata=c("snus_status", "dataid"), factor=catVars, 
                            test=FALSE, data=des_final$designs[[1]])
tab1 <- print(table1, printToggle=FALSE, nospaces=TRUE, format="p", contDigits=1)
kable(tab1, format.args=list(digits=4, nsmall=2, format))


##### Smoking status - 2 doses #####
table(finsotecc$smoking_status, useNA = "ifany")
table(finsotecc$smoking_status, finsotecc$event_2doses, useNA = "ifany")

## Crude model
m1_poisson <- with(des_final, svyglm(event_2doses ~ factor(smoking_status), 
                                     family = quasipoisson()))
summary(MIcombine(m1_poisson))

## Adjusted for age and sex
m2_poisson <- with(des_final, svyglm(event_2doses ~ factor(smoking_status) + factor(sex) + pspline(age_cont), 
                                     family = quasipoisson()))
summary(MIcombine(m2_poisson))

## Adjusted for confounders
m3_poisson <- with(des_final, svyglm(event_2doses ~ factor(smoking_status) + factor(sex) + pspline(age_cont) + 
                                       factor(educ_tertiles) + factor(maritalstatus_bin) + 
                                       factor(mother_tongue) + factor(involvement_attend_j) + factor(fs_shp_koodi), 
                                     family = quasipoisson()))
summary(MIcombine(m3_poisson))


## Adjusted for COVID-19 cases (C1 (before 1st dose) and C2(between 1st and 2nd dose))
### Adjusted for C1
m4_poisson <- with(des_final, svyglm(event_2doses ~ factor(smoking_status) + factor(sex) + pspline(age_cont) + 
                                       factor(educ_tertiles) + factor(maritalstatus_bin) + 
                                       factor(mother_tongue) + factor(involvement_attend_j) + 
                                       factor(fs_shp_koodi) + factor(case_before1stdose_2), 
                                     family = quasipoisson()))
summary(MIcombine(m4_poisson))

### Adjusted for C2
m5_poisson <- with(des_final, svyglm(event_2doses ~ factor(smoking_status) + factor(sex) + pspline(age_cont) + 
                                       factor(educ_tertiles) + factor(maritalstatus_bin) + 
                                       factor(mother_tongue) + factor(involvement_attend_j) + 
                                       factor(fs_shp_koodi) + factor(case_inbetween), 
                                     family = quasipoisson()))
summary(MIcombine(m5_poisson))

### Adjusted for both
m6_poisson <- with(des_final, svyglm(event_2doses ~ factor(smoking_status) + factor(sex) + pspline(age_cont) + 
                                       factor(educ_tertiles) + factor(maritalstatus_bin) + 
                                       factor(mother_tongue) + factor(involvement_attend_j) + 
                                       factor(fs_shp_koodi) + factor(event_2doses) + factor(case_before1stdose_2), 
                                     family = quasipoisson()))
summary(MIcombine(m5_poisson))


#Obtains main estimates
round(exp(cbind(coef(MIcombine(m1_poisson)), confint(MIcombine(m1_poisson)))), 2)
round(exp(cbind(coef(MIcombine(m2_poisson)), confint(MIcombine(m2_poisson)))), 2)
round(exp(cbind(coef(MIcombine(m3_poisson)), confint(MIcombine(m3_poisson)))), 2)
round(exp(cbind(coef(MIcombine(m4_poisson)), confint(MIcombine(m4_poisson)))), 2)
round(exp(cbind(coef(MIcombine(m5_poisson)), confint(MIcombine(m5_poisson)))), 2)

n1_smok <- nrow(m1_poisson[[1]]$model[1])
n2_smok <- nrow(m2_poisson[[1]]$model[1])
n3_smok <- nrow(m3_poisson[[1]]$model[1])
n4_smok <- nrow(m4_poisson[[1]]$model[1]) # n = 40413


##### Smoking status - 1 dose #####
table(finsotecc$smoking_status, useNA = "ifany")
table(finsotecc$smoking_status, finsotecc$event_1dose, useNA = "ifany")

## Crude model
m1_poisson_1 <- with(des_final, svyglm(event_1dose ~ factor(smoking_status), 
                                       family = quasipoisson()))
summary(MIcombine(m1_poisson_1))

## Adjusted for age and sex
m2_poisson_1 <- with(des_final, svyglm(event_1dose ~ factor(smoking_status) + factor(sex) + pspline(age_cont), 
                                       family = quasipoisson()))
summary(MIcombine(m2_poisson_1))

## Adjusted for confounders
m3_poisson_1 <- with(des_final, svyglm(event_1dose ~ factor(smoking_status) + factor(sex) + pspline(age_cont) + 
                                         factor(educ_tertiles) + factor(maritalstatus_bin) + 
                                         factor(mother_tongue) + factor(involvement_attend_j) + factor(fs_shp_koodi), 
                                       family = quasipoisson()))
summary(MIcombine(m3_poisson_1))


## Adjusted for COVID-19 cases (C1 (before 1st dose) and C2(between 1st and 2nd dose))
### Adjusted for C1
m4_poisson_1 <- with(des_final, svyglm(event_1dose ~ factor(smoking_status) + factor(sex) + pspline(age_cont) + 
                                         factor(educ_tertiles) + factor(maritalstatus_bin) + 
                                         factor(mother_tongue) + factor(involvement_attend_j) + 
                                         factor(fs_shp_koodi) + factor(case_before1stdose_1), 
                                       family = quasipoisson()))
summary(MIcombine(m4_poisson_1))


#Obtains main estimates
round(exp(cbind(coef(MIcombine(m1_poisson_1)), confint(MIcombine(m1_poisson_1)))), 2)
round(exp(cbind(coef(MIcombine(m2_poisson_1)), confint(MIcombine(m2_poisson_1)))), 2)
round(exp(cbind(coef(MIcombine(m3_poisson_1)), confint(MIcombine(m3_poisson_1)))), 2)
round(exp(cbind(coef(MIcombine(m4_poisson_1)), confint(MIcombine(m4_poisson_1)))), 2)

n1_smok <- nrow(m1_poisson_1[[1]]$model[1])
n2_smok <- nrow(m2_poisson_1[[1]]$model[1])
n3_smok <- nrow(m3_poisson_1[[1]]$model[1])
n4_smok <- nrow(m4_poisson_1[[1]]$model[1]) # n = 40413

##### Snus status - 2 doses #####
table(finsotecc$snus_status, useNA = "ifany")
table(finsotecc$snus_status, finsotecc$event_2doses, useNA = "ifany")

## Crude model
m1_poisson_snus <- with(des_final, 
                        svyglm(event_2doses ~ factor(snus_status), 
                               design = des_final, 
                               family = quasipoisson()))
summary(MIcombine(m1_poisson_snus))

## Adjusted for age and sex
m2_poisson_snus <- with(des_final,
                        svyglm(event_2doses ~ factor(snus_status) + factor(sex) + pspline(age_cont), 
                               design = des_final, 
                               family = quasipoisson()))
summary(MIcombine(m2_poisson_snus))

## Adjusted for confounders
m3_poisson_snus <- with(des_final, 
                        svyglm(event_2doses ~ factor(snus_status) + factor(sex) + pspline(age_cont) + 
                                 educ_tertiles + factor(maritalstatus_bin) + 
                                 factor(mother_tongue) + factor(involvement_attend_j) +
                                 factor(fs_shp_koodi), 
                               design = des_final, 
                               family = quasipoisson()))
summary(MIcombine(m3_poisson_snus))

## Adjusted for COVID-19 cases (COVID-19 cases as a mediator)
### Adjusted for C1
m4_poisson_snus <- with(des_final, 
                        svyglm(event_2doses ~ factor(snus_status) + factor(sex) + pspline(age_cont) + 
                                 educ_tertiles + factor(maritalstatus_bin) + 
                                 factor(mother_tongue) + factor(involvement_attend_j) + 
                                 factor(fs_shp_koodi) + factor(case_before1stdose_2), 
                               design = des_final, 
                               family = quasipoisson()))
summary(MIcombine(m4_poisson_snus))

### Adjusted for C2
m5_poisson_snus <- with(des_final, 
                        svyglm(event_2doses ~ factor(snus_status) + factor(sex) + pspline(age_cont) + 
                                 educ_tertiles + factor(maritalstatus_bin) + 
                                 factor(mother_tongue) + factor(involvement_attend_j) + 
                                 factor(fs_shp_koodi) + factor(case_inbetween), 
                               design = des_final, 
                               family = quasipoisson()))
summary(MIcombine(m5_poisson_snus))

### Adjusted for both
m6_poisson_snus <- with(des_final, 
                        svyglm(event_2doses ~ factor(snus_status) + factor(sex) + pspline(age_cont) + 
                                 educ_tertiles + factor(maritalstatus_bin) + 
                                 factor(mother_tongue) + factor(involvement_attend_j) + 
                                 factor(fs_shp_koodi) + factor(event_1dose) + factor(case_inbetween), 
                               design = des_final, 
                               family = quasipoisson()))
summary(MIcombine(m6_poisson_snus))


#Obtains main estimates
round(exp(cbind(coef(MIcombine(m1_poisson_snus)), confint(MIcombine(m1_poisson_snus)))), 2)
round(exp(cbind(coef(MIcombine(m2_poisson_snus)), confint(MIcombine(m2_poisson_snus)))), 2)
round(exp(cbind(coef(MIcombine(m3_poisson_snus)), confint(MIcombine(m3_poisson_snus)))), 2)
round(exp(cbind(coef(MIcombine(m4_poisson_snus)), confint(MIcombine(m4_poisson_snus)))), 2)
round(exp(cbind(coef(MIcombine(m5_poisson_snus)), confint(MIcombine(m5_poisson_snus)))), 2)
round(exp(cbind(coef(MIcombine(m6_poisson_snus)), confint(MIcombine(m6_poisson_snus)))), 2)

# Checking that estimates are on the same sample 
n1_snus <- m1_poisson_snus[[1]]$model[1]
n2_snus <- m2_poisson_snus[[1]]$model[1]
n3_snus <- m3_poisson_snus[[1]]$model[1]
n4_snus <- m4_poisson_snus[[1]]$model[1] # n = 40413, as missing values imputed.

##### Snus status - 1 dose #####
table(finsotecc$snus_status, useNA = "ifany")
table(finsotecc$snus_status, finsotecc$event_1dose, useNA = "ifany")

## Crude model
m1_poisson_snus_1 <- with(des_final, 
                          svyglm(event_1dose ~ factor(snus_status), 
                                 design = des_final, 
                                 family = quasipoisson()))
summary(MIcombine(m1_poisson_snus_1))

## Adjusted for age and sex
m2_poisson_snus_1 <- with(des_final,
                          svyglm(event_1dose ~ factor(snus_status) + factor(sex) + pspline(age_cont), 
                                 design = des_final, 
                                 family = quasipoisson()))
summary(MIcombine(m2_poisson_snus_1))

## Adjusted for confounders
m3_poisson_snus_1 <- with(des_final, 
                          svyglm(event_1dose ~ factor(snus_status) + factor(sex) + pspline(age_cont) + 
                                   educ_tertiles + factor(maritalstatus_bin) + 
                                   factor(mother_tongue) + factor(involvement_attend_j) +
                                   factor(fs_shp_koodi), 
                                 design = des_final, 
                                 family = quasipoisson()))
summary(MIcombine(m3_poisson_snus_1))

## Adjusted for COVID-19 cases (COVID-19 cases as a mediator)
### Adjusted for C1
m4_poisson_snus_1 <- with(des_final, 
                          svyglm(event_1dose ~ factor(snus_status) + factor(sex) + pspline(age_cont) + 
                                   educ_tertiles + factor(maritalstatus_bin) + 
                                   factor(mother_tongue) + factor(involvement_attend_j) + 
                                   factor(fs_shp_koodi) + factor(case_before1stdose_1), 
                                 design = des_final, 
                                 family = quasipoisson()))
summary(MIcombine(m4_poisson_snus_1))


#Obtains main estimates
round(exp(cbind(coef(MIcombine(m1_poisson_snus_1)), confint(MIcombine(m1_poisson_snus_1)))), 2)
round(exp(cbind(coef(MIcombine(m2_poisson_snus_1)), confint(MIcombine(m2_poisson_snus_1)))), 2)
round(exp(cbind(coef(MIcombine(m3_poisson_snus_1)), confint(MIcombine(m3_poisson_snus_1)))), 2)
round(exp(cbind(coef(MIcombine(m4_poisson_snus_1)), confint(MIcombine(m4_poisson_snus_1)))), 2)


# Checking that estimates are on the same sample
n1_snus <- m1_poisson_snus_1[[1]]$model[1]
n2_snus <- m2_poisson_snus_1[[1]]$model[1]
n3_snus <- m3_poisson_snus_1[[1]]$model[1]
n4_snus <- m4_poisson_snus_1[[1]]$model[1] # n = 40413, as missing values imputed.



