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
  dplyr::select(ID, GUMM85ID, consent_reg, maritalstatus, educ_years, IKA2, height_cm,
                weight_kg, involvement_attend_j, smoke_cur_never, smoke_altprod_snus, 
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
  filter(consent_reg == 1) ##This excludes participants who didn't agree on the linkage

# Appending datasets with different data types creates problems
finsote2018_brief$Sukupuoli <- as.factor(finsote2018_brief$Sukupuoli)

# Creating data id FinSote 2020 and subset with key variables
finsote2020_brief <- finsote2020 %>%
  dplyr::select(ID, GUMM85ID, maritalstatus, educ_years, IKA2, height_cm, weight_kg, 
                involvement_attend_j, smoke_cur_never, smoke_altprod_snus, 
                smoke_altprod_nic_ecig, smoke_altprod_non_nic_ecig, smoke_altprod_nic_substitute, 
                sukupuoli, kieliryhma, fs_shp_koodi, rg_N_suomi, w_analysis_suomi, 
                rg_stratum_suomi, w_expansion_suomi) %>%
  rename(Sukupuoli = sukupuoli) %>%
  mutate(dataid = 2020) %>%
  mutate(age_cont = IKA2) 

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
                                             `1`="daily smoker", `2`="occasional", 
                                             `3`="former smoker", `4`="never smoker")

## Snus
finsote1820$snus_status <- as.factor(finsote1820$smoke_altprod_snus)
finsote1820$snus_status <-  recode_factor(finsote1820$snus_status, `1`="daily user",
                                          `2`="occasional", `3`="former user", `4`="never user")

## E-cig with nicotine
finsote1820$ecig_nic_status <- as.factor(finsote1820$smoke_altprod_nic_ecig)
finsote1820$ecig_nic_status <-  recode_factor(finsote1820$ecig_nic_status,
                                              `1`="daily user", `2`="occasional",
                                              `3`="former user", `4`="never user")

## E-cig without nicotine
finsote1820$ecig_nonic_status <- as.factor(finsote1820$smoke_altprod_non_nic_ecig)
finsote1820$ecig_nonic_status <-  recode_factor(finsote1820$ecig_nonic_status,
                                                `1`="daily user", 
                                                `2`="occasional",
                                                `3`="former user", 
                                                `4`="never user")

## Nicotine replacement therapy 
finsote1820$nrt_status <- as.factor(finsote1820$smoke_altprod_nic_substitute)
finsote1820$nrt_status <-  recode_factor(finsote1820$nrt_status, 
                                         `1`="daily user",
                                         `2`="occasional", 
                                         `3`="former user", 
                                         `4`="never user")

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

## Sex. Needs no modification. 1==male and 2==female
##Years of education. Needs no modification, continuous variable.

## Social participation
finsote1820$involvement_attend_j <- as.factor(finsote1820$involvement_attend_j)
finsote1820$involvement_attend_j <- recode_factor(finsote1820$involvement_attend_j,
                                                  `1`="no participation", 
                                                  `2`="active",
                                                  `3`="occasional")

# Potential collider
## BMI
class(finsote1820$height_cm) #with the merge, both variables convert to character
class(finsote1820$weight_kg) #with the merge, both variables convert to character
finsote1820$height_cm <- as.numeric(finsote1820$height_cm)
finsote1820$weight_kg <- as.numeric(finsote1820$weight_kg)
finsote1820 <- finsote1820 %>%
  mutate(bmi = weight_kg/(height_cm*height_cm/10000))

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

# Creating final baseline dataset
miss_var_summary(finsote1820) %>% 
  print(n = 21)#finally looks good

# Communicable Disease Registry
## Merging
finsote <- left_join(finsote1820, ttr2, by="GUMM85ID")

## Creating variable date
finsote <- finsote %>%
  mutate(end_date = tilastointipvm) %>%
  mutate(end_date = as.Date(end_date)) %>%
  mutate(tilastointipvm = as.Date(tilastointipvm))%>%
  mutate(end_date = replace(end_date, is.na(tilastointipvm), "2021-09-23"))

## Excludes extreme outliers BMI (see below). This shows when creating a dataset with complete cases
finsote <- finsote %>%
  mutate(bmi = replace(bmi, height_cm < 137, 1000)) %>%
  mutate(bmi = replace(bmi, height_cm > 218, 1000)) 
finsote$bmi[finsote$bmi == 1000] = NA

summary(finsote$height_cm)
## Creates event variable
finsote$Mikrobi
finsote <- finsote %>%
  mutate(event_confirmed = 0) %>%
  mutate(event_confirmed = replace(event_confirmed, Mikrobi == "2439-98 Coronavirus", 1)) %>%
  mutate(event_confirmed = replace(event_confirmed, Mikrobi == "NA", 1)) 

# vaccination data cleaning is in another file.
# vaccine2 data - change vaccine_date and arrange by id and vaccine_date
vaccine2 <- vaccine %>% 
  mutate(vaccine_date = ymd(vaccine_date)) %>% 
  arrange(gumm85id, vaccine_date) 
# Change gumm85id to upper case
names(vaccine2)[names(vaccine2) == "gumm85id"] <- "GUMM85ID"

# Creates a data frame for confirmed cases
confirmed_cases <- data.frame(rokote_valmistenimi = "confirmed", vaccine_date = ttr2$tilastointipvm, GUMM85ID = ttr2$GUMM85ID)
# Combines confirmed_cases with vaccine_date
confirmed_timepoints <- plyr::rbind.fill(comfiredcases, vaccine2) %>% 
  arrange(GUMM85ID, vaccine_date) %>% 
  group_by(GUMM85ID) %>% 
  filter(any(rokote_valmistenimi == "confirmed") && all(!is.na(vaccine_date))) %>% 
  mutate(count = n()) %>% 
  filter(count >= 2) %>% 
  summarise(vaccine_ord = case_when(first(rokote_valmistenimi) == "confirmed" ~ 1,
                                    last(rokote_valmistenimi) == "confrimed" ~ 3,
                                    TRUE ~ 2)) 
# There is no more cases left, like 45 for those at least 2 doses 
#   and 126 left at least 1 doses.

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
# vaccine2 is those have at least 2 doses, but need to remove duplicated cases
dose2.vec <- dose2 %>% 
  summarise(GUMM85ID = GUMM85ID,
            event_2doses = mean(vaccine2)) %>% 
  distinct()

# Combine finsote data with dose2
#  and if event_2dose is missing in the register, 
#  then it should 0, which means they have not taken at least 2 doses of vaccine
finsote_2D <- left_join(finsote, dose2.vec, by = "GUMM85ID") %>% 
  replace_na(list(event_2doses = 0))
# event_2doses defined!

# Now start analyzing



