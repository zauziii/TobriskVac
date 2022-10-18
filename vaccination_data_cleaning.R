# Vaccination data cleaning

# Read in data
finsote2020vaccination <- read_sas("~/mnt/groups4/Tobrisk_FinSote/Data and code/data_f201_vaccination.sas7bdat")
# Notice that when rokote_valmistenimi is missing, there is something in laake_kauppanimi
#   the nurse may mix these two togther.
finsote2020vaccination <- finsote2020vaccination %>% 
  mutate(rokote_valmistenimi = case_when(rokote_valmistenimi == "" ~ laake_kauppanimi,
                                         TRUE ~ rokote_valmistenimi))
# Now split data by laakeaine
laakeaine <- split(finsote2020vaccination, f = finsote2020vaccination$laakeaine)
## J07BX03, and some cases in J07 are COVID vaccination, laakeaine = -2, -1, 0 will check next step
J07BX03 <- laakeaine$J07BX03 %>% 
  mutate(rokote_valmistenimi = tolower(rokote_valmistenimi))
J07 <- laakeaine$J07 %>% 
  subset(rokote_valmistenimi == "Moderna") %>% 
  mutate(rokote_valmistenimi = "spikevax")
## Now check J07BX03 and correct rokote_valmistenimi
table(J07BX03$rokote_valmistenimi)
## It shows that, case moderna and astrazeneca still not will named
J07BX03 <- J07BX03 %>% 
  mutate(rokote_valmistenimi = case_when(grepl(".*astra", rokote_valmistenimi) ~ "vaxzevria",
                                         grepl(".*moderna", rokote_valmistenimi) ~ "spikevax",
                                         grepl(".*pfizer|.*rokot", rokote_valmistenimi) ~ "comirnaty",
                                         TRUE ~ rokote_valmistenimi))
## 0, 128, 130 left in the data
J07BX03 %>% 
  subset(rokote_valmistenimi == "0")
## for those with name = 0, rokote_eranro = G26761A, 3001650, EL1491, 3002186
##  by compare them with other well-named data, finding G26761A, 3001650, 3002186 are moderna, and EL1491 is comirnaty
J07BX03 <- J07BX03 %>% 
  mutate(rokote_valmistenimi = case_when(grepl("3001650|G26761A|3002186", rokote_eranro) ~ "spikevax",
                                         grepl("EL1491", rokote_eranro) ~ "comirnaty",
                                         TRUE ~ rokote_valmistenimi))
## for those name = 128, rokote_eranro = EP2166, ET1831, they are both comirnaty
J07BX03 %>% 
  subset(rokote_valmistenimi == "128")
## name = 130 (1 case), it is vaxzevria
J07BX03 %>% 
  subset(rokote_valmistenimi == "130")

## now change name = 128 and 130 to the correct one
J07BX03 <- J07BX03 %>% 
  mutate(rokote_valmistenimi = case_when(grepl("EP2166|ET1831", rokote_eranro) ~ "comirnaty",
                                         grepl("ABV3025", rokote_eranro) ~ "vaxzevria",
                                         TRUE ~ rokote_valmistenimi))
## data J07BX03, J07 all corrected!

# Now comes to laakeaine = -1, there are 7 cases intotal, and 4 of them are moderna
Minus1 <- laakeaine$`-1` %>% 
  subset(rokote_valmistenimi == "Covid-19 vaccine moderna") %>% 
  mutate(rokote_valmistenimi = "spikevax")

# laakeaine = 0, as names in J07BX03 is totally right, if eranro in J07BX03, then it should be right
Zero0 <- laakeaine$`0` %>% 
  subset(toupper(rokote_eranro) %in% unique(toupper(J07BX03$rokote_eranro))) %>% 
  mutate(rokote_valmistenimi = tolower(rokote_valmistenimi))
Zero0 <- Zero0 %>% 
  mutate(rokote_valmistenimi = case_when(grepl(".*com|.*bnt162|.*bio|.*naty", rokote_valmistenimi) ~ "comirnaty",
                                         grepl(".*astra|vaxevria", rokote_valmistenimi) ~ "vaxzevria",
                                         grepl(".*mode", rokote_valmistenimi) ~ "spikevax",
                                         TRUE ~ rokote_valmistenimi))
## Now need to correct special cases
Zero0 %>% 
  subset(!rokote_valmistenimi %in% c("comirnaty", "vaxzevria", "spikevax")) %>% 
  summarise(rokote_eranro = unique(rokote_eranro)) %>% 
  print(n = 50)
### EP2163, FA4598, ET1831, EY3014, EJ6790, FE2296, ET6956, EY7015, FC2336, EL0725 - comirnaty
### ABV3025, ABW1277, ABW0891, ABV5811, ABV3374, ABV4678, ABV6096, ABV1277, vaxzevria
### 3000489, 300042698, G26761A, 3001413, 300042722, 3001940, 3001946, 3004498, 3001650, 3002186 spikevax
Zero0 <- Zero0 %>% 
  mutate(rokote_valmistenimi = case_when(grepl("EP2163|FA4598|ET1831|EY3014|EJ6790|FE2296|ET6956|EY7015|FC2336|EL0725", rokote_eranro) ~ "comirnaty",
                                         grepl("ABV3025|ABW1277|ABW0891|ABV5811|ABV3374|ABV4678|ABV6096|ABV1277", rokote_eranro) ~ "vaxzevria",
                                         grepl("3000489|300042698|G26761A|3001413|300042722|3001940|3001946|3004498|3001650|3002186", rokote_eranro) ~ "spikevax",
                                         TRUE ~ rokote_valmistenimi))
### Now we have more eranro, still need to check if we have something missing in zero
Zero1 <- laakeaine$`0` %>% 
  subset(!toupper(rokote_eranro) %in% unique(toupper(J07BX03$rokote_eranro))) %>% 
  mutate(rokote_valmistenimi = tolower(rokote_valmistenimi)) %>% 
  mutate(rokote_valmistenimi = case_when(grepl(".*astra", rokote_valmistenimi) ~ "vaxzevria",
                                         grepl(".*comi|.*naty", rokote_valmistenimi) ~ "comirnaty",
                                         grepl(".*moder", rokote_valmistenimi) ~ "spikevax",
                                         TRUE ~ rokote_valmistenimi)) %>% 
  subset(rokote_valmistenimi %in% c("vaxzevria", "comirnaty", "spikevax"))
### Find 103 cases, in laakeaine$`0`, there are 103+7587 cases in total
Zero <- bind_rows(Zero0, Zero1)

# Now come to last part laakeaine = -2,
Minus2_1 <- laakeaine$`-2` %>%
  subset(toupper(rokote_eranro) %in% unique(toupper(c(J07BX03$rokote_eranro, Zero0$rokote_eranro, Zero1$rokote_eranro)))) %>% 
  mutate(rokote_valmistenimi = tolower(rokote_valmistenimi))
Minus2_1 <- Minus2_1 %>% 
  mutate(rokote_valmistenimi = case_when(grepl(".*com|.*bnt162|.*bio|.*naty|.*pfizer|coernity|.*corm", rokote_valmistenimi) ~ "comirnaty",
                                         grepl(".*astr|vaxevria|covid-19 vaccine as|covid-19 vaccine ast|covid-19 vaccine az|.*aztra", rokote_valmistenimi) ~ "vaxzevria",
                                         grepl(".*mode|.*derna|monerda", rokote_valmistenimi) ~ "spikevax",
                                         TRUE ~ rokote_valmistenimi)) 
Minus2_1 %>% 
  subset(!rokote_valmistenimi %in% c("comirnaty", "vaxzevria", "spikevax")) %>% 
  summarise(rokote_eranro = unique(rokote_eranro)) %>% 
  print(n = 50)
### EJ6134, EL1491, EJ6797, FE 3065, FC0681, FC3558, ET1831, EL0725, EJ6790, EP2166 comirnaty
### ABV4678, ABW1277, ABV5811, ABV3374, ABV6096, ABW2953, ABV1277, abv6096, ABV5297  vaxzevria
### 3000489, 300042698, G26761A, 214003, 3001413 spikevax
Minus2_1 <- Minus2_1 %>% 
  mutate(rokote_valmistenimi = case_when(grepl("EJ6134|EL1491|EJ6797|FE 3065|FC0681|FC3558|ET1831|EL0725|EJ6790|EP2166", rokote_eranro) ~ "comirnaty",
                                         grepl("ABV4678|ABW1277|ABV5811|ABV3374|ABV6096|ABW2953|ABV1277|abv6096|ABV5297", rokote_eranro) ~ "vaxzevria",
                                         grepl("3000489|300042698|G26761A|214003|3001413", rokote_eranro) ~ "spikevax",
                                         TRUE ~ rokote_valmistenimi))
table(Minus2_1$rokote_valmistenimi)
### See what is left in Minus2_1
Minus2_1 %>% 
  subset(!rokote_valmistenimi %in% c("comirnaty", "vaxzevria", "spikevax"))
### There is nothing related to COVID-19 vacination!
Minus2_1 <- Minus2_1 %>% 
  subset(rokote_valmistenimi %in% c("comirnaty", "vaxzevria", "spikevax"))

### need to check the rest of -2, to ensure nothing is missing
Minus2_2 <- laakeaine$`-2` %>%
  subset(!toupper(rokote_eranro) %in% unique(toupper(c(J07BX03$rokote_eranro, Zero0$rokote_eranro, Zero1$rokote_eranro)))) %>% 
  mutate(rokote_valmistenimi = tolower(rokote_valmistenimi))
table(Minus2_2$rokote_valmistenimi)
Minus2_2 <- Minus2_2 %>%
  mutate(rokote_valmistenimi = case_when(grepl(".*astra", rokote_valmistenimi) ~ "vaxzevria",
                                         grepl(".*comi|.*naty", rokote_valmistenimi) ~ "comirnaty",
                                         grepl(".*moder", rokote_valmistenimi) ~ "spikevax",
                                         TRUE ~ rokote_valmistenimi)) %>% 
  subset(rokote_valmistenimi %in% c("vaxzevria", "comirnaty", "spikevax"))
  
Minus2 <- bind_rows(Minus2_1, Minus2_2)
  
# Combine J07BX03, J07, Zero, Minus1 & Minus2
#   and remove duplicates
vaccine <- bind_rows(J07BX03, J07, Zero, Minus1, Minus2) %>% 
  distinct() %>% 
  mutate(vaccine_date = ymd(vaccine_date)) %>% 
  arrange(gumm85id, vaccine_date) %>%
  group_by(gumm85id) %>%
  mutate(diff = difftime(vaccine_date, first(vaccine_date), units = "days"),
         diff_days = as.numeric(diff, units = "days"), 
         dose_nro = row_number(),
         count = n(), 
         vaccine2 = case_when(count >= 2 ~ 1,
                              TRUE ~ 0),
         rokote_eranro = toupper(rokote_eranro),
         rokote_eranro = str_replace_all(rokote_eranro," ","")) %>% 
  subset(count >= 4)
## Looking into those with count >= 4, finding that, there are still some duplicate cases
##  first, remove duplicates by gumm85id & date; then by gumm85id & eranro
vaccine <- vaccine[!duplicated(vaccine[ , c("vaccine_date", "gumm85id")]), ]
vaccine <- vaccine[!duplicated(vaccine[ , c("rokote_eranro", "gumm85id")]), ]

# But we don't need these counts, does_nro at the moment, so
vaccine <- bind_rows(J07BX03, J07, Zero, Minus1, Minus2) %>% 
  mutate(vaccine_date = ymd(vaccine_date)) %>% 
  arrange(gumm85id, vaccine_date) %>%
  group_by(gumm85id) %>%
  mutate(rokote_eranro = toupper(rokote_eranro),
         rokote_eranro = str_replace_all(rokote_eranro," ","")) %>% 
  distinct() # remove spacing & to upper case
vaccine <- vaccine[!duplicated(vaccine[ , c("vaccine_date", "gumm85id")]), ]
vaccine <- vaccine[!duplicated(vaccine[ , c("rokote_eranro", "gumm85id")]), ]

# We have all what we want now!
table(vaccine$rokote_valmistenimi)
# comirnaty: 33890, janssen:1, spikevax: 4594, vaxzevria: 4068

# Find those have missing in vaccine_date
vaccine_datena <- vaccine %>% 
  subset(is.na(vaccine_date))
# Split by batch number
split_datena <- split(vaccine_datena, f = vaccine_datena$rokote_eranro)

# Get minimum date - some have the minimum date and some don't
batch_list <- data.frame(rokote_eranro = paste(".*", names(split_datena), sep = ""))
datena <- date_min <- data.frame()
for (i in 1:118) {
  datena <- vaccine %>% 
    subset(grepl(batch_list[i, ], rokote_eranro)) %>% 
    ungroup() %>% 
    summarise(date_min = if(all(is.na(vaccine_date))) NA else min(vaccine_date, na.rm = TRUE))
  date_min <- rbind(date_min, datena)
}
# Combine date_min with batch number
date_min <- cbind(data.frame(rokote_eranro = names(split_datena)), date_min)

# Check if there are typo in the batch number - for those couldn't find the minimum date
# Code used to find out the minimum date of the batch number
# First find out how many cases are the same, if there is only one, try to searching by number.
#  For example, LC0681, if searching by LC0681, it is the only case, but if by 0681, there are more cases,
#  and it seems that it is a typo.
vaccine %>% 
  subset(grepl(".*FF6680", rokote_eranro)) 
vaccine %>% 
  subset(grepl(".*ABX3507", rokote_eranro)) %>% 
  ungroup() %>% 
  summarise(min = min(vaccine_date, na.rm = T))
# List of batches and correct form 
# 1831ET - ET1831 - 2021-03-02, 
# 302338 - 3002338 - 2021-05-19
# 2144003 - NA, or 214003 - 2021-06-28
# ABC6096 could be ABV6096 - 2021-03-03
# 30002546 - 3002546 - 2021-05-27, 
# ABE0891 could be ABW0891 - 2021-03-30
# 3003816 - 3003186 - 2021-07-01
# No ABV9941, but ABW9941 - 2021-04-22
# No ABW7764 but ABV7764 - 2021-04-06
# EP1263 - EP2163 - 2021-02-16
# NO EP6956, but ET6956 - 2021-04-20
# ET1830 - NA
# ET1931 - NA, suppose that 1830, 1931 both typo of 1831 use - 2021-03-02
# EY3013 & 
# EY3015 - 2021-04-27 (both 3013 and 3015 both one case, so both of them could be 3014)
# EY3026 - NA (It could be EY3014 or EY3017)
# FA4518 - FA4598 - 2021-03-26 
# FE2256 - FE2296 - 2021-04-02
# FF6680 - FF0680 - 2021-07-07
# FFD4555, could be FD4555 - 2021-06-16
# FV8736, FC8736 - 2021-02-20
# GD1921 - FD1921 - 2021-06-03
# LC0681 - FC0681 - 2021-04-16
# 3003816 - 3003186 - 2021-07-01

# Correct them
date_min$date_min <- as.character(date_min$date_min)
date_min <- date_min %>% 
  mutate(date_min = case_when(rokote_eranro == "1831ET" ~ "2021-03-02",
                              rokote_eranro == "302338" ~ "2021-05-19",
                              rokote_eranro == "FE2256" ~ "2021-04-02",
                              rokote_eranro == "FF6680" ~ "2021-07-07",
                              rokote_eranro == "2144003" ~ "2021-06-28",
                              rokote_eranro == "ABC6096" ~ "2021-03-03",
                              rokote_eranro == "30002546" ~ "2021-05-27",
                              rokote_eranro == "3003816" ~ "2021-07-01",
                              rokote_eranro == "EP1263" ~ "2021-02-16",
                              rokote_eranro == "ABE0891" ~ "2021-03-30",
                              rokote_eranro == "ABV9941" ~ "2021-04-22",
                              rokote_eranro == "ABW7764" ~ "2021-04-06",
                              rokote_eranro == "ET1830" ~ "2021-03-02",
                              rokote_eranro == "ET1931" ~ "2021-03-02",
                              rokote_eranro == "EY3013" ~ "2021-04-27",
                              rokote_eranro == "EY3015" ~ "2021-04-27",
                              rokote_eranro == "EY3026" ~ "2021-04-27",
                              rokote_eranro == "FA4518" ~ "2021-03-26",
                              rokote_eranro == "EP6956" ~ "2021-04-20",
                              rokote_eranro == "FFD4555" ~ "2021-06-16",
                              rokote_eranro == "FV8736" ~ "2021-02-20",
                              rokote_eranro == "GD1921" ~ "2021-06-03",
                              rokote_eranro == "LC0681" ~ "2021-04-16", 
                              rokote_eranro == "302338" ~ "2021-05-19",
                              TRUE ~ date_min))
# Match and replace
vaccine_filldate <- left_join(vaccine_datena, date_min, by = "rokote_eranro") %>% 
  subset(select = -7) %>% 
  dplyr::rename(vaccine_date = date_min) %>% 
  mutate(vaccine_date = ymd(vaccine_date))
# Filter vaccine data - no missing in vaccine_date
vaccine_dateok <- vaccine %>% 
  subset(!is.na(vaccine_date))
# Put it in the vaccine data (no missing in vaccine_date) and arrange by ID, date
vaccine_final <- bind_rows(vaccine_filldate, vaccine_dateok) %>% 
  arrange(gumm85id, vaccine_date)

