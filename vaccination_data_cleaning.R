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



  