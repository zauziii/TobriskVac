# Vaccination data cleaning

# Read in data
finsote2020vaccination <- read_sas("~/mnt/groups4/Tobrisk_FinSote/Data and code/data_f201_vaccination_2022.sas7bdat")
# Notice that when vaccine_name is missing, there is something in laake_kauppanimi
#   the nurse may mix these two together.
FTvac <- finsote2020vaccination %>% 
  mutate(vaccine_name = case_when(vaccine_name == "" ~ laake_kauppanimi,
                                  TRUE ~ vaccine_name),
         vaccine_date = case_when(vaccine_date == "       ." ~ kaynti_alkoi_pvm,
                                  TRUE ~ vaccine_date))
# Now split data by laakeaine
laakeaine <- split(FTvac, f = FTvac$laakeaine)
## J07BX03, and some cases in J07 are COVID vaccination, laakeaine = -2, -1, 0 will check next step
J07BX03 <- laakeaine$J07BX03 %>% 
  mutate(vaccine_name = tolower(vaccine_name))
J07 <- laakeaine$J07 %>% 
  subset(vaccine_name == "Moderna") %>% 
  mutate(vaccine_name = "spikevax")
## Now check J07BX03 and correct rokote_valmistenimi
table(J07BX03$vaccine_name)
## It shows that, case moderna and astrazeneca still not will named
J07BX03 <- J07BX03 %>% 
  mutate(vaccine_name = case_when(grepl(".*astra|.*vaxzevria", vaccine_name) ~ "vaxzevria",
                                        grepl(".*moderna|.*spikevax", vaccine_name) ~ "spikevax",
                                        grepl(".*pfizer|.*rokotteet|.*comirnaty", vaccine_name) ~ "comirnaty",
                                        TRUE ~ vaccine_name))
## 0, 128, 130 left in the data
J07BX03 %>% 
  subset(vaccine_name == "0")
## for those with name = 0, rokote_eranro = G26761A, 3001650, GJ5083, GH9851, 3002186, 3004959, 3006274, 000227A, 216036, 093F21A
##  by compare them with other well-named data, finding G26761A, 3001650, 3002186, 3004959, 3006274, 000227A, 216036, 093F21A    are moderna, 
##  and GJ5083, GH9851 are comirnaty
J07BX03 <- J07BX03 %>% 
  mutate(vaccine_name = case_when(grepl("G26761A|3001650|3002186|3004959|3006274|000227A|216036|093F21A", rokote_eranro) ~ "spikevax",
                                         grepl("GJ5083|GH9851", rokote_eranro) ~ "comirnaty",
                                         TRUE ~ vaccine_name))
## for those name = 128, rokote_eranro = EP2166, ET1831, they are both comirnaty
J07BX03 %>% 
  subset(vaccine_name == "128")

## now change name = 128 to the correct one
J07BX03 <- J07BX03 %>% 
  mutate(vaccine_name = case_when(grepl("EP2166|ET1831", rokote_eranro) ~ "comirnaty",
                                         TRUE ~ vaccine_name)) %>% 
  subset(!rokote_eranro %in% c("V3J651V", "V3H553V", "V3H641V", "V3J603V", "W3E392V", "W3E763V", "V3H64", "W3E761V", "V3H571V", 
                               "V3J573V", "W3F681V", "W3E39", "DT374A", "V3H55", "XXXX"))
## data J07BX03, J07 all corrected!

# Now comes to laakeaine = -1, there are 7 cases intotal, and 4 of them are moderna
Minus1 <- laakeaine$`-1` %>% 
  subset(vaccine_name == "Covid-19 vaccine moderna") %>% 
  mutate(vaccine_name = "spikevax")

# laakeaine = 0, as names in J07BX03 is totally right, if eranro in J07BX03, then it should be right
Zero0 <- laakeaine$`0` %>% 
  subset(toupper(rokote_eranro) %in% unique(toupper(J07BX03$rokote_eranro))) %>% 
  mutate(vaccine_name = tolower(vaccine_name),
         rokote_eranro = toupper(rokote_eranro))

Zero0 <- Zero0 %>% 
  mutate(vaccine_name = case_when(grepl(".*com|.*bnt162|.*bio|.*naty", vaccine_name) ~ "comirnaty",
                                  grepl(".*astra|vaxevria", vaccine_name) ~ "vaxzevria",
                                  grepl(".*mode|.*mod", vaccine_name) ~ "spikevax",
                                  TRUE ~ vaccine_name))
## Now need to correct special cases
Zero0 %>% 
  subset(!vaccine_name %in% c("comirnaty", "vaxzevria", "spikevax")) %>% 
  summarise(rokote_eranro = unique(toupper(rokote_eranro))) %>% 
  print(n = 50)
### V3J651V, 
### EP2163, FA4598, GD6799, ET1831, GH9851, EY3014, EJ6790, FH9951, ET6956, FM7533, FJ8041, 1G044A, EY7015, FR9187 comirnaty
### ABW1277, ABV5811, ABV3374, ABV4678, ABV6096, ABV3025, ABV1277, vaxzevria
### 3000489, 300042698, G26761A, 3001413, 300042722, 3001940, 000057A, 3006274, 000227A, 00057A spikevax
Zero0 <- Zero0 %>% 
  mutate(vaccine_name = case_when(grepl("FR9187|EP2163|FA4598|ET1831|EY3014|EJ6790|ET6956|EY7015|GD6799|GH9851|FH9951|FM7533|FJ8041|1G044A|FL4213", rokote_eranro) ~ "comirnaty",
                                  grepl("ABV3025|ABW1277|ABW0891|ABV5811|ABV3374|ABV4678|ABV6096|ABV1277", rokote_eranro) ~ "vaxzevria",
                                  grepl("3000489|300042698|G26761A|3001413|300042722|3001940|000057A|3006274|000227A|00057A", rokote_eranro) ~ "spikevax",
                                  TRUE ~ vaccine_name)) %>% 
  subset(vaccine_name %in% c("vaxzevria", "comirnaty", "spikevax"))

### Now we have more eranro, still need to check if we have something missing in zero
Zero1 <- laakeaine$`0` %>% 
  subset(!toupper(rokote_eranro) %in% unique(toupper(J07BX03$rokote_eranro))) %>% 
  mutate(vaccine_name = tolower(vaccine_name)) %>% 
  mutate(vaccine_name = case_when(grepl(".*astra|vaxzevria", vaccine_name) ~ "vaxzevria",
                                         grepl(".*comi|.*naty", vaccine_name) ~ "comirnaty",
                                         grepl(".*moder", vaccine_name) ~ "spikevax",
                                         TRUE ~ vaccine_name)) %>% 
  subset(vaccine_name %in% c("vaxzevria", "comirnaty", "spikevax"))
### Find 103 cases, in laakeaine$`0`, there are 78+7495 cases in total
Zero <- bind_rows(Zero0, Zero1)

# Now come to last part laakeaine = -2,
Minus2_1 <- laakeaine$`-2` %>%
  subset(toupper(rokote_eranro) %in% unique(toupper(c(J07BX03$rokote_eranro, Zero0$rokote_eranro, Zero1$rokote_eranro)))) %>% 
  mutate(vaccine_name = tolower(vaccine_name),
         rokote_eranro = toupper(rokote_eranro))
Minus2_1 <- Minus2_1 %>% 
  mutate(vaccine_name = case_when(grepl(".*com|.*bnt162|.*bio|.*naty|.*pfizer|coernity|.*corm", vaccine_name) ~ "comirnaty",
                                  grepl(".*astr|vaxevria|covid-19 vaccine as|covid-19 vaccine ast|covid-19 vaccine az|.*aztra", vaccine_name) ~ "vaxzevria",
                                  grepl(".*mode|.*derna|monerda", vaccine_name) ~ "spikevax",
                                  TRUE ~ vaccine_name)) 
Minus2_1 %>% 
  subset(!vaccine_name %in% c("comirnaty", "vaxzevria", "spikevax")) %>% 
  summarise(rokote_eranro = unique(rokote_eranro)) %>% 
  print(n = 50)
### EJ6134, EL1491, EJ6797, FE 3065, FC0681, FC3558, ET1831, EL0725, EJ6790, EP2166, IM, FJ8041, 1F1046A, GH9722, GD6798 comirnaty
### ABV4678, ABW1277, ABV5811, ABV3374, ABV6096, ABW2953, ABV1277, abv6096, ABV5297,   vaxzevria
### 3000489, 300042698, G26761A, 214003, 3001413, 090F21A, 093F21A, spikevax
Minus2_1 <- Minus2_1 %>% 
  mutate(vaccine_name = case_when(grepl("EJ6134|EL1491|EJ6797|FE 3065|FC0681|FC3558|ET1831|EL0725|EJ6790|EP2166|FJ8041|1F1046A|GH9722|GD6798", rokote_eranro) ~ "comirnaty",
                                  grepl("ABV4678|ABW1277|ABV5811|ABV3374|ABV6096|ABW2953|ABV1277|ABV6096|ABV5297", rokote_eranro) ~ "vaxzevria",
                                  grepl("3000489|300042698|G26761A|214003|3001413|090F21A|093F21A", rokote_eranro) ~ "spikevax",
                                  TRUE ~ vaccine_name))
table(Minus2_1$vaccine_name)
### See what is left in Minus2_1
a <- Minus2_1 %>% 
  subset(!vaccine_name %in% c("comirnaty", "vaxzevria", "spikevax"))
### There is nothing related to COVID-19 vacination!
Minus2_1 <- Minus2_1 %>% 
  subset(vaccine_name %in% c("comirnaty", "vaxzevria", "spikevax"))

### need to check the rest of -2, to ensure nothing is missing
Minus2_2 <- laakeaine$`-2` %>%
  subset(!toupper(rokote_eranro) %in% unique(toupper(c(J07BX03$rokote_eranro, Zero0$rokote_eranro, Zero1$rokote_eranro)))) %>% 
  mutate(vaccine_name = tolower(vaccine_name),
         rokote_eranro = toupper(rokote_eranro))
table(Minus2_2$vaccine_name)
Minus2_2 <- Minus2_2 %>%
  mutate(vaccine_name = case_when(grepl(".*astra", vaccine_name) ~ "vaxzevria",
                                         grepl(".*comi|.*naty", vaccine_name) ~ "comirnaty",
                                         grepl(".*moder", vaccine_name) ~ "spikevax",
                                         TRUE ~ vaccine_name)) %>% 
  subset(vaccine_name %in% c("vaxzevria", "comirnaty", "spikevax"))
  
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
         rokote_eranro = str_replace_all(rokote_eranro," ","")) 
## Looking into those with count >= 4, finding that, there are still some duplicate cases
##  first, remove duplicates by gumm85id & date; then by gumm85id & eranro
vaccine <- vaccine[!duplicated(vaccine[ , c("vaccine_date", "gumm85id")]), ]
vaccine <- vaccine[duplicated(vaccine[ , c("rokote_eranro", "gumm85id")]), ]

# But we don't need these counts, does_nro at the moment, so
vaccine <- bind_rows(J07BX03, J07, Zero, Minus1, Minus2) %>% 
  arrange(gumm85id, vaccine_date) %>%
  group_by(gumm85id) %>%
  mutate(rokote_eranro = toupper(rokote_eranro),
         rokote_eranro = str_replace_all(rokote_eranro," ","")) %>% 
  distinct() # remove spacing & to upper case
vaccine <- vaccine[!duplicated(vaccine[ , c("rokote_eranro", "gumm85id")]), ]
vaccine <- vaccine[!duplicated(vaccine[ , c("vaccine_date", "gumm85id")]), ]
# We have all what we want now!
# comirnaty: 72740, janssen:4, spikevax: 14235, vaxzevria: 4493, nuvaxovid: 9
vaccine_fianl <- vaccine


# # Find those have missing in vaccine_date
# vaccine_datena <- vaccine %>%
#   mutate(vaccine_date = replace(vaccine_date, vaccine_date == "       .", NA)) %>% 
#   subset(is.na(vaccine_date))
# # Split by batch number
# split_datena <- split(vaccine_datena, f = vaccine_datena$rokote_eranro)
# 
# # Get minimum date - some have the minimum date and some don't
# batch_list <- data.frame(rokote_eranro = paste(".*", names(split_datena), sep = ""))
# datena <- date_min <- data.frame()
# for (i in 1:271) {
#   datena <- vaccine %>%
#     subset(vaccine_date != "       .") %>% 
#     subset(grepl(batch_list[i, ], rokote_eranro)) %>%
#     ungroup() %>%
#     summarise(date_min = if(all(is.na(vaccine_date))) NA else min(vaccine_date, na.rm = TRUE))
#   date_min <- rbind(date_min, datena)
# }
# # Combine date_min with batch number
# date_min <- cbind(data.frame(rokote_eranro = names(split_datena)), date_min)
# 
# # Check if there are typo in the batch number - for those couldn't find the minimum date
# # Code used to find out the minimum date of the batch number
# # First find out how many cases are the same, if there is only one, try to searching by number.
# #  For example, LC0681, if searching by LC0681, it is the only case, but if by 0681, there are more cases,
# #  and it seems that it is a typo.
# vaccine %>%
#   subset(grepl(".*6797", rokote_eranro) & vaccine_date != "       .")
# vaccine %>%
#   subset(grepl(".*1F1012A", rokote_eranro)  & vaccine_date != "       .") %>%
#   ungroup() %>%
#   summarise(min = min(vaccine_date, na.rm = T))
# # List of batches and correct form
# # ¨214003 - 214003 - 20210628
# # 044G221A - 044G21A - 20211220
# # 090F21D - NA - 
# # 093F1A - NA 
# # 09F21A - NA 
# # 16O44A - NA - 1G044A
# # 1831ET - ET1831 - 20210302
# # 1F01012A - NA - 
# # 1F0102A - NA
# # 1F1O12A - 1F1012A - 20211006
# # 1G1012A - 1F1012A - 20211006
# # 2144003 - 214003 - 20210628
# # 2238833 - NA
# # 30002546 - NA
# # 30004298 - 300042698 - 20210121
# # 3003195 - 3003185 - 20210709
# # 3003816 - 3003186 - 20210701
# # 3006174 - 3006274 - 20210927
# # 301413 - 3001413 - 20210323
# # 3006242 - NA
# # 302338 - 3002338 - 20210519
# # 311341B - 31134TB - 20211022
# # 31F1012A - 1F1012A - 20211006
# # 626761A - 20210409 (enter)
# # 
# 
# 
# # Correct them
# date_min$date_min <- as.character(date_min$date_min)
# date_min <- date_min %>%
#   mutate(date_min = case_when(rokote_eranro == "1831ET" ~ "2021-03-02",
#                               rokote_eranro == "302338" ~ "2021-05-19",
#                               rokote_eranro == "FE2256" ~ "2021-04-02",
#                               rokote_eranro == "FF6680" ~ "2021-07-07",
#                               rokote_eranro == "2144003" ~ "2021-06-28",
#                               rokote_eranro == "ABC6096" ~ "2021-03-03",
#                               rokote_eranro == "30002546" ~ "2021-05-27",
#                               rokote_eranro == "3003816" ~ "2021-07-01",
#                               rokote_eranro == "EP1263" ~ "2021-02-16",
#                               rokote_eranro == "ABE0891" ~ "2021-03-30",
#                               rokote_eranro == "ABV9941" ~ "2021-04-22",
#                               rokote_eranro == "ABW7764" ~ "2021-04-06",
#                               rokote_eranro == "ET1830" ~ "2021-03-02",
#                               rokote_eranro == "ET1931" ~ "2021-03-02",
#                               rokote_eranro == "EY3013" ~ "2021-04-27",
#                               rokote_eranro == "EY3015" ~ "2021-04-27",
#                               rokote_eranro == "EY3026" ~ "2021-04-27",
#                               rokote_eranro == "FA4518" ~ "2021-03-26",
#                               rokote_eranro == "EP6956" ~ "2021-04-20",
#                               rokote_eranro == "FFD4555" ~ "2021-06-16",
#                               rokote_eranro == "FV8736" ~ "2021-02-20",
#                               rokote_eranro == "GD1921" ~ "2021-06-03",
#                               rokote_eranro == "LC0681" ~ "2021-04-16",
#                               rokote_eranro == "302338" ~ "2021-05-19",
#                               TRUE ~ date_min))
# # Match and replace
# vaccine_filldate <- left_join(vaccine_datena, date_min, by = "rokote_eranro") %>%
#   subset(select = -7) %>%
#   dplyr::rename(vaccine_date = date_min) %>%
#   mutate(vaccine_date = ymd(vaccine_date))
# # Filter vaccine data - no missing in vaccine_date
# vaccine_dateok <- vaccine %>%
#   subset(!is.na(vaccine_date))
# # Put it in the vaccine data (no missing in vaccine_date) and arrange by ID, date
# vaccine_final <- bind_rows(vaccine_filldate, vaccine_dateok) %>%
#   arrange(gumm85id, vaccine_date)
# 
names(vaccine_final)
