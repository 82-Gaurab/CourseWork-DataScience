#Filtering school data sets

school_information21_22 = read_csv("Obtained Data/School Performance/england_school_information_2021-22.csv")
school_information22_23 = read_csv("Obtained Data/School Performance/england_school_information_2022-23.csv")
school_information23_24 = read_csv("Obtained Data/School Performance/england_school_information_2023-24.csv")

school_info = school_information21_22 %>% 
  add_row(school_information22_23) %>% 
  add_row(school_information23_24)

school_info_raw = school_info %>% 
  rename_with(~ str_to_lower(gsub(" ", "_", .))) 

school_info_clean = school_info_raw %>% 
  filter(is.na(closedate)) %>% 
  mutate(shortPostcode = str_trim(substring(postcode, 1,4))) %>% 
  filter(!is.na(ofstedrating)) %>% 
  select(urn,schname,town,shortPostcode, postcode, ofstedrating, ofstedlastinsp)



school_clean = read_csv("Cleaned Data/cleanSchoolInfo.csv")

school_ks21_22 = read_csv("Obtained Data/School Performance/england_ks4final_2021-22.csv")
school_ks22_23 = read_csv("Obtained Data/School Performance/england_ks4final_2022-23.csv")
school_ks23_24 = read_csv("Obtained Data/School Performance/england_ks4final_2023-24.csv")

school_ks21_22_trim = school_ks21_22 %>% 
  mutate(
    ATT8SCR = as.numeric(ifelse(ATT8SCR %in% c("SUPP", "NE", "NA", ""), NA, ATT8SCR))
  ) %>%
  mutate(
    P8MEA = as.numeric(ifelse(P8MEA %in% c("SUPP", "NE", "NA", ""), NA, P8MEA))
  ) %>%
  select(URN,SCHNAME,TOWN,PCODE, ATT8SCR, P8MEA, P8CILOW, P8CIUPP) %>% 
  drop_na()

school_ks22_23_trim = school_ks22_23 %>% 
  mutate(
    ATT8SCR = as.numeric(ifelse(ATT8SCR %in% c("SUPP", "NE", "NA", ""), NA, ATT8SCR))
  ) %>%
  mutate(
    P8MEA = as.numeric(ifelse(P8MEA %in% c("SUPP", "NE", "NA", ""), NA, P8MEA))
  ) %>%
  select(URN,SCHNAME,TOWN,PCODE, ATT8SCR, P8MEA, P8CILOW, P8CIUPP) %>% 
  drop_na()

school_ks23_24_trim = school_ks23_24 %>% 
  mutate(
    ATT8SCR = as.numeric(ifelse(ATT8SCR %in% c("SUPP", "NE", "NA", ""), NA, ATT8SCR))
  ) %>%
  mutate(
    P8MEA = as.numeric(ifelse(P8MEA %in% c("SUPP", "NE", "NA", ""), NA, P8MEA))
  ) %>%
  select(URN,SCHNAME,TOWN,PCODE, ATT8SCR, P8MEA, P8CILOW, P8CIUPP) %>% 
  drop_na()

school_ks4 = school_ks21_22_trim %>% 
  add_row(school_ks22_23_trim) %>% 
  add_row(school_ks23_24_trim)

school_ks4p = school_ks4 %>% 
  mutate(shortPostcode = str_trim(substring(PCODE, 1,4))) 




school_ks4_trim = school_ks4p %>%
  mutate(URN = as.character(URN))

school_clean = school_info_clean %>%
  rename(URN = urn) %>%
  mutate(URN = as.character(URN))

cleanSchoolData = school_clean %>% 
  inner_join(school_ks4_trim, by = c("URN", "shortPostcode") ) %>% 
  drop_na()



postcode_toLsoa 
town = read_csv("Cleaned Data/Towns.csv")


school_to_District = school_ks4p %>% 
  left_join(town, by = "shortPostcode") %>% 
  drop_na()



write.csv(cleanSchoolData, "Cleaned Data/cleanSchoolData.csv")
