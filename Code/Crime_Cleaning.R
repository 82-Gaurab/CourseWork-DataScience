post_to_lsoa = read_csv("Obtained Data/Postcode to LSOA.csv")
view(post_to_lsoa)

names(post_to_lsoa)

CrimeReports = list.files("Obtained Data/Crime/", pattern = "*.csv", full.names = TRUE)

CrimeReports

CrimeRaw <- CrimeReports %>%
  map_df(~ read_csv(.x, show_col_types = FALSE) %>%
           mutate(SourceFile = basename(.x)))

CrimeClean <- CrimeRaw %>%
  filter(`Crime type` != "Other crime", !is.na(`Crime type`)) %>%
  mutate(
    County = case_when(
      str_detect(tolower(SourceFile), "south") ~ "SOUTH YORKSHIRE",
      str_detect(tolower(SourceFile), "west") ~ "WEST YORKSHIRE",
      TRUE ~ NA_character_
    ),
    LSOA = `LSOA name`,
    Town = word(LSOA, 1, sep = ",")  
  ) %>% 
  select(`Crime ID`, Month, `LSOA code`, `Crime type`, County,LSOA) %>% 
  drop_na(`Crime ID`, `LSOA code`)

CrimeCleanData = CrimeClean %>% 
  left_join(post_to_lsoa, by=c('LSOA code' = 'lsoa11cd')) %>% 
  distinct(`Crime ID`, .keep_all = TRUE)

CrimeCleanData = CrimeCleanData %>% 
  select(-ladcd,-lsoa11nm)

CrimeCleanData = CrimeCleanData %>% 
  rename(District = "ladnm")

write.csv(CrimeCleanData,"Cleaned Data/CrimeByTown.csv")

#Bandwidth cleaning

bandwidth = read_csv("Obtained Data/broadband_performance.csv")
HousePrices = read_csv("Cleaned Data/cleanHousePrices.csv")

CleanedBandwidth = bandwidth %>%
  mutate(shortPostcode = str_trim(substring(postcode, 1,4))) %>% 
  select(shortPostcode, postcode, `Average download speed (Mbit/s)`, `Average upload speed (Mbit/s)`)

DF = HousePrices %>% 
  mutate(Postcode = str_replace_all(Postcode, " ", "")) %>% 
  select(Postcode, District, Town, County) 

CleanedBandwidth = CleanedBandwidth %>% 
  inner_join(DF, by = c("postcode" = "Postcode")) %>% 
  distinct(postcode, .keep_all = TRUE)

write.csv(CleanedBandwidth,"Cleaned Data/cleanBroadBand.csv")
