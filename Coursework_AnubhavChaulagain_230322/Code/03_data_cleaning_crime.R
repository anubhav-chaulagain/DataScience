library(tidyverse)

post_to_lsoa = read_csv("../ObtainedData/Postcode to LSOA.csv")
view(CrimeCleanData)


CrimeReports = list.files("../ObtainedData/crime_datasets/", pattern = "*.csv", full.names = TRUE)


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
    Town = word(LSOA, 1, sep = ",")  # Try to extract town name if present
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



write.csv(CrimeCleanData,"../CleanedData/CrimeByTown.csv")

