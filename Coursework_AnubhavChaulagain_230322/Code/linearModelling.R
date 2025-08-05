library(tidyverse)
housePrice = read_csv("../CleanedData/cleanHousePrices.csv")
broadBand = read_csv("../CleanedData/internet_speed/performance.csv")
school = read_csv("../CleanedData/cleanSchoolData.csv")
crime = read_csv("../CleanedData/CrimeByTown.csv")
town = read_csv("../CleanedData/Towns.csv")


townPrices = housePrice %>%
  group_by(Town_City, County) %>%
  summarise(
    median_price = median(Price, na.rm = TRUE),
    n_properties = n(),
    .groups = "drop"
  )

townBroadband = broadBand %>%
  group_by(Town_City) %>%
  summarise(
    avg_download = mean(`Average download speed (Mbit/s)`, na.rm = TRUE),
    n_measurements = n(),
    .groups = "drop"
  )


merged_data = townPrices %>%
  inner_join(townBroadband, by = "Town_City") %>%
  filter(!is.na(median_price) & !is.na(avg_download))

correlations_dataset = merged_data %>%
  group_by(County) %>%
  summarise(correlation = cor(median_price, avg_download, use = "complete.obs"))

# Fit linear models
model_HB = lm(median_price ~ avg_download * County, data = merged_data)

summary(model_HB)

# Scatter plot 
one = ggplot(merged_data, aes(x = avg_download, y = median_price, color = County)) +
  geom_point(aes(size = n_properties), alpha = 0.8) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(title = "House Prices vs Download Speeds by County",
       subtitle = "Bubble size represents number of properties",
       x = "Average Download Speed (Mbit/s)",
       y = "House Price",
       color = "County",
       size = "Number of Properties") +
  theme_minimal() +
  scale_y_continuous(labels = scales::comma) +
  scale_color_brewer(palette = "Set2")


par(mfrow = c(2, 2))
plot(model_HB)


# Attainment 8 Score vs House Price

town_schools = school %>%
  group_by(town) %>%
  summarise(
    mean_attainment = mean(ATT8SCR, na.rm = TRUE),
    n_schools = n(),
    .groups = "drop"
  )

town_schools = town_schools %>% 
  rename(Town = town) %>% 
  mutate(Town = toupper(Town))


merged_data_school_house <- townPrices %>% 
  inner_join(town_schools, by = c("Town_City" = "Town")) %>% 
  filter(!is.na(median_price) & !is.na(mean_attainment))

correlations_school_house = merged_data_school_house %>%
  group_by(County) %>%
  summarise(correlation = cor(median_price, mean_attainment, use = "complete.obs"),
            correlation_text = paste0("r = ", round(cor(median_price, mean_attainment), 2)))

# Fit linear models
model_HS = lm(median_price ~ mean_attainment * County, data = merged_data_school_house)

summary(model_HS)


par(mfrow = c(2, 2))
plot(model_HS)

#Scatter Plot

three = ggplot(merged_data_school_house, aes(x = mean_attainment, y = median_price, color = County)) +
  geom_point(aes(size = n_properties), alpha = 0.8) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(title = "House Prices vs School Attainment by County",
       subtitle = "Bubble size represents number of properties",
       x = "Mean Attainment 8 Score",
       y = "Median House Price",
       color = "County",
       size = "Number of Properties") +
  theme_minimal() +
  scale_y_continuous(labels = scales::comma) +
  scale_color_brewer(palette = "Set2")


# Attainment 8 scores vs Drug Offense 

school = school %>% 
  rename(District = town) %>% 
  mutate(District = toupper(District))


crime_pop_district = town %>% 
  group_by(District, County) %>% 
  select(Population2021, District, County) %>% 
  summarise(avg_pop2021 = mean(Population2021)) 

drug_crime = crime %>% 
  filter(`Crime type` == "Drugs") %>%
  mutate(District = toupper(District)) %>% 
  group_by(District) %>% 
  summarise(drug_crime_district = n()) %>% 
  filter(drug_crime_district > 100) %>% 
  drop_na(District)

crime_drug_rate = drug_crime %>% 
  inner_join(crime_pop_district, by = "District") %>% 
  mutate(drug_district = (drug_crime_district/avg_pop2021) * 100000)

school_avg_score = school %>% 
  select(District, ATT8SCR) %>% 
  group_by(District) %>% 
  summarise(avg_scr = mean(ATT8SCR))

merged_education_crime = crime_drug_rate %>%
  inner_join(school_avg_score, by = "District")

four = ggplot(merged_education_crime, aes(x = avg_scr, y = drug_district, color = County)) +
  geom_point(alpha = 0.8) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(title = "Attainment 8 scores vs Drug Offense rates per 100000 people in 2021",
       x = "Mean Attainment 8 Score",
       y = "Drug Offense rates per 100000",
       color = "County") +
  theme_minimal() +
  scale_y_continuous(labels = scales::comma) +
  scale_color_brewer(palette = "Set2")

# Fit linear models
model_SC = lm(avg_scr ~ drug_district * County, data = merged_education_crime)

summary(model_SC)


par(mfrow = c(2, 2))
plot(model_SC)

correlations_school_crime = merged_education_crime %>%
  group_by(County) %>%
  summarise(correlation = cor(avg_scr, drug_district, use = "complete.obs"),
            correlation_text = paste0("r = ", round(cor(avg_scr, drug_district), 2)))

# Average download speed vs Attainment 8 score 

school = school %>%
  mutate(town = toupper(town)) %>% 
  rename(Town = town)


merged_edu_broadband <- town %>%
  left_join(
    school %>%
      group_by(TOWN) %>%
      summarise(
        mean_attainment = mean(ATT8SCR, na.rm = TRUE),
        n_schools = n(),
        .groups = "drop"
      ),
    by = c("Town_City" = "TOWN")
  ) %>%
  left_join(
    broadBand %>%
      group_by(`Town_City`) %>%
      summarise(
        avg_download = mean(`Average download speed (Mbit/s)`, na.rm = TRUE),
        n_measurements = n(),
        .groups = "drop"
      ),
    by = "Town_City"
  ) %>%
  filter(!is.na(mean_attainment) & !is.na(avg_download))

####################down from here
correlations_edu_broadband = merged_edu_broadband %>%
  group_by(County) %>%
  summarise(
    correlation = cor(mean_attainment, avg_download),
    correlation_text = paste0("r = ", round(cor(mean_attainment, avg_download), 2)),
    .groups = "drop"
  )

model_edu_broadband <- lm(mean_attainment ~ avg_download, 
                          data = merged_edu_broadband)

# errrrrr
ggplot(merged_edu_broadband, 
       aes(x = avg_download, y = mean_attainment, color = County)) +
  geom_point(aes(size = n_schools), alpha = 0.6) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(title = "Attainment 8 Score vs Average Download Speed",
       x = "Average Download Speed (Mbit/s)",
       y = "Mean Attainment 8 Score",
       color = "County",
       size = "Number of Schools",
       caption = "Source: UK Government Open Data") +
  theme_minimal() +
  scale_color_brewer(palette = "Set2") +
  theme(legend.position = "bottom")

summary(model_edu_broadband)


par(mfrow = c(2, 2))
plot(model_edu_broadband)


# Average Download speed vs Drug Offense Rate 


population_by_town = town %>% 
  group_by(Town_City, County) %>% 
  select(Population2024, District, County) %>% 
  summarise(avg_pop2024 = mean(Population2024))

drug_crime = crime %>% 
  filter(`Crime type` == "Drugs") %>%
  mutate(Town = toupper(District)) %>% 
  group_by(Town) %>% 
  summarise(drug_crime_no = n()) %>% 
  filter(drug_crime_no > 100) %>% 
  drop_na(Town)

crime_drug_rate <- drug_crime %>%
  inner_join(population_by_town, by = c("Town" = "Town_City")) %>%
  mutate(drug_rate_per_10k = (drug_crime_no / avg_pop2024) * 10000)


avg_download = broadBand %>% 
  group_by(Town_City) %>% 
  summarise(avg_bandwidth = mean(`Average download speed (Mbit/s)`, na.rm = TRUE))

merged_data_download_drug = crime_drug_rate %>% 
  inner_join(avg_download, by=c("Town"="Town_City"))


five = ggplot(merged_data_download_drug, 
       aes(y = drug_rate_per_10k, x = avg_bandwidth, color = County)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(title = "Broadband Speeds vs Drug Offense Rates (2024)",
       x = "Average Download Speed (Mbit/s)",
       y = "Drug Offenses per 10,000 People",
       color = "County") +
  theme_minimal() +
  scale_color_brewer(palette = "Set1") +
  theme(legend.position = "bottom")

model_drug_broadband = lm(avg_bandwidth ~ drug_rate_per_10k * County, 
                          data = merged_data_download_drug)
summary(model_drug_broadband)


par(mfrow = c(2, 2))
plot(model_drug_broadband)


ggsave("../Graphs/LinearModelling/one.png", plot = one, width = 10, height = 6, dpi = 300)
ggsave("../Graphs/LinearModelling/three.png", plot = three, width = 10, height = 6, dpi = 300)
ggsave("../Graphs/LinearModelling/four.png", plot = four, width = 12, height = 7, dpi = 300)
ggsave("../Graphs/LinearModelling/five.png", plot = five, width = 12, height = 7, dpi = 300)
