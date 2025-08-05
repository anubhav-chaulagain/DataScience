library(dplyr)
library(tidyr)
library(readr)


crime_data = read_csv("../CleanedData/CrimeByTown.csv")
bandwidth_data = read_csv("../CleanedData/internet_speed/performance.csv")
house_data = read_csv("../CleanedData/cleanHousePrices.csv")
town = read_csv("../CleanedData/Towns.csv")
school_data = read_csv("../CleanedData/cleanSchoolData.csv")

crime_data = crime_data %>% 
  mutate(Town = toupper(District))

school_data = school_data %>% 
  mutate(Town = toupper(town))

avg_bandwith = bandwidth_data %>% 
  group_by(Town_City) %>% 
  summarise(avg_bandwidth = mean(`Average download speed (Mbit/s)`, na.rm = TRUE))


avg_crime = crime_data %>% 
  group_by(Town) %>% 
  summarise(avg_crime = n()) %>% 
  filter(avg_crime > 1000) %>% 
  filter(!is.na(Town))

avg_house = house_data %>%
  filter(Year == "2024") %>% 
  group_by(Town_City) %>% 
  summarise(median_price = median(Price, na.rm = TRUE))

avg_population = town %>% 
  group_by(Town_City) %>% 
  summarise(
    avg_2024 = mean(Population2024, na.rm = TRUE)
  )


school_with_County = town %>% 
  select(Town_City, shortPostcode) %>% 
  inner_join(school_data, by = "shortPostcode")
library(lubridate)

avg_school = school_with_County %>% 
  mutate(mydate = dmy(ofstedlastinsp)) %>% 
  filter(year(mydate) == 2024) %>% 
  group_by(Town_City) %>% 
  summarise(avg_score = mean(ATT8SCR, na.rm = TRUE))
# Rename 'Town' to 'Town_City' in avg_crime for consistency
avg_crime <- avg_crime %>%
  rename(Town_City = Town)

# Then perform the join
merged_data <- avg_bandwith %>% 
  inner_join(avg_house,     by = "Town_City") %>% 
  inner_join(avg_crime,     by = "Town_City") %>% 
  inner_join(avg_population, by = "Town_City") %>% 
  inner_join(avg_school,     by = "Town_City")

merged_data = merged_data%>%
  mutate(across(c(median_price, avg_crime, avg_2024, avg_bandwidth), as.numeric))

sapply(merged_data[, c("median_price", "avg_crime", "avg_bandwidth", "avg_score")], class)



# Normalize Scores (0-10 scale) ------------------------------------------

normalize <- function(x, reverse = FALSE) {
  # Ensure input is numeric and handle NA cases
  x_numeric <- as.numeric(as.character(x))
  
  # Calculate range safely
  min_val <- min(x_numeric, na.rm = TRUE)
  max_val <- max(x_numeric, na.rm = TRUE)
  range_val <- max_val - min_val
  
  # Handle cases where all values are identical or invalid
  if (is.na(range_val) || range_val == 0) {
    return(rep(5, length(x)))  # Neutral score if no variation
  }
  
  # Perform normalization
  if (reverse) {
    10 - ((x_numeric - min_val) / range_val * 10)
  } else {
    (x_numeric - min_val) / range_val * 10
  }
}


data_scores <- merged_data %>%
  mutate(
    affordability =1 - normalize(median_price),
    connectivity = normalize(avg_bandwidth),
    safety = 1 - normalize(avg_crime),
    education = normalize(avg_score)
  )

data_scores = data_scores %>%
  mutate(
    score = 0.25 * connectivity +
      0.30 * affordability +
      0.25 * safety +
      0.10 * education,
  )

data_scores = data_scores %>% 
  mutate(
    rating_score_scaled = 1 + 9 * (score - min(score)) / (max(score) - min(score)),
    rating_1_to_10 = round(rating_score_scaled, 1),
    recommendation = case_when(
      rating_1_to_10 <= 4 ~ "Not recommended",
      rating_1_to_10 > 4 & rating_1_to_10 <= 7 ~ "Moderately recommended",
      rating_1_to_10 > 7 & rating_1_to_10 <= 9 ~ "Recommended",
      rating_1_to_10 > 9 ~ "Highly recommended"
    )) %>%   arrange(desc(rating_1_to_10)) %>%
  select(
    Town_City,
    median_price,
    avg_bandwidth,
    avg_crime,
    avg_2024,
    avg_score,
    rating_1_to_10,
    recommendation,
    everything()
  )

write_csv(data_scores, "../RecommendationSystem/Recommendation_Table.csv")