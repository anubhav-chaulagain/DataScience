library(tidyverse)
library(dplyr)
crimeData = read_csv("../CleanedData/CrimeByTown.csv")
populationData = read_csv("../CleanedData/Towns.csv")

popClean = populationData %>% 
  drop_na()

crimeClean = crimeData %>% 
  select(-ladnmw) %>% 
  drop_na()


#south Yorkshire

southYorkPopulation = populationData %>% 
  filter(tolower(County) == "south yorkshire") %>% 
  mutate(District = tolower(District)) %>% 
  select(-County, -Town_City, -shortPostcode) %>% 
  group_by(District) %>% 
  summarise(
    Population2021 = sum(Population2021, na.rm = TRUE),
    Population2022 = sum(Population2022, na.rm = TRUE),
    Population2023 = sum(Population2023, na.rm = TRUE),
    Population2024 = sum(Population2024, na.rm = TRUE)
  )


southCrime = crimeData %>% 
  filter(tolower(County)== "south yorkshire") %>% 
  mutate(District = tolower(District)) %>% 
  select(Month, `Crime type`, District)


southPopulation2024 = southYorkPopulation %>% 
  select(District,Population2024) %>% 
  mutate(District = str_to_lower(District)) %>% 
  group_by(District)


southDrugData = southCrime %>% 
  filter(`Crime type` == "Drugs") %>% 
  group_by(District) 


southDrugRate = southDrugData %>% 
  mutate(District = tolower(District)) %>% 
  group_by(District) %>% 
  summarise(drug_offense = n(), .groups = "drop") %>% 
  inner_join(
    southYorkPopulation,
    by = "District"
  ) %>%
  mutate(drug_offense_2021 = (drug_offense / Population2021) * 10000,
         drug_offense_2022 = (drug_offense / Population2022) * 10000,
         drug_offense_2023 = (drug_offense / Population2023) * 10000,
         drug_offense_2024 = (drug_offense / Population2024) * 10000)




southDrugRate24 = southDrugRate %>%
  mutate(District = tolower(District)) %>%
  group_by(District) %>% 
  summarise(drug_offense = n(), .groups = "drop") %>% 
  inner_join(
    southPopulation2024,
    by = c("District" = "District")
  )%>% 
  mutate(drug_offense_rate = (drug_offense / Population2024) * 1000)


box1 = southDrugRate24 %>%
  ggplot(aes(x = reorder(District, drug_offense_rate), y = drug_offense_rate)) +
  geom_col(fill = "purple") +
  labs(
    title = "Drug Offense Rate per 1,000 People by District - South Yorkshire",
    x = "District",
    y = "Drug Offense Rate (per 1,000)"
  ) +
  coord_flip() +
  theme_minimal()

#west Yorkshire

westYorkPopulation = populationData %>% 
  filter(tolower(County) == "west yorkshire") %>% 
  mutate(District = tolower(District)) %>% 
  select(-County, -Town_City, -shortPostcode) %>% 
  group_by(District) %>% 
  summarise(
    Population2021 = sum(Population2021, na.rm = TRUE),
    Population2022 = sum(Population2022, na.rm = TRUE),
    Population2023 = sum(Population2023, na.rm = TRUE),
    Population2024 = sum(Population2024, na.rm = TRUE)
  )


westCrime = crimeData %>% 
  filter(tolower(County)== "west yorkshire") %>% 
  mutate(District = tolower(District)) %>% 
  select(Month, `Crime type`, District)


westPopulation2024 = westYorkPopulation %>% 
  select(District,Population2024) %>% 
  mutate(District = tolower(District)) %>% 
  group_by(District)


westDrugData = westCrime %>% 
  filter(`Crime type` == "Drugs") %>% 
  group_by(District) 


westDrugRate = westDrugData %>% 
  mutate(District = tolower(District)) %>% 
  group_by(District) %>% 
  summarise(drug_offense = n(), .groups = "drop") %>% 
  inner_join(
    westYorkPopulation,
    by = "District"
  ) %>%
  mutate(drug_offense_2021 = (drug_offense / Population2021) * 10000,
         drug_offense_2022 = (drug_offense / Population2022) * 10000,
         drug_offense_2023 = (drug_offense / Population2023) * 10000,
         drug_offense_2024 = (drug_offense / Population2024) * 10000)




westDrugRate24 <- westDrugRate %>%
  mutate(District = tolower(District)) %>%
  group_by(District) %>% 
  summarise(drug_offense = n(), .groups = "drop") %>% 
  inner_join(
    westPopulation2024,
    by = c("District" = "District")
  )%>% 
  mutate(drug_offense_rate = (drug_offense / Population2024) * 1000)


box2 = westDrugRate24 %>%
  ggplot(aes(x = reorder(District, drug_offense_rate), y = drug_offense_rate)) +
  geom_col(fill = "#1f77b4") +
  labs(
    title = "Drug Offense Rate per 1,000 People by District - West Yorkshire",
    x = "District",
    y = "Drug Offense Rate (per 1,000)"
  ) +
  coord_flip() +
  theme_minimal()

ggsave("../Graphs/Crime/crime_box1.png", plot = box1, width = 10, height = 6, dpi = 300)
ggsave("../Graphs/Crime/crime_box2.png", plot = box2, width = 10, height = 6, dpi = 300)


#Radar

install.packages("fmsb")
library(fmsb)
library(scales)

vehicleCrimeData = southCrime %>% 
  filter(tolower(`Crime type`) == "vehicle crime", Month == "2024-10")

vehicleCrimeRate = vehicleCrimeData %>% 
  mutate(District = tolower(District)) %>% 
  group_by(District) %>% 
  summarise(vehicle_offense = n(), .groups = "drop") %>% 
  inner_join(
    southYorkPopulation,
    by = c("District" = "District")
  )%>% 
  mutate(vehicle_offense_rate = (vehicle_offense / Population2024) * 1000)


radarData = vehicleCrimeRate %>%
  select(District, vehicle_offense_rate) %>%
  mutate(vehicle_offense_rate = rescale(vehicle_offense_rate, to = c(0, 100))) %>%
  tidyr::pivot_wider(names_from = District, values_from = vehicle_offense_rate)

radar_data = vehicleCrimeRate %>%
  select(District, vehicle_offense_rate) %>%
  column_to_rownames("District") %>%
  t() %>%
  as.data.frame()

radar_data = rbind(
  max = rep(max(radar_data), ncol(radar_data)),
  min = rep(0, ncol(radar_data)),
  radar_data
)
par(mar = c(1, 1, 4, 1))  # Adjust margins

# Create radar chart

radarchart(radar_data,
           axistype = 0,
           pcol = "#1f77b4",
           pfcol = alpha("#1f77b4", 0.5),
           plwd = 2,
           cglcol = "grey",
           cglty = 1,
           cglwd = 0.8,
           vlcex = 1.2,
           title = "Vehicle Crime Rate by District – South Yorkshire (Oct 2024)")




#line chart



sDR = southDrugRate %>%
  select(District, starts_with("drug_offense_")) %>%
  pivot_longer(
    cols = starts_with("drug_offense_"),
    names_to = "Year",
    values_to = "Rate",
    names_prefix = "drug_offense_"
  ) %>%
  mutate(County = "South Yorkshire",
         Year = as.numeric(Year)) %>% 
  group_by(County, Year) %>%
  summarise(Avg_Rate = mean(Rate, na.rm = TRUE), .groups = "drop")

wDR = westDrugRate %>%
  select(District, starts_with("drug_offense_")) %>%
  pivot_longer(
    cols = starts_with("drug_offense_"),
    names_to = "Year",
    values_to = "Rate",
    names_prefix = "drug_offense_"
  ) %>%
  mutate(County = "West Yorkshire",
         Year = as.numeric(Year)) %>% 
  group_by(County, Year) %>%
  summarise(Avg_Rate = mean(Rate, na.rm = TRUE), .groups = "drop")

drugRatesCombined = bind_rows(sDR, wDR)


linechart1 = ggplot(drugRatesCombined, aes(x = Year, y = Avg_Rate, 
                              color = County, group = County)) +
  geom_line(size = 1.2) +
  geom_point(size = 3) +
  scale_color_manual(values = c("South Yorkshire" = "purple", 
                                "West Yorkshire" = "#1f77b4")) +
  scale_x_continuous(breaks = 2021:2024, 
                     labels = c("2021", "2022", "2023", "2024")) +
  scale_y_continuous(labels = comma) +
  labs(title = "Trend in Drug Offense Rates (2021-2024)",
       subtitle = "Per 10,000 population",
       x = "Year",
       y = "Average Drug Offense Rate",
       color = "County") +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    plot.title = element_text(hjust = 0.5, face = "bold", size = 14),
    plot.subtitle = element_text(hjust = 0.5),
    panel.grid.minor = element_blank(),
    axis.text = element_text(size = 10)
  ) 

ggsave("../Graphs/Crime/linechart.png", plot = linechart1, width = 10, height = 6, dpi = 300)

## robbery

# Filter crime data for South Yorkshire robbery in October 2024
robbery_data <- crimeData %>%
  filter(tolower(County) == "south yorkshire",
         `Crime type` == "Robbery",
         Month == "2024-10") %>%
  mutate(District = tolower(District))

# Summarise counts by district
robbery_counts <- robbery_data %>%
  group_by(District) %>%
  summarise(robbery_count = n(), .groups = "drop")

# Join with population for 2024
robbery_rates <- robbery_counts %>%
  inner_join(southYorkPopulation %>% select(District, Population2024), by = "District") %>%
  mutate(robbery_rate_per_1000 = (robbery_count / Population2024) * 1000)

# Prepare labels for pie chart
robbery_rates <- robbery_rates %>%
  mutate(label = paste0(District, "\n", round(robbery_rate_per_1000, 2), " per 1000"))

# Plot pie chart
pie = ggplot(robbery_rates, aes(x = "", y = robbery_rate_per_1000, fill = District)) +
  geom_col(width = 1, color = "white") +
  coord_polar(theta = "y") +
  labs(title = "Robbery Rate per 1,000 People by District\nSouth Yorkshire, October 2024",
       fill = "District") +
  theme_void() +
  geom_text(aes(label = label), 
            position = position_stack(vjust = 0.5), size = 4)

ggsave("../Graphs/Crime/pie.png", plot = pie, width = 10, height = 6, dpi = 300)

