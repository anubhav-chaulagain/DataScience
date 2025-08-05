library(tidyverse)

coverage = read_csv("../CleanedData/internet_speed/coverage.csv")
performance = read_csv("../CleanedData/internet_speed/performance.csv")

HousePrice = read_csv("../CleanedData/cleanHousePrices.csv")

# Creating district_map
district_map <- HousePrice %>%
  select(Postcode, District, Town_City, County) %>%  # include Town_City here
  mutate(postcode = str_replace_all(Postcode, " ", "")) %>%
  select(postcode, District, Town_City, County)  # match formatting

# Step 2: Clean performance postcodes
performance_clean <- performance %>%
  mutate(postcode = str_replace_all(postcode, " ", ""))

# Step 3: Merge to add District and County
performance_with_geo <- performance_clean %>%
  left_join(district_map, by = "postcode") %>%
  filter(County %in% c("SOUTH YORKSHIRE", "WEST YORKSHIRE")) %>%
  drop_na(District, `Average download speed (Mbit/s)`)

write.csv(performance_with_geo, "../CleanedData/internet_speed/performance.csv")

## plots
# box plots
south_yorkshire_data <- performance %>%
  filter(County == "SOUTH YORKSHIRE") %>%
  drop_na(District, `Average download speed (Mbit/s)`)

box1 = ggplot(south_yorkshire_data, aes(x = District, y = `Average download speed (Mbit/s)`)) +
  geom_boxplot(fill = "tomato", color = "darkred") +
  labs(
    title = "Download Speed Distribution by District - South Yorkshire",
    x = "District",
    y = "Average Download Speed (Mbps)"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


west_yorkshire_data <- performance %>%
  filter(County == "WEST YORKSHIRE") %>%
  drop_na(District, `Average download speed (Mbit/s)`)

box2 = ggplot(west_yorkshire_data, aes(x = District, y = `Average download speed (Mbit/s)`)) +
  geom_boxplot(fill = "steelblue", color = "darkblue") +
  labs(
    title = "Download Speed Distribution by District - West Yorkshire",
    x = "District",
    y = "Average Download Speed (Mbps)"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# barchart
south_yorkshire_town <- performance %>%
  filter(County == "SOUTH YORKSHIRE") %>%
  group_by(Town_City) %>%
  summarise(avg_speed = mean(`Average download speed (Mbit/s)`, na.rm = TRUE)) %>%
  drop_na(Town_City)

# Plot
bar1 = ggplot(south_yorkshire_town, aes(x = reorder(Town_City, -avg_speed), y = avg_speed)) +
  geom_bar(stat = "identity", fill = "coral") +
  labs(
    title = "Average Download Speed by Town - South Yorkshire",
    x = "Town",
    y = "Average Download Speed (Mbps)"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

west_yorkshire_town <- performance %>%
  filter(County == "WEST YORKSHIRE") %>%
  group_by(Town_City) %>%
  summarise(avg_speed = mean(`Average download speed (Mbit/s)`, na.rm = TRUE)) %>%
  drop_na(Town_City)

# Plot
bar2 = ggplot(west_yorkshire_town, aes(x = reorder(Town_City, -avg_speed), y = avg_speed)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  labs(
    title = "Average Download Speed by Town - West Yorkshire",
    x = "Town",
    y = "Average Download Speed (Mbps)"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggsave("../Graphs/Broadband/broadband_boxplot_south.png", plot = box1, width = 10, height = 6, dpi = 300)
ggsave("../Graphs/Broadband/broadband_boxplot_west.png", plot = box2, width = 10, height = 6, dpi = 300)
ggsave("../Graphs/Broadband/broadband_barplot_south.png", plot = bar1, width = 12, height = 7, dpi = 300)
ggsave("../Graphs/Broadband/broadband_barplot_west.png", plot = bar2, width = 12, height = 7, dpi = 300)
