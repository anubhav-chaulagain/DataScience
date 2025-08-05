library(tidyverse)
cleanHousePrices = read_csv("../CleanedData/cleanHousePrices.csv")

options(scipen=1000)

# Line graph data
line_data <- cleanHousePrices %>%
  filter(Year %in% 2021:2024, County %in% c("WEST YORKSHIRE", "SOUTH YORKSHIRE")) %>%
  group_by(County, Year, District) %>%
  summarise(avg_price = mean(Price, na.rm = TRUE), .groups = "drop")

# Line plot
line_plot = ggplot(line_data, aes(x = Year, y = avg_price, color = County)) +
  geom_line() +
  facet_wrap(~District) +
  labs(
    title = "Average House Prices (2021–2024) by District",
    y = "Average Price",
    x = "Year"
  ) +
  theme_minimal()

# Bar chart data
bar_data <- cleanHousePrices %>%
  filter(Year == 2023, County %in% c("WEST YORKSHIRE", "SOUTH YORKSHIRE")) %>%
  group_by(County, District) %>%
  summarise(avg_price = mean(Price, na.rm = TRUE), .groups = "drop")

# Bar chart
bar_plot = ggplot(bar_data, aes(x = reorder(District, -avg_price), y = avg_price, fill = County)) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(
    title = "Average House Prices in 2023 by District",
    y = "Average Price",
    x = "District"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


# Filter data
box_data <- cleanHousePrices %>%
  filter(County %in% c("WEST YORKSHIRE", "SOUTH YORKSHIRE"))

# Boxplots for each county
box_plot = ggplot(box_data, aes(x = District, y = Price)) +
  geom_boxplot(fill = "skyblue") +
  facet_wrap(~County, scales = "free_x") +
  coord_cartesian(ylim = c(0, 600000)) +  # Adjust upper limit as needed
  labs(
    title = "Distribution of House Prices by District (Boxplot)",
    y = "Price",
    x = "District"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


#Saving
ggsave("../Graphs/House/house_lineGraph.png", plot = line_plot, width = 10, height = 6, dpi = 300)
ggsave("../Graphs/House/house_barplot.png", plot = bar_plot, width = 10, height = 6, dpi = 300)
ggsave("../Graphs/House/house_boxplot.png", plot = box_plot, width = 12, height = 7, dpi = 300)
