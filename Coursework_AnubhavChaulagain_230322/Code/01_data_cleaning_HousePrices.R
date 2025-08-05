library(tidyverse)

# Loading House Pricing datasets
housePricing2022 = read_csv("../ObtainedData/price_paid_datasets/pp-2022.csv")
housePricing2023 = read_csv("../ObtainedData/price_paid_datasets/pp-2023.csv")
housePricing2024 = read_csv("../ObtainedData/price_paid_datasets/pp-2024.csv")

# Changing column names
colnames(housePricing2022) = c(
  "Transaction_ID", "Price", "Date_of_Transfer", "Postcode", "Property_Type",
  "Old_New", "Duration", "PAON", "SAON", "Street", "Locality",
  "Town_City", "District", "County", "PPD_Category_Type", "Record_Status"
)
colnames(housePricing2023) = c(
  "Transaction_ID", "Price", "Date_of_Transfer", "Postcode", "Property_Type",
  "Old_New", "Duration", "PAON", "SAON", "Street", "Locality",
  "Town_City", "District", "County", "PPD_Category_Type", "Record_Status"
)
colnames(housePricing2024) = c(
  "Transaction_ID", "Price", "Date_of_Transfer", "Postcode", "Property_Type",
  "Old_New", "Duration", "PAON", "SAON", "Street", "Locality",
  "Town_City", "District", "County", "PPD_Category_Type", "Record_Status"
)

# checking dimensions
dim(housePricing2022)
dim(housePricing2023)
dim(housePricing2024)

# Keeping only dataset for West Yorkshire and South Yorkshire
housePrice2022OnlyYorkshire = filter(housePricing2022, County=="WEST YORKSHIRE" | County=="SOUTH YORKSHIRE")
housePrice2023OnlyYorkshire = filter(housePricing2023, County=="WEST YORKSHIRE" | County=="SOUTH YORKSHIRE")
housePrice2024OnlyYorkshire = filter(housePricing2024, County=="WEST YORKSHIRE" | County=="SOUTH YORKSHIRE")

# Removing rows with missing price or postal codes
housePrice2022OnlyYorkshire = drop_na(housePrice2022OnlyYorkshire, Price, Postcode)
housePrice2023OnlyYorkshire = drop_na(housePrice2023OnlyYorkshire, Price, Postcode)
housePrice2024OnlyYorkshire = drop_na(housePrice2024OnlyYorkshire, Price, Postcode)

# Standarizing categorical fields ( Changing values of some fields)
housePrice2022OnlyYorkshire = housePrice2022OnlyYorkshire %>% 
  mutate(
    Property_Type = recode(Property_Type,
                           "D" = "Detached",
                           "S" = "Semi-Detached",
                           "T" = "Terraced",
                           "F" = "Flat/Maisonette",
                           "O" = "Other"),
    Old_New = recode(Old_New,
                     "N" = "Old",
                     "Y" = "New"),
    Duration = recode(Duration,
                      "F" = "Freehold",
                      "L" = "Leasehold")
  )
housePrice2023OnlyYorkshire = housePrice2023OnlyYorkshire %>% 
  mutate(
    Property_Type = recode(Property_Type,
                           "D" = "Detached",
                           "S" = "Semi-Detached",
                           "T" = "Terraced",
                           "F" = "Flat/Maisonette",
                           "O" = "Other"),
    Old_New = recode(Old_New,
                     "N" = "Old",
                     "Y" = "New"),
    Duration = recode(Duration,
                      "F" = "Freehold",
                      "L" = "Leasehold")
  )
housePrice2024OnlyYorkshire = housePrice2024OnlyYorkshire %>% 
  mutate(
    Property_Type = recode(Property_Type,
                           "D" = "Detached",
                           "S" = "Semi-Detached",
                           "T" = "Terraced",
                           "F" = "Flat/Maisonette",
                           "O" = "Other"),
    Old_New = recode(Old_New,
                     "N" = "Old",
                     "Y" = "New"),
    Duration = recode(Duration,
                      "F" = "Freehold",
                      "L" = "Leasehold")
  )

# Removing unnecessary columns
housePrice2022OnlyYorkshire = select(housePrice2022OnlyYorkshire ,-Transaction_ID, -SAON, -Locality, -Record_Status, -PPD_Category_Type)
housePrice2023OnlyYorkshire = select(housePrice2023OnlyYorkshire ,-Transaction_ID, -SAON, -Locality, -Record_Status, -PPD_Category_Type)
housePrice2024OnlyYorkshire = select(housePrice2024OnlyYorkshire ,-Transaction_ID, -SAON, -Locality, -Record_Status, -PPD_Category_Type)

# Merging data of every year
allYorkshirePrices = bind_rows(
  housePrice2022OnlyYorkshire %>% mutate(Year = 2022),
  housePrice2023OnlyYorkshire %>% mutate(Year = 2023),
  housePrice2024OnlyYorkshire %>% mutate(Year = 2024)
)

# Saving
write_csv(allYorkshirePrices, "../CleanedData/all_yorkshire_prices_2022_2024.csv")

population = read_csv("../ObtainedData/Population2011_1656567141570.csv")
View(population)
