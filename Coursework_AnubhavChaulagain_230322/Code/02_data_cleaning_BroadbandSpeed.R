library(tidyverse)

# Loading the datasets
performance = read_csv("../ObtainedData/internet_speed_dataset/201805_fixed_pc_performance_r03.csv")
coverage = read_csv("../ObtainedData/internet_speed_dataset/201809_fixed_pc_coverage_r01.csv")

## Cleaning performance dataset
# Removing incomplete rows
cleaned_performance = performance %>% drop_na(postcode)

# Removing unnecessary columns
cleaned_performance = select(cleaned_performance, postcode, postcode_space,
                             "Median download speed (Mbit/s)",
                             "Average download speed (Mbit/s)",
                             "Median upload speed (Mbit/s)",
                             "Average upload speed (Mbit/s)",
                             "Average data usage (GB)")

# Keeping data of only West and South Yorkshire
# Filter data according to postcodes
yorkshire_districts <- c(
  # West Yorkshire
  paste0("LS", 1:29),   # LS1 to LS29
  paste0("BD", 1:24),   # BD1 to BD24
  paste0("WF", 1:17),   # WF1 to WF17
  paste0("HD", 1:9),    # HD1 to HD9
  paste0("HX", 1:7),    # HX1 to HX7
  # South Yorkshire
  paste0("S", 1:66),    # S1 to S66
  paste0("DN", 1:12)    # DN1 to DN12
)

extract_postcode <- cleaned_performance %>%
  mutate(
    postcode = toupper(postcode),
    outward_code = str_extract(postcode, "^[A-Z]{1,2}[0-9]{1,2}")
  )

# Filter rows where outward_code is in Yorkshire districts
yorkshire_only_data <- extract_postcode %>%
  filter(outward_code %in% yorkshire_districts)

# Saving the file
write_csv(yorkshire_only_data, "../CleanedData/internet_speed/performance.csv")


## Cleaning BroadbandSpeed dataset
# Renaming col names
coverage <- coverage %>%
  rename(
    postcode_sector = postcode,
    all_premises = `All Premises`,
    all_matched = `All Matched Premises`,
    sfbb_availability = `SFBB availability (% premises)`,
    ufbb_availability = `UFBB availability (% premises)`,
    fttp_availability = `FTTP availability (% premises)`,
    unable_2mb = `% of premises unable to receive 2Mbit/s`,
    unable_5mb = `% of premises unable to receive 5Mbit/s`,
    unable_10mb = `% of premises unable to receive 10Mbit/s`,
    unable_30mb = `% of premises unable to receive 30Mbit/s`,
    unable_uso = `% of premises unable meet USO`,
    decent_fwa = `% of premises able to receive decent broadband from FWA`,
    sfbb_fwa = `% of premises able to receive SFBB from FWA`,
    nga_available = `% of premises able to receive NGA`
  )

# Standarize the postcode sector ( Remove extra spaces )
coverage <- coverage %>%
  mutate(
    postcode_sector = str_trim(postcode_sector),
    postcode_sector = str_replace_all(postcode_sector, "\\s+", " ")  # Remove extra spaces
  )

# Filtering rows with missing values
dim(coverage)
coverage <- coverage %>%
  filter(!is.na(postcode_sector) & !is.na(sfbb_availability))

# Removing duplicates
coverage <- coverage %>%
  distinct(postcode_sector, .keep_all = TRUE)

# Keeping only yorkshire data
yorkshire_districts_coverage <- c(
  paste0("LS", 1:29),   # Leeds area
  paste0("BD", 1:24),   # Bradford area
  paste0("WF", 1:17),   # Wakefield area
  paste0("HD", 1:9),    # Huddersfield
  paste0("HX", 1:7),    # Halifax
  paste0("S", 1:66),    # Sheffield, Rotherham, Barnsley, Doncaster
  paste0("DN", 1:12)    # Doncaster area
)

# Clean the postcode column and extract outward code
coverage_cleaned <- coverage %>%
  mutate(
    postcode_sector = toupper(str_trim(postcode_sector)),  # normalize casing & space
    outward_code = str_extract(postcode_sector, "^[A-Z]{1,2}[0-9]{1,2}")  # e.g., LS8, BD11, S66
  )
 
# Filter only rows that are in defined Yorkshire outward codes
yorkshire_coverage <- coverage_cleaned %>%
  filter(outward_code %in% yorkshire_districts_coverage)

# Saving the file
write_csv(yorkshire_coverage, "../CleanedData/internet_speed/coverage.csv")
