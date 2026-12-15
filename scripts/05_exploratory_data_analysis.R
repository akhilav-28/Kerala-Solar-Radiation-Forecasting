
# Kerala Solar Forecasting
# Step 1: Exploratory Data Analysis

# Load the development dataset
solar_data <- read.csv(
  "data/kerala_district_hourly_2023_2025.csv"
)

# Convert datetime to date-time format
solar_data$datetime <- as.POSIXct(
  solar_data$datetime,
  format = "%Y-%m-%d %H:%M:%S",
  tz = "UTC"
)

# Summary of solar radiation
cat("--- Solar Radiation Summary ---\n")
print(summary(solar_data$solar_radiation_Wm2))

# Summary of temperature
cat("\n--- Temperature Summary ---\n")
print(summary(solar_data$temperature_C))

# Number of records per district
cat("\n--- Records per District ---\n")
print(table(solar_data$district))

# Average solar radiation by district
cat("\n--- Average Solar Radiation by District ---\n")
district_summary <- aggregate(
  solar_radiation_Wm2 ~ district,
  data = solar_data,
  FUN = mean
)

print(district_summary)
