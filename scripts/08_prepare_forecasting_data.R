
# Kerala Solar Forecasting
# Step 8: Prepare one-hour-ahead forecasting data

# Load original dataset
solar_data <- read.csv(
  "data/kerala_district_hourly_2023_2025.csv",
  stringsAsFactors = FALSE
)

# Convert datetime to UTC
solar_data[["datetime"]] <- as.POSIXct(
  solar_data[["datetime"]],
  format = "%Y-%m-%d %H:%M:%S",
  tz = "UTC"
)

# Sort by district and time
solar_data <- solar_data[
  order(solar_data[["district"]], solar_data[["datetime"]]),
]

# Create target: solar radiation one hour later
solar_data[["target_solar_next_hour"]] <- ave(
  solar_data[["solar_radiation_Wm2"]],
  solar_data[["district"]],
  FUN = function(x) c(x[-1], NA)
)

# Save prepared data
write.csv(
  solar_data,
  "data/kerala_solar_forecasting_prepared.csv",
  row.names = FALSE,
  na = ""
)

cat("Forecasting dataset prepared.\n")
cat("Rows:", nrow(solar_data), "\n")
cat(
  "Missing next-hour targets:",
  sum(is.na(solar_data[["target_solar_next_hour"]])),
  "\n"
)
