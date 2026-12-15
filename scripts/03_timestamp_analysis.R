
# ============================================================
# PROJECT: KERALA SOLAR RADIATION FORECASTING
# SCRIPT: 03_timestamp_analysis.R
# PURPOSE: Investigate missing values and timestamps
# ============================================================

# STEP 1: Load the original dataset
# We use the original data so no cleaning changes affect
# our investigation.

data <- read.csv(
  "data/kerala_district_hourly_2023_2025.csv",
  stringsAsFactors = FALSE
)

# STEP 2: Convert datetime into an R date-time object
# This lets us extract the date and hour separately.

data$datetime <- as.POSIXct(
  data$datetime,
  tz = "UTC"
)

# STEP 3: Extract the date and hour
# We use these values to identify the missing records.

data$date <- format(data$datetime, "%Y-%m-%d")
data$hour <- as.integer(format(data$datetime, "%H"))

# STEP 4: Display actual timestamps for missing records
# This confirms whether they occur at midnight.

missing_rows <- data[
  is.na(data$solar_radiation_Wm2) |
    is.na(data$rainfall_mm),
]

cat("\n--- ACTUAL MISSING TIMESTAMPS ---\n")

print(
  head(
    format(missing_rows$datetime, "%Y-%m-%d %H:%M:%S"),
    20
  )
)

# STEP 5: Count missing records by hour
# This checks whether hour 00 is the only affected hour.

cat("\n--- MISSING RECORDS BY HOUR ---\n")
print(table(missing_rows$hour, useNA = "ifany"))

# STEP 6: Count records per district
# Each district should have the expected number of records
# for the dataset's intended time resolution.

cat("\n--- TOTAL RECORDS BY DISTRICT ---\n")
print(table(data$district))

# STEP 7: Count records per date for one district
# We check the first few dates to understand whether
# the data contains hourly records or daily records.

first_district <- unique(data$district)[1]

cat("\n--- RECORDS PER DATE FOR", first_district, "---\n")

records_per_date <- table(
  data$date[data$district == first_district]
)

print(head(records_per_date, 10))

# STEP 8: Display the missing-value pattern by year
# This helps verify whether the problem occurs throughout
# the full dataset period.

missing_rows$year <- format(
  missing_rows$datetime,
  "%Y"
)

cat("\n--- MISSING RECORDS BY YEAR ---\n")
print(table(missing_rows$year))

# STEP 9: Finish the analysis

cat("\nTimestamp analysis completed.\n")
cat("No data has been changed.\n")
