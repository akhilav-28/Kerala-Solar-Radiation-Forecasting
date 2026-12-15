
# ============================================================
# PROJECT: KERALA SOLAR RADIATION FORECASTING
# SCRIPT: 02_missing_value_analysis.R
# PURPOSE: Investigate missing values before treating them
# ============================================================


# STEP 1: Clear the R environment
# Remove previously stored objects from memory.

rm(list = ls())


# STEP 2: Load the original dataset
# We use the original dataset to investigate missing values.
# We do not fill or delete any values in this script.

data <- read.csv(
  "data/kerala_district_hourly_2023_2025.csv",
  stringsAsFactors = FALSE
)


# STEP 3: Convert datetime to a date-time format
# This allows us to extract dates and hours.
# If conversion fails, we will see missing datetime values.

data$datetime <- as.POSIXct(
  data$datetime,
  tz = "UTC"
)


# STEP 4: Display the total number of missing values
# This counts missing values in every column.

cat("\n============================================\n")
cat(" MISSING VALUE ANALYSIS\n")
cat("============================================\n")

cat("\n--- MISSING VALUES BY COLUMN ---\n")
print(colSums(is.na(data)))


# STEP 5: Count missing solar radiation values
# We count how many records have no solar radiation value.

solar_missing <- is.na(data$solar_radiation_Wm2)

cat("\n--- SOLAR RADIATION ---\n")
cat("Missing records:", sum(solar_missing), "\n")
cat(
  "Percentage missing:",
  round(mean(solar_missing) * 100, 2),
  "%\n"
)


# STEP 6: Count missing rainfall values
# We count how many records have no rainfall value.

rainfall_missing <- is.na(data$rainfall_mm)

cat("\n--- RAINFALL ---\n")
cat("Missing records:", sum(rainfall_missing), "\n")
cat(
  "Percentage missing:",
  round(mean(rainfall_missing) * 100, 2),
  "%\n"
)


# STEP 7: Check whether both variables are missing together
# This tells us whether the same records are missing
# both solar radiation and rainfall.

both_missing <- solar_missing & rainfall_missing

cat("\n--- MISSING VALUES IN BOTH VARIABLES ---\n")
cat("Both missing:", sum(both_missing), "\n")
cat(
  "Solar missing but rainfall present:",
  sum(solar_missing & !rainfall_missing),
  "\n"
)
cat(
  "Rainfall missing but solar present:",
  sum(rainfall_missing & !solar_missing),
  "\n"
)


# STEP 8: Find the hours when values are missing
# We examine the hour of each missing observation.
# This helps us check whether missing values are
# concentrated at midnight or occur throughout the day.

missing_hour_data <- data.frame(
  hour = as.integer(format(data$datetime, "%H")),
  solar_missing = solar_missing,
  rainfall_missing = rainfall_missing
)

cat("\n--- MISSING SOLAR VALUES BY HOUR ---\n")
print(
  table(
    missing_hour_data$hour[missing_hour_data$solar_missing],
    useNA = "ifany"
  )
)

cat("\n--- MISSING RAINFALL VALUES BY HOUR ---\n")
print(
  table(
    missing_hour_data$hour[missing_hour_data$rainfall_missing],
    useNA = "ifany"
  )
)


# STEP 9: Check missing values by district
# This shows whether some districts have more missing
# records than others.

cat("\n--- MISSING VALUES BY DISTRICT ---\n")

if ("district" %in% names(data)) {

  district_missing <- aggregate(
    cbind(
      solar_missing = as.integer(solar_missing),
      rainfall_missing = as.integer(rainfall_missing)
    ),
    by = list(district = data$district),
    FUN = sum
  )

  print(district_missing)

} else {

  cat("District column not found.\n")

}


# STEP 10: Display examples of missing records
# We show only the first 20 records with either
# solar radiation or rainfall missing.
# This helps us inspect dates and values without
# printing the entire dataset.

missing_records <- data[
  solar_missing | rainfall_missing,
  ,
  drop = FALSE
]

cat("\n--- FIRST 20 RECORDS WITH MISSING VALUES ---\n")
print(head(missing_records, 20), row.names = FALSE)


# STEP 11: Save the analysis report
# We save the records containing missing values separately.
# This does not change the original or cleaned dataset.

if (!dir.exists("output")) {
  dir.create("output")
}

write.csv(
  missing_records,
  "output/missing_value_records.csv",
  row.names = FALSE,
  na = ""
)


# STEP 12: Finish the analysis

cat("\n============================================\n")
cat(" MISSING VALUE ANALYSIS COMPLETED\n")
cat(" No missing values were filled or deleted.\n")
cat(" Report saved to output/missing_value_records.csv\n")
cat("============================================\n")
