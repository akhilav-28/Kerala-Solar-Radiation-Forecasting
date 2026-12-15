
# ============================================================
# KERALA SOLAR FORECASTING
# STAGE 17: VERIFY HOURLY GAPS
# ============================================================

cat("====================================================\n")
cat("          HOURLY GAP VERIFICATION\n")
cat("====================================================\n\n")


# ------------------------------------------------------------
# 1. CHECK INPUT FILE
# ------------------------------------------------------------

input_file <- "data/kerala_solar_forecasting_prepared.csv"

output_file <- "output/hourly_gap_verification.csv"

if (!file.exists(input_file)) {
  stop("Prepared forecasting dataset not found: ", input_file)
}

if (!dir.exists("output")) {
  dir.create("output", recursive = TRUE)
}


# ------------------------------------------------------------
# 2. LOAD DATA
# ------------------------------------------------------------

data <- read.csv(
  input_file,
  stringsAsFactors = FALSE
)

cat("Dataset loaded successfully.\n")
cat("Total rows:", nrow(data), "\n")


# ------------------------------------------------------------
# 3. VERIFY REQUIRED COLUMNS
# ------------------------------------------------------------

required_columns <- c(
  "district",
  "datetime"
)

missing_columns <- setdiff(
  required_columns,
  names(data)
)

if (length(missing_columns) > 0) {
  stop(
    "Required columns missing: ",
    paste(missing_columns, collapse = ", ")
  )
}


# ------------------------------------------------------------
# 4. PARSE DATETIME
# ------------------------------------------------------------

raw_datetime <- trimws(
  as.character(data$datetime)
)

date_only <- !is.na(raw_datetime) &
  nchar(raw_datetime) == 10

raw_datetime[date_only] <- paste(
  raw_datetime[date_only],
  "00:00:00"
)

data$datetime <- as.POSIXct(
  raw_datetime,
  format = "%Y-%m-%d %H:%M:%S",
  tz = "UTC"
)

invalid_timestamps <- sum(
  is.na(data$datetime)
)

cat(
  "Invalid timestamps:",
  invalid_timestamps,
  "\n"
)

if (invalid_timestamps > 0) {
  stop("Invalid timestamps found. Verification stopped.")
}

if (anyNA(data$district)) {
  stop("Missing district names found.")
}


# ------------------------------------------------------------
# 5. VERIFY DISTRICT COVERAGE
# ------------------------------------------------------------

expected_districts <- c(
  "Alappuzha",
  "Ernakulam",
  "Idukki",
  "Kannur",
  "Kasaragod",
  "Kollam",
  "Kottayam",
  "Kozhikode",
  "Malappuram",
  "Palakkad",
  "Pathanamthitta",
  "Thiruvananthapuram",
  "Thrissur",
  "Wayanad"
)

districts <- sort(unique(data$district))

missing_districts <- setdiff(
  expected_districts,
  districts
)

unexpected_districts <- setdiff(
  districts,
  expected_districts
)

cat("\n========== DISTRICT COVERAGE ==========\n")

cat("Districts found:", length(districts), "\n")

if (length(missing_districts) > 0 ||
    length(unexpected_districts) > 0) {

  stop(
    "District coverage verification failed.\n",
    "Missing: ",
    paste(missing_districts, collapse = ", "),
    "\nUnexpected: ",
    paste(unexpected_districts, collapse = ", ")
  )
}

cat("All 14 expected districts found: PASSED\n")


# ------------------------------------------------------------
# 6. DISTRICT-WISE HOURLY GAP VERIFICATION
# ------------------------------------------------------------

expected_records <- 26304
expected_hourly_gaps <- 26303

results <- do.call(
  rbind,
  lapply(expected_districts, function(district_name) {

    district_data <- data[
      data$district == district_name,
    ]

    district_data <- district_data[
      order(district_data$datetime),
    ]

    times <- district_data$datetime

    # Difference between consecutive timestamps in seconds

    gaps_seconds <- diff(
      as.numeric(times)
    )

    # Convert seconds into hours

    gaps_hours <- gaps_seconds / 3600

    # Count interval types

    one_hour_gaps <- sum(
      gaps_seconds == 3600
    )

    other_gaps <- sum(
      gaps_seconds != 3600
    )

    duplicate_timestamps <- sum(
      gaps_seconds == 0
    )

    backward_intervals <- sum(
      gaps_seconds < 0
    )

    missing_hour_gaps <- sum(
      gaps_seconds > 3600 &
        gaps_seconds %% 3600 == 0
    )

    irregular_intervals <- sum(
      gaps_seconds > 0 &
        gaps_seconds %% 3600 != 0
    )

    data.frame(
      District = district_name,
      Records = nrow(district_data),
      One_hour_gaps = one_hour_gaps,
      Other_gaps = other_gaps,
      Duplicate_timestamps = duplicate_timestamps,
      Missing_hour_gaps = missing_hour_gaps,
      Irregular_intervals = irregular_intervals,
      Backward_intervals = backward_intervals,
      Expected_records = expected_records,
      Expected_hourly_gaps = expected_hourly_gaps
    )
  })
)


# ------------------------------------------------------------
# 7. PRINT DISTRICT-WISE RESULTS
# ------------------------------------------------------------

cat("\n========== DISTRICT-WISE HOURLY GAP CHECK ==========\n\n")

print(
  results,
  row.names = FALSE
)


# ------------------------------------------------------------
# 8. FINAL VERIFICATION
# ------------------------------------------------------------

cat("\n========== FINAL VERIFICATION ==========\n")

record_check <- all(
  results$Records == expected_records
)

hourly_gap_check <- all(
  results$One_hour_gaps == expected_hourly_gaps
)

other_gap_check <- all(
  results$Other_gaps == 0
)

duplicate_check <- all(
  results$Duplicate_timestamps == 0
)

missing_gap_check <- all(
  results$Missing_hour_gaps == 0
)

irregular_check <- all(
  results$Irregular_intervals == 0
)

backward_check <- all(
  results$Backward_intervals == 0
)

cat(
  "District record count:",
  ifelse(record_check, "PASSED", "FAILED"),
  "\n"
)

cat(
  "One-hour intervals:",
  ifelse(hourly_gap_check, "PASSED", "FAILED"),
  "\n"
)

cat(
  "Other intervals:",
  ifelse(other_gap_check, "PASSED", "FAILED"),
  "\n"
)

cat(
  "Duplicate timestamps:",
  ifelse(duplicate_check, "PASSED", "FAILED"),
  "\n"
)

cat(
  "Missing hourly intervals:",
  ifelse(missing_gap_check, "PASSED", "FAILED"),
  "\n"
)

cat(
  "Irregular intervals:",
  ifelse(irregular_check, "PASSED", "FAILED"),
  "\n"
)

cat(
  "Backward intervals:",
  ifelse(backward_check, "PASSED", "FAILED"),
  "\n"
)


# ------------------------------------------------------------
# 9. SAVE VERIFICATION REPORT
# ------------------------------------------------------------

write.csv(
  results,
  output_file,
  row.names = FALSE
)

cat("\nReport saved successfully:\n")
cat(output_file, "\n")


# ------------------------------------------------------------
# 10. COMPLETION STATUS
# ------------------------------------------------------------

all_checks_passed <- all(
  record_check,
  hourly_gap_check,
  other_gap_check,
  duplicate_check,
  missing_gap_check,
  irregular_check,
  backward_check
)

cat("\n====================================================\n")

if (all_checks_passed) {

  cat("       STAGE 17 VERIFICATION PASSED\n")

} else {

  cat("       STAGE 17 VERIFICATION FAILED\n")

}

cat("====================================================\n")

if (!all_checks_passed) {
  stop("Hourly gap verification failed. Check the results above.")
}
