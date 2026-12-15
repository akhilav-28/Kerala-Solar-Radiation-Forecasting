
# ============================================================
# KERALA SOLAR FORECASTING
# STAGE 18: VERIFY ONE-HOUR FORECAST TARGET
# ============================================================

cat("====================================================\n")
cat("       ONE-HOUR TARGET VERIFICATION\n")
cat("====================================================\n\n")


# ------------------------------------------------------------
# 1. CHECK AND LOAD DATA
# ------------------------------------------------------------

input_file <- "data/kerala_solar_forecasting_prepared.csv"
output_file <- "output/target_hour_verification.csv"

if (!file.exists(input_file)) {
  stop("Prepared forecasting dataset not found.")
}

if (!dir.exists("output")) {
  dir.create("output", recursive = TRUE)
}

data <- read.csv(
  input_file,
  stringsAsFactors = FALSE
)

cat("Dataset loaded successfully.\n")
cat("Total rows:", nrow(data), "\n")


# ------------------------------------------------------------
# 2. VERIFY REQUIRED COLUMNS
# ------------------------------------------------------------

required_columns <- c(
  "district",
  "datetime",
  "solar_radiation_Wm2",
  "target_solar_next_hour"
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
# 3. PARSE DATETIME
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
  stop("Invalid timestamps detected.")
}

if (anyNA(data$district)) {
  stop("Missing district names detected.")
}


# ------------------------------------------------------------
# 4. VERIFY DISTRICT COVERAGE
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

if (!setequal(districts, expected_districts)) {
  stop("District coverage verification failed.")
}

cat("All 14 districts found: PASSED\n")


# ------------------------------------------------------------
# 5. SORT DATA CHRONOLOGICALLY
# ------------------------------------------------------------

data <- data[
  order(data$district, data$datetime),
]


# ------------------------------------------------------------
# 6. VERIFY NEXT-HOUR TARGET FOR EACH DISTRICT
# ------------------------------------------------------------

tolerance <- 1e-8

results <- do.call(
  rbind,
  lapply(expected_districts, function(d) {

    district_data <- data[
      data$district == d,
    ]

    current_time <- district_data$datetime

    current_solar <- district_data$solar_radiation_Wm2

    target <- district_data$target_solar_next_hour

    # Next record's timestamp

    next_time <- c(
      current_time[-1],
      as.POSIXct(NA, tz = "UTC")
    )

    # Next record's actual solar radiation

    next_solar <- c(
      current_solar[-1],
      NA_real_
    )

    # Check whether the next timestamp is exactly one hour later

    time_difference <- as.numeric(
      difftime(
        next_time,
        current_time,
        units = "hours"
      )
    )

    valid <- !is.na(target) &
      is.finite(target) &
      !is.na(next_solar) &
      is.finite(next_solar) &
      !is.na(time_difference) &
      time_difference == 1

    # Compare target and next-hour actual solar radiation

    matches <- abs(
      target[valid] - next_solar[valid]
    ) <= tolerance

    data.frame(
      District = d,
      Total_records = nrow(district_data),
      Checked_rows = sum(valid),
      Matching_targets = sum(matches),
      Mismatched_targets = sum(!matches),
      Unchecked_rows = sum(!valid)
    )
  })
)


# ------------------------------------------------------------
# 7. DISPLAY DISTRICT-WISE RESULTS
# ------------------------------------------------------------

cat("\n========== DISTRICT-WISE TARGET VERIFICATION ==========\n\n")

print(
  results,
  row.names = FALSE
)


# ------------------------------------------------------------
# 8. FINAL VERIFICATION
# ------------------------------------------------------------

cat("\n========== FINAL VERIFICATION ==========\n")

record_check <- all(
  results$Total_records == 26304
)

checked_rows_check <- all(
  results$Checked_rows == 25208
)

matching_check <- all(
  results$Mismatched_targets == 0
)

unchecked_check <- all(
  results$Unchecked_rows == 1096
)

cat(
  "District record counts:",
  ifelse(record_check, "PASSED", "FAILED"),
  "\n"
)

cat(
  "Valid target rows:",
  ifelse(checked_rows_check, "PASSED", "FAILED"),
  "\n"
)

cat(
  "Target matches:",
  ifelse(matching_check, "PASSED", "FAILED"),
  "\n"
)

cat(
  "Unchecked rows:",
  ifelse(unchecked_check, "PASSED", "FAILED"),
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
  checked_rows_check,
  matching_check,
  unchecked_check
)

cat("\n====================================================\n")

if (all_checks_passed) {

  cat("       STAGE 18 VERIFICATION PASSED\n")

} else {

  cat("       STAGE 18 VERIFICATION FAILED\n")

}

cat("====================================================\n")

if (!all_checks_passed) {
  stop("Target verification failed. Check the results.")
}
