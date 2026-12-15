
# ============================================================
# KERALA SOLAR FORECASTING
# STAGE 16: VERIFY FORECASTING SETUP (VERSION 2)
# ============================================================

cat("====================================================\n")
cat("       FORECASTING SETUP VERIFICATION\n")
cat("====================================================\n\n")


# ------------------------------------------------------------
# 1. CHECK REQUIRED FILES
# ------------------------------------------------------------

required_files <- c(
  "data/kerala_solar_train.csv",
  "data/kerala_solar_test.csv",
  "data/kerala_solar_forecasting_prepared.csv"
)

missing_files <- required_files[
  !file.exists(required_files)
]

if (length(missing_files) > 0) {
  stop(
    "Required files not found:\n",
    paste(missing_files, collapse = "\n")
  )
}


# ------------------------------------------------------------
# 2. DATETIME PARSING FUNCTION
# ------------------------------------------------------------

parse_datetime <- function(x) {

  x <- trimws(as.character(x))

  date_only <- !is.na(x) & nchar(x) == 10

  x[date_only] <- paste(
    x[date_only],
    "00:00:00"
  )

  as.POSIXct(
    x,
    format = "%Y-%m-%d %H:%M:%S",
    tz = "UTC"
  )
}


# ------------------------------------------------------------
# 3. LOAD TRAINING, TESTING AND PREPARED DATA
# ------------------------------------------------------------

train <- read.csv(
  required_files[1],
  stringsAsFactors = FALSE
)

test <- read.csv(
  required_files[2],
  stringsAsFactors = FALSE
)

prepared <- read.csv(
  required_files[3],
  stringsAsFactors = FALSE
)

required_base_columns <- c(
  "district",
  "datetime",
  "solar_radiation_Wm2"
)

for (column in required_base_columns) {

  if (!column %in% names(train) ||
      !column %in% names(test) ||
      !column %in% names(prepared)) {

    stop("Required column missing: ", column)
  }
}

if (!"target_solar_next_hour" %in% names(prepared)) {
  stop("Target column missing from prepared dataset.")
}

# Convert timestamps

train$datetime <- parse_datetime(train$datetime)
test$datetime <- parse_datetime(test$datetime)
prepared$datetime <- parse_datetime(prepared$datetime)

if (anyNA(train$datetime) ||
    anyNA(test$datetime) ||
    anyNA(prepared$datetime)) {

  stop("Missing or invalid timestamps found.")
}

if (anyNA(train$district) ||
    anyNA(test$district) ||
    anyNA(prepared$district)) {

  stop("Missing district names found.")
}

cat("All required datasets loaded successfully.\n")


# ------------------------------------------------------------
# 4. OVERALL TRAINING AND TESTING INFORMATION
# ------------------------------------------------------------

cat("\n========== TRAINING DATA ==========\n")

cat("Rows:", nrow(train), "\n")
cat("Start:", as.character(min(train$datetime)), "\n")
cat("End:", as.character(max(train$datetime)), "\n")

cat("\n========== TESTING DATA ==========\n")

cat("Rows:", nrow(test), "\n")
cat("Start:", as.character(min(test$datetime)), "\n")
cat("End:", as.character(max(test$datetime)), "\n")


# ------------------------------------------------------------
# 5. VERIFY STAGE 10 ROW COUNTS
# ------------------------------------------------------------

expected_train_rows <- 270032
expected_test_rows <- 67522

if (nrow(train) != expected_train_rows) {

  stop(
    "Training row count mismatch. Expected ",
    expected_train_rows,
    ", found ", nrow(train),
    ". Check Stage 10."
  )
}

if (nrow(test) != expected_test_rows) {

  stop(
    "Testing row count mismatch. Expected ",
    expected_test_rows,
    ", found ", nrow(test),
    ". Check Stage 10."
  )
}

cat("\nStage 10 row-count verification: PASSED\n")


# ------------------------------------------------------------
# 6. DISTRICT COVERAGE VERIFICATION
# ------------------------------------------------------------

cat("\n========== DISTRICT COVERAGE CHECK ==========\n")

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

train_districts <- sort(unique(train$district))
test_districts <- sort(unique(test$district))

if (!setequal(train_districts, expected_districts)) {
  stop("Training district coverage verification failed.")
}

if (!setequal(test_districts, expected_districts)) {
  stop("Testing district coverage verification failed.")
}

cat("Training districts:", length(train_districts), "\n")
cat("Testing districts:", length(test_districts), "\n")
cat("All 14 districts found: PASSED\n")


# ------------------------------------------------------------
# 7. DISTRICT-WISE CHRONOLOGICAL CHECK
# ------------------------------------------------------------

cat("\n========== DISTRICT-WISE CHRONOLOGICAL CHECK ==========\n")

for (d in expected_districts) {

  tr <- train[train$district == d, ]
  te <- test[test$district == d, ]

  if (nrow(tr) == 0 || nrow(te) == 0) {
    stop("Missing training or testing records for: ", d)
  }

  train_end <- max(tr$datetime)
  test_start <- min(te$datetime)

  correct_order <- test_start > train_end

  cat(
    d,
    "| Train ends:", as.character(train_end),
    "| Test starts:", as.character(test_start),
    "| Correct order:", correct_order,
    "\n"
  )

  if (!correct_order) {
    stop("Chronological order failed for district: ", d)
  }
}

cat("\nChronological verification: PASSED\n")


# ------------------------------------------------------------
# 8. TARGET VARIABLE VERIFICATION
# ------------------------------------------------------------

cat("\n========== TARGET VARIABLE CHECK ==========\n")

prepared <- prepared[
  order(prepared$district, prepared$datetime),
]

for (d in expected_districts) {

  district_data <- prepared[
    prepared$district == d,
  ]

  n <- nrow(district_data)

  if (n < 2) {
    stop("Not enough records for target verification: ", d)
  }

  current_target <- district_data$target_solar_next_hour[-n]

  next_solar <- district_data$solar_radiation_Wm2[-1]

  current_time <- district_data$datetime[-n]

  next_time <- district_data$datetime[-1]

  valid_target <- !is.na(current_target) &
    !is.na(next_solar) &
    is.finite(current_target) &
    is.finite(next_solar)

  if (!any(valid_target)) {
    stop("No valid target records for district: ", d)
  }

  # Check target equals next actual solar radiation

  target_difference <- abs(
    current_target[valid_target] -
      next_solar[valid_target]
  )

  target_matches <- all(
    target_difference < 1e-8
  )

  # Check next timestamp is exactly one hour later

  time_difference <- as.numeric(
    difftime(
      next_time[valid_target],
      current_time[valid_target],
      units = "secs"
    )
  )

  one_hour_difference <- all(
    time_difference == 3600
  )

  cat(
    d,
    "| Valid targets:", sum(valid_target),
    "| Target matches:", target_matches,
    "| One-hour interval:", one_hour_difference,
    "\n"
  )

  if (!target_matches) {
    stop("Target verification failed for district: ", d)
  }

  if (!one_hour_difference) {
    stop("One-hour timestamp verification failed for district: ", d)
  }
}

cat("\nTarget verification: PASSED\n")


# ------------------------------------------------------------
# 9. DEFINE MODEL FEATURES AND TARGET
# ------------------------------------------------------------

features <- c(
  "solar_radiation_Wm2",
  "temperature_C",
  "dewpoint_C",
  "rainfall_mm",
  "wind_u_ms",
  "wind_v_ms",
  "wind_speed_ms",
  "hour_sin",
  "hour_cos",
  "day_sin",
  "day_cos"
)

target <- "target_solar_next_hour"

required_model_columns <- c(
  features,
  target
)


# ------------------------------------------------------------
# 10. CREATE CYCLICAL TIME FEATURES
# ------------------------------------------------------------

add_time_features <- function(data) {

  dt <- parse_datetime(data$datetime)

  hour <- as.integer(format(dt, "%H"))
  day <- as.integer(format(dt, "%j"))

  data$hour_sin <- sin(2 * pi * hour / 24)
  data$hour_cos <- cos(2 * pi * hour / 24)

  data$day_sin <- sin(2 * pi * day / 365.25)
  data$day_cos <- cos(2 * pi * day / 365.25)

  return(data)
}

# Create features BEFORE checking model columns

train_data <- add_time_features(train)
test_data <- add_time_features(test)

cat("\nCyclical time features created successfully.\n")


# ------------------------------------------------------------
# 11. VERIFY REQUIRED MODEL COLUMNS
# ------------------------------------------------------------

missing_train <- setdiff(
  required_model_columns,
  names(train_data)
)

missing_test <- setdiff(
  required_model_columns,
  names(test_data)
)

if (length(missing_train) > 0 ||
    length(missing_test) > 0) {

  stop(
    "Required model columns missing.\n",
    "Training: ",
    paste(missing_train, collapse = ", "),
    "\nTesting: ",
    paste(missing_test, collapse = ", ")
  )
}

cat("All required model features verified: PASSED\n")


# ------------------------------------------------------------
# 12. COMPLETE ROW VERIFICATION
# ------------------------------------------------------------

cat("\n========== COMPLETE ROW VERIFICATION ==========\n")

check_complete_rows <- function(data, columns) {

  complete <- complete.cases(
    data[, columns, drop = FALSE]
  )

  for (column in columns) {

    values <- suppressWarnings(
      as.numeric(data[[column]])
    )

    complete <- complete & is.finite(values)
  }

  return(complete)
}

train_complete <- check_complete_rows(
  train_data,
  required_model_columns
)

test_complete <- check_complete_rows(
  test_data,
  required_model_columns
)


# ------------------------------------------------------------
# 13. TRAINING DATA RESULTS
# ------------------------------------------------------------

cat("\nTRAINING DATA\n")

cat(
  "Rows before filtering:",
  nrow(train_data),
  "\n"
)

cat(
  "Complete training rows:",
  sum(train_complete),
  "\n"
)

cat(
  "Rows with missing/invalid values:",
  sum(!train_complete),
  "\n"
)


# ------------------------------------------------------------
# 14. TESTING DATA RESULTS
# ------------------------------------------------------------

cat("\nTESTING DATA\n")

cat(
  "Rows before filtering:",
  nrow(test_data),
  "\n"
)

cat(
  "Complete testing rows:",
  sum(test_complete),
  "\n"
)

cat(
  "Rows with missing/invalid values:",
  sum(!test_complete),
  "\n"
)


# ------------------------------------------------------------
# 15. FINAL VERIFICATION SUMMARY
# ------------------------------------------------------------

cat("\n====================================================\n")
cat("          VERIFICATION COMPLETED\n")
cat("====================================================\n")

cat(
  "Training dataset rows:",
  nrow(train_data),
  "\n"
)

cat(
  "Testing dataset rows:",
  nrow(test_data),
  "\n"
)

cat(
  "Complete training rows:",
  sum(train_complete),
  "\n"
)

cat(
  "Complete testing rows:",
  sum(test_complete),
  "\n"
)

cat(
  "Districts verified:",
  length(expected_districts),
  "\n"
)

cat("Chronological verification: PASSED\n")
cat("Target verification: PASSED\n")
cat("One-hour interval verification: PASSED\n")
cat("Model feature verification: PASSED\n")

cat("\nNote: This script only verifies the datasets.\n")
cat("It does not modify or filter the original files.\n")

cat("====================================================\n")
