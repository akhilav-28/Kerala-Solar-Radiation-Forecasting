
# ============================================================
# KERALA SOLAR FORECASTING
# STAGE 20: DAYTIME AND NIGHTTIME VALIDATION
# Models: Linear Regression, Random Forest, XGBoost
# Metrics: MAE, MSE, RMSE, R-squared
# ============================================================

cat("====================================================\n")
cat("      DAYTIME AND NIGHTTIME VALIDATION\n")
cat("====================================================\n\n")


# ------------------------------------------------------------
# 1. LOAD PREDICTIONS
# ------------------------------------------------------------

input_file <- "output/forecasting_predictions_v2.csv"

if (!file.exists(input_file)) {
  stop("Prediction file not found: ", input_file)
}

if (!dir.exists("output")) {
  dir.create("output", recursive = TRUE)
}

predictions <- read.csv(
  input_file,
  stringsAsFactors = FALSE
)

cat("Prediction dataset loaded successfully.\n")
cat("Total rows:", nrow(predictions), "\n")


# ------------------------------------------------------------
# 2. VALIDATE REQUIRED COLUMNS
# ------------------------------------------------------------

required_columns <- c(
  "datetime",
  "district",
  "actual",
  "linear_prediction",
  "random_forest_prediction",
  "xgboost_prediction"
)

missing_columns <- setdiff(
  required_columns,
  names(predictions)
)

if (length(missing_columns) > 0) {
  stop(
    "Missing columns: ",
    paste(missing_columns, collapse = ", ")
  )
}


# ------------------------------------------------------------
# 3. VERIFY DISTRICT COVERAGE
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

districts <- sort(unique(predictions$district))

if (!setequal(districts, expected_districts)) {
  stop("Prediction dataset does not contain exactly the expected 14 districts.")
}

cat("All 14 districts found: PASSED\n")


# ------------------------------------------------------------
# 4. CONVERT DATA TYPES
# ------------------------------------------------------------

numeric_columns <- c(
  "actual",
  "linear_prediction",
  "random_forest_prediction",
  "xgboost_prediction"
)

for (column in numeric_columns) {

  predictions[[column]] <- suppressWarnings(
    as.numeric(predictions[[column]])
  )

}

raw_datetime <- trimws(
  as.character(predictions$datetime)
)

date_only <- !is.na(raw_datetime) &
  nchar(raw_datetime) == 10

raw_datetime[date_only] <- paste(
  raw_datetime[date_only],
  "00:00:00"
)

predictions$datetime <- as.POSIXct(
  raw_datetime,
  format = "%Y-%m-%d %H:%M:%S",
  tz = "UTC"
)

if (anyNA(predictions$datetime)) {
  stop("Invalid timestamps found in prediction dataset.")
}

if (anyNA(predictions$district)) {
  stop("Missing district names found.")
}


# ------------------------------------------------------------
# 5. DETERMINE TARGET HOUR IN IST
# ------------------------------------------------------------

# Predictions correspond to the next hour.
target_time <- predictions$datetime + 3600

# Convert UTC to IST (UTC + 5 hours 30 minutes).
target_time_ist <- target_time + 5.5 * 3600

target_hour_ist <- as.integer(
  format(
    target_time_ist,
    "%H",
    tz = "UTC"
  )
)

# Approximate classification:
# Daytime: 06:00 to 17:59 IST
# Nighttime: 18:00 to 05:59 IST

predictions$Period <- ifelse(
  target_hour_ist >= 6 & target_hour_ist < 18,
  "Daytime",
  "Nighttime"
)

cat("\n========== PERIOD SAMPLE COUNTS ==========\n")

print(
  table(predictions$Period)
)


# ------------------------------------------------------------
# 6. DEFINE MODEL COLUMNS
# ------------------------------------------------------------

model_columns <- c(
  "Linear Regression" = "linear_prediction",
  "Random Forest" = "random_forest_prediction",
  "XGBoost" = "xgboost_prediction"
)


# ------------------------------------------------------------
# 7. DEFINE COMMON-SAMPLE METRICS
# ------------------------------------------------------------

calculate_metrics <- function(data) {

  # Retain only observations where actual and all three
  # model predictions are finite.

  valid <- complete.cases(
    data[, c(
      "actual",
      "linear_prediction",
      "random_forest_prediction",
      "xgboost_prediction"
    )]
  )

  for (column in c(
    "actual",
    "linear_prediction",
    "random_forest_prediction",
    "xgboost_prediction"
  )) {
    valid <- valid & is.finite(data[[column]])
  }

  common_data <- data[valid, ]

  sample_count <- nrow(common_data)

  if (sample_count == 0) {
    return(list(
      metrics = data.frame(
        Model = character(),
        Samples = integer(),
        MAE = numeric(),
        MSE = numeric(),
        RMSE = numeric(),
        R_squared = numeric()
      ),
      samples = 0
    ))
  }

  actual <- common_data$actual

  ss_total <- sum(
    (actual - mean(actual))^2
  )

  model_results <- lapply(
    names(model_columns),
    function(model_name) {

      column_name <- model_columns[[model_name]]

      predicted <- common_data[[column_name]]

      errors <- actual - predicted

      mae <- mean(abs(errors))
      mse <- mean(errors^2)
      rmse <- sqrt(mse)

      r_squared <- if (
        sample_count > 1 && ss_total > 0
      ) {
        1 - sum(errors^2) / ss_total
      } else {
        NA_real_
      }

      data.frame(
        Model = model_name,
        Samples = sample_count,
        MAE = mae,
        MSE = mse,
        RMSE = rmse,
        R_squared = r_squared
      )
    }
  )

  list(
    metrics = do.call(rbind, model_results),
    samples = sample_count
  )
}


# ------------------------------------------------------------
# 8. OVERALL DAYTIME AND NIGHTTIME EVALUATION
# ------------------------------------------------------------

overall_results <- list()
index <- 1

for (period_name in c("Daytime", "Nighttime")) {

  period_data <- predictions[
    predictions$Period == period_name,
  ]

  evaluation <- calculate_metrics(period_data)

  metrics <- evaluation$metrics

  if (nrow(metrics) == 0) {
    stop("No valid common samples for ", period_name)
  }

  metrics$Period <- period_name

  overall_results[[index]] <- metrics

  index <- index + 1
}

overall_results <- do.call(
  rbind,
  overall_results
)

overall_results <- overall_results[, c(
  "Period",
  "Model",
  "Samples",
  "MAE",
  "MSE",
  "RMSE",
  "R_squared"
)]


# ------------------------------------------------------------
# 9. DISTRICT-WISE DAYTIME AND NIGHTTIME EVALUATION
# ------------------------------------------------------------

district_results <- list()
index <- 1

for (district_name in expected_districts) {

  for (period_name in c("Daytime", "Nighttime")) {

    subset_data <- predictions[
      predictions$district == district_name &
        predictions$Period == period_name,
    ]

    evaluation <- calculate_metrics(subset_data)

    metrics <- evaluation$metrics

    if (nrow(metrics) == 0) {
      stop(
        "No valid common samples for ",
        district_name,
        " - ",
        period_name
      )
    }

    metrics$District <- district_name
    metrics$Period <- period_name

    district_results[[index]] <- metrics

    index <- index + 1
  }
}

district_results <- do.call(
  rbind,
  district_results
)

district_results <- district_results[, c(
  "District",
  "Period",
  "Model",
  "Samples",
  "MAE",
  "MSE",
  "RMSE",
  "R_squared"
)]


# ------------------------------------------------------------
# 10. VERIFY COMMON SAMPLE COUNTS
# ------------------------------------------------------------

cat("\n========== COMMON SAMPLE VERIFICATION ==========\n")

overall_sample_check <- all(
  tapply(
    overall_results$Samples,
    overall_results$Period,
    function(x) length(unique(x)) == 1
  )
)

district_sample_check <- all(
  tapply(
    district_results$Samples,
    interaction(
      district_results$District,
      district_results$Period
    ),
    function(x) length(unique(x)) == 1
  )
)

cat(
  "Overall model sample equality:",
  ifelse(overall_sample_check, "PASSED", "FAILED"),
  "\n"
)

cat(
  "District-wise model sample equality:",
  ifelse(district_sample_check, "PASSED", "FAILED"),
  "\n"
)

if (!overall_sample_check || !district_sample_check) {
  stop("Common sample verification failed.")
}


# ------------------------------------------------------------
# 11. SAVE RESULTS
# ------------------------------------------------------------

write.csv(
  overall_results,
  "output/day_night_model_comparison_v2.csv",
  row.names = FALSE
)

write.csv(
  district_results,
  "output/district_day_night_evaluation_v2.csv",
  row.names = FALSE
)


# ------------------------------------------------------------
# 12. DISPLAY OVERALL RESULTS
# ------------------------------------------------------------

cat("\n============================================\n")
cat("DAYTIME VS NIGHTTIME MODEL COMPARISON\n")
cat("============================================\n\n")

print(
  overall_results,
  row.names = FALSE
)


# ------------------------------------------------------------
# 13. DISPLAY XGBOOST DISTRICT-WISE RESULTS
# ------------------------------------------------------------

xgb_results <- district_results[
  district_results$Model == "XGBoost",
]

xgb_results <- xgb_results[
  order(xgb_results$Period, xgb_results$MAE),
]

cat("\n===== XGBOOST: DISTRICT-WISE DAY/NIGHT RESULTS =====\n\n")

print(
  xgb_results,
  row.names = FALSE
)


# ------------------------------------------------------------
# 14. FINAL VALIDATION
# ------------------------------------------------------------

expected_district_rows <- 14 * 2 * 3

district_coverage_check <- (
  nrow(district_results) == expected_district_rows
)

overall_coverage_check <- (
  nrow(overall_results) == 6
)

if (!district_coverage_check || !overall_coverage_check) {
  stop("Final result coverage verification failed.")
}


# ------------------------------------------------------------
# 15. COMPLETION MESSAGE
# ------------------------------------------------------------

cat("\n========== FILES SAVED ==========\n")

cat("output/day_night_model_comparison_v2.csv\n")
cat("output/district_day_night_evaluation_v2.csv\n")

cat("\nDistrict-period-model combinations:",
    nrow(district_results), "\n")

cat("Overall model-period combinations:",
    nrow(overall_results), "\n")

cat("\n====================================================\n")
cat("       STAGE 20 VALIDATION PASSED\n")
cat("====================================================\n")
