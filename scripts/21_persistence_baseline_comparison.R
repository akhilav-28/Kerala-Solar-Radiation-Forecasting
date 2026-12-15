
# ============================================================
# KERALA SOLAR FORECASTING
# STAGE 21: PERSISTENCE BASELINE COMPARISON
# ============================================================

# Baseline:
# Next-hour solar radiation = current-hour solar radiation

cat("====================================================\n")
cat("       PERSISTENCE BASELINE COMPARISON\n")
cat("====================================================\n\n")


# ------------------------------------------------------------
# 1. DEFINE INPUT AND OUTPUT FILES
# ------------------------------------------------------------

test_file <- "data/kerala_solar_test.csv"

prediction_file <- "output/forecasting_predictions_v2.csv"

output_file <- "output/persistence_baseline_comparison_v2.csv"

if (!file.exists(test_file)) {
  stop("Test data not found: ", test_file)
}

if (!file.exists(prediction_file)) {
  stop("Prediction file not found: ", prediction_file)
}

if (!dir.exists("output")) {
  dir.create("output", recursive = TRUE)
}


# ------------------------------------------------------------
# 2. LOAD DATA
# ------------------------------------------------------------

test_data <- read.csv(
  test_file,
  stringsAsFactors = FALSE
)

predictions <- read.csv(
  prediction_file,
  stringsAsFactors = FALSE
)

cat("Test data rows:", nrow(test_data), "\n")
cat("Prediction rows:", nrow(predictions), "\n")


# ------------------------------------------------------------
# 3. VERIFY REQUIRED COLUMNS
# ------------------------------------------------------------

required_test <- c(
  "datetime",
  "district",
  "solar_radiation_Wm2",
  "target_solar_next_hour"
)

required_predictions <- c(
  "datetime",
  "district",
  "actual",
  "linear_prediction",
  "random_forest_prediction",
  "xgboost_prediction"
)

missing_test <- setdiff(
  required_test,
  names(test_data)
)

missing_predictions <- setdiff(
  required_predictions,
  names(predictions)
)

if (length(missing_test) > 0) {
  stop(
    "Missing test columns: ",
    paste(missing_test, collapse = ", ")
  )
}

if (length(missing_predictions) > 0) {
  stop(
    "Missing prediction columns: ",
    paste(missing_predictions, collapse = ", ")
  )
}


# ------------------------------------------------------------
# 4. NORMALIZE DATETIME
# ------------------------------------------------------------

normalize_datetime <- function(x) {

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

test_data$datetime <- normalize_datetime(
  test_data$datetime
)

predictions$datetime <- normalize_datetime(
  predictions$datetime
)

if (anyNA(test_data$datetime)) {
  stop("Invalid timestamps found in test data.")
}

if (anyNA(predictions$datetime)) {
  stop("Invalid timestamps found in prediction data.")
}


# ------------------------------------------------------------
# 5. CONVERT NUMERIC COLUMNS
# ------------------------------------------------------------

test_numeric_columns <- c(
  "solar_radiation_Wm2",
  "target_solar_next_hour"
)

prediction_numeric_columns <- c(
  "actual",
  "linear_prediction",
  "random_forest_prediction",
  "xgboost_prediction"
)

for (column in test_numeric_columns) {

  test_data[[column]] <- suppressWarnings(
    as.numeric(test_data[[column]])
  )

}

for (column in prediction_numeric_columns) {

  predictions[[column]] <- suppressWarnings(
    as.numeric(predictions[[column]])
  )

}


# ------------------------------------------------------------
# 6. VERIFY DISTRICT COVERAGE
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

if (!setequal(unique(test_data$district), expected_districts)) {
  stop("Test data district coverage verification failed.")
}

if (!setequal(unique(predictions$district), expected_districts)) {
  stop("Prediction district coverage verification failed.")
}

cat("All 14 districts found: PASSED\n")


# ------------------------------------------------------------
# 7. CREATE MATCHING KEYS
# ------------------------------------------------------------

make_key <- function(data) {

  paste(
    data$district,
    format(
      data$datetime,
      "%Y-%m-%d %H:%M:%S",
      tz = "UTC"
    ),
    sep = "|||"
  )
}

test_data$key <- make_key(test_data)

predictions$key <- make_key(predictions)

if (anyDuplicated(test_data$key)) {
  stop("Duplicate district/timestamp keys in test data.")
}

if (anyDuplicated(predictions$key)) {
  stop("Duplicate district/timestamp keys in predictions.")
}


# ------------------------------------------------------------
# 8. MATCH TEST DATA WITH PREDICTIONS
# ------------------------------------------------------------

matched_index <- match(
  predictions$key,
  test_data$key
)

if (anyNA(matched_index)) {
  stop("Some prediction rows could not be matched to test data.")
}

matched_test <- test_data[
  matched_index,
]

if (nrow(matched_test) != nrow(predictions)) {
  stop("Matched row count does not equal prediction row count.")
}

cat("Prediction-to-test matching: PASSED\n")


# ------------------------------------------------------------
# 9. VERIFY ACTUAL TARGET VALUES
# ------------------------------------------------------------

target_difference <- abs(
  predictions$actual -
    matched_test$target_solar_next_hour
)

valid_target_comparison <- is.finite(target_difference)

if (!all(valid_target_comparison) ||
    any(target_difference > 1e-6)) {

  stop(
    "Actual target values do not match between ",
    "test data and predictions."
  )
}

cat("Actual target matching: PASSED\n")


# ------------------------------------------------------------
# 10. CREATE PERSISTENCE BASELINE
# ------------------------------------------------------------

# Persistence assumes the next-hour solar radiation
# equals the current-hour solar radiation.

baseline_prediction <- matched_test$solar_radiation_Wm2

actual <- predictions$actual


# ------------------------------------------------------------
# 11. CREATE COMMON VALID SAMPLE
# ------------------------------------------------------------

comparison_data <- data.frame(
  actual = actual,
  Persistence_Baseline = baseline_prediction,
  Linear_Regression = predictions$linear_prediction,
  Random_Forest = predictions$random_forest_prediction,
  XGBoost = predictions$xgboost_prediction
)

valid <- complete.cases(comparison_data)

for (column in names(comparison_data)) {

  valid <- valid &
    is.finite(comparison_data[[column]])

}

comparison_data <- comparison_data[valid, ]

if (nrow(comparison_data) == 0) {
  stop("No common valid observations available.")
}

cat(
  "Common valid comparison samples:",
  nrow(comparison_data),
  "\n"
)

cat(
  "Excluded invalid observations:",
  nrow(predictions) - nrow(comparison_data),
  "\n"
)


# ------------------------------------------------------------
# 12. CALCULATE EVALUATION METRICS
# ------------------------------------------------------------

calculate_metrics <- function(actual, predicted) {

  errors <- actual - predicted

  mae <- mean(abs(errors))

  mse <- mean(errors^2)

  rmse <- sqrt(mse)

  ss_total <- sum(
    (actual - mean(actual))^2
  )

  r_squared <- if (
    length(actual) > 1 && ss_total > 0
  ) {
    1 - sum(errors^2) / ss_total
  } else {
    NA_real_
  }

  data.frame(
    Samples = length(actual),
    MAE = mae,
    MSE = mse,
    RMSE = rmse,
    R_squared = r_squared
  )
}


# ------------------------------------------------------------
# 13. EVALUATE ALL FOUR METHODS
# ------------------------------------------------------------

model_predictions <- list(
  "Persistence Baseline" =
    comparison_data$Persistence_Baseline,

  "Linear Regression" =
    comparison_data$Linear_Regression,

  "Random Forest" =
    comparison_data$Random_Forest,

  "XGBoost" =
    comparison_data$XGBoost
)

results_list <- list()

for (model_name in names(model_predictions)) {

  metrics <- calculate_metrics(
    comparison_data$actual,
    model_predictions[[model_name]]
  )

  metrics$Model <- model_name

  results_list[[model_name]] <- metrics
}

results <- do.call(
  rbind,
  results_list
)

results <- results[, c(
  "Model",
  "Samples",
  "MAE",
  "MSE",
  "RMSE",
  "R_squared"
)]


# ------------------------------------------------------------
# 14. VERIFY SAMPLE EQUALITY
# ------------------------------------------------------------

sample_check <- length(
  unique(results$Samples)
) == 1

if (!sample_check) {
  stop("Model sample equality verification failed.")
}

if (nrow(results) != 4) {
  stop("Expected four model results.")
}

cat("Four-model sample equality: PASSED\n")


# ------------------------------------------------------------
# 15. CALCULATE IMPROVEMENT OVER BASELINE
# ------------------------------------------------------------

baseline_row <- results[
  results$Model == "Persistence Baseline",
]

if (baseline_row$MAE <= 0 ||
    baseline_row$RMSE <= 0) {

  stop("Baseline error is zero or invalid; improvement cannot be calculated.")
}

results$MAE_improvement_percent <- (
  baseline_row$MAE - results$MAE
) / baseline_row$MAE * 100

results$RMSE_improvement_percent <- (
  baseline_row$RMSE - results$RMSE
) / baseline_row$RMSE * 100


# ------------------------------------------------------------
# 16. DISPLAY RESULTS
# ------------------------------------------------------------

cat("\n============================================\n")
cat("PERSISTENCE BASELINE VS MACHINE LEARNING\n")
cat("============================================\n\n")

print(
  results,
  row.names = FALSE
)

cat("\n===== IMPROVEMENT RELATIVE TO BASELINE =====\n\n")

print(
  results[, c(
    "Model",
    "MAE_improvement_percent",
    "RMSE_improvement_percent"
  )],
  row.names = FALSE
)


# ------------------------------------------------------------
# 17. SAVE RESULTS
# ------------------------------------------------------------

write.csv(
  results,
  output_file,
  row.names = FALSE
)

cat("\nResults saved successfully:\n")
cat(output_file, "\n")


# ------------------------------------------------------------
# 18. COMPLETION STATUS
# ------------------------------------------------------------

cat("\n====================================================\n")
cat("       STAGE 21 VALIDATION PASSED\n")
cat("====================================================\n")
