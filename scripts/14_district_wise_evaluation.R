
# ============================================================
# STAGE 14: DISTRICT-WISE MODEL EVALUATION (VERSION 2)
# Kerala Solar Radiation Forecasting
# Models: Linear Regression, Random Forest, XGBoost
# ============================================================

# 1. Load predictions

file_path <- "output/forecasting_predictions_v2.csv"

if (!file.exists(file_path)) {
  stop("Prediction file not found. Run Stage 11 first.")
}

predictions <- read.csv(
  file_path,
  stringsAsFactors = FALSE
)

# 2. Check required columns

required_columns <- c(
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
    paste(missing_columns, collapse = ", "),
    "\nAvailable columns: ",
    paste(names(predictions), collapse = ", ")
  )
}

# 3. Convert numeric columns

numeric_columns <- c(
  "actual",
  "linear_prediction",
  "random_forest_prediction",
  "xgboost_prediction"
)

for (column in numeric_columns) {
  predictions[[column]] <- as.numeric(
    predictions[[column]]
  )
}

# 4. Define model columns

model_columns <- c(
  "Linear Regression" = "linear_prediction",
  "Random Forest" = "random_forest_prediction",
  "XGBoost" = "xgboost_prediction"
)

# 5. Evaluation function

calculate_metrics <- function(actual, predicted) {

  errors <- actual - predicted

  mae <- mean(abs(errors))
  mse <- mean(errors^2)
  rmse <- sqrt(mse)

  ss_total <- sum((actual - mean(actual))^2)

  r_squared <- if (length(actual) > 1 && ss_total > 0) {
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

# 6. Evaluate every model using common valid rows
#    separately within each district

districts <- sort(unique(
  predictions$district[!is.na(predictions$district)]
))

all_results <- list()
result_index <- 1

for (district_name in districts) {

  district_data <- predictions[
    !is.na(predictions$district) &
      predictions$district == district_name,
  ]

  # Common validity check for all models

  valid_rows <- complete.cases(
    district_data[, numeric_columns]
  )

  for (column in numeric_columns) {
    valid_rows <- valid_rows &
      is.finite(district_data[[column]])
  }

  district_data <- district_data[valid_rows, ]

  if (nrow(district_data) == 0) {
    warning(
      "No common valid observations for district: ",
      district_name
    )
    next
  }

  # Evaluate all three models on identical observations

  for (model_name in names(model_columns)) {

    prediction_column <- model_columns[[model_name]]

    metrics <- calculate_metrics(
      district_data$actual,
      district_data[[prediction_column]]
    )

    metrics$District <- district_name
    metrics$Model <- model_name

    all_results[[result_index]] <- metrics
    result_index <- result_index + 1
  }
}

# 7. Combine results

if (length(all_results) == 0) {
  stop("No district evaluation results could be generated.")
}

results <- do.call(rbind, all_results)

results <- results[, c(
  "District",
  "Model",
  "Samples",
  "MAE",
  "MSE",
  "RMSE",
  "R_squared"
)]

rownames(results) <- NULL

# 8. Verify equal sample counts within each district

sample_check <- aggregate(
  Samples ~ District,
  data = results,
  FUN = function(x) length(unique(x))
)

if (any(sample_check$Samples != 1)) {
  stop(
    "ERROR: Models do not have equal sample counts ",
    "within every district."
  )
}

cat("\n===== DISTRICT-WISE MODEL EVALUATION =====\n")
print(results, row.names = FALSE)

# 9. Save evaluation results

dir.create(
  "output",
  showWarnings = FALSE,
  recursive = TRUE
)

write.csv(
  results,
  "output/district_wise_evaluation_v2.csv",
  row.names = FALSE
)

# 10. Rank districts by XGBoost MAE

xgboost_results <- results[
  results$Model == "XGBoost",
]

xgboost_results <- xgboost_results[
  order(xgboost_results$MAE),
]

rownames(xgboost_results) <- NULL

cat("\n===== XGBOOST: DISTRICTS RANKED BY MAE =====\n")
print(xgboost_results, row.names = FALSE)

# 11. Completion message

cat("\n========================================\n")
cat("DISTRICT-WISE EVALUATION COMPLETED\n")
cat("========================================\n")

cat("Districts evaluated:", length(districts), "\n")
cat("Models evaluated:", length(model_columns), "\n")
cat("Expected result rows:", length(districts) * length(model_columns), "\n")
cat("Common valid observations used within each district.\n")
cat("Equal sample count verification: PASSED\n")

cat(
  "Saved: output/district_wise_evaluation_v2.csv\n"
)
