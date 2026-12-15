
# ============================================================
# STAGE 12: COMPLETE MODEL EVALUATION (VERSION 2)
# Project: Kerala Solar Radiation Forecasting
# Models: Linear Regression, Random Forest, XGBoost
# Metrics: MAE, MSE, RMSE, R-squared
# ============================================================

# 1. Load predictions
prediction_file <- "output/forecasting_predictions_v2.csv"

if (!file.exists(prediction_file)) {
  stop(
    "Prediction file not found: ", prediction_file,
    "\nRun 11_train_forecasting_models.R first."
  )
}

predictions <- read.csv(
  prediction_file,
  stringsAsFactors = FALSE
)

# 2. Validate required columns
required_columns <- c(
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

cat("\n========================================\n")
cat(" KERALA SOLAR FORECASTING: EVALUATION\n")
cat("========================================\n")

cat("Prediction rows:", nrow(predictions), "\n")

# 3. Convert prediction columns to numeric
for (column in required_columns) {
  predictions[[column]] <- suppressWarnings(
    as.numeric(predictions[[column]])
  )
}

# 4. Create one common valid evaluation dataset
valid_rows <- complete.cases(
  predictions[, required_columns]
)

for (column in required_columns) {
  valid_rows <- valid_rows &
    is.finite(predictions[[column]])
}

evaluation_data <- predictions[valid_rows, ]

cat("\nCOMMON EVALUATION DATA\n")
cat("Rows before validation:", nrow(predictions), "\n")
cat("Valid common rows:", nrow(evaluation_data), "\n")
cat("Invalid rows removed:", sum(!valid_rows), "\n")

if (nrow(evaluation_data) < 2) {
  stop("Insufficient valid observations for evaluation.")
}

# 5. Define evaluation function
calculate_metrics <- function(actual, predicted) {

  errors <- actual - predicted

  mae <- mean(abs(errors))
  mse <- mean(errors^2)
  rmse <- sqrt(mse)

  ss_total <- sum((actual - mean(actual))^2)
  ss_residual <- sum(errors^2)

  r_squared <- if (ss_total > 0) {
    1 - ss_residual / ss_total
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

# 6. Evaluate all models on identical observations
linear_results <- calculate_metrics(
  evaluation_data$actual,
  evaluation_data$linear_prediction
)

linear_results$Model <- "Linear Regression"

rf_results <- calculate_metrics(
  evaluation_data$actual,
  evaluation_data$random_forest_prediction
)

rf_results$Model <- "Random Forest"

xgb_results <- calculate_metrics(
  evaluation_data$actual,
  evaluation_data$xgboost_prediction
)

xgb_results$Model <- "XGBoost"

# 7. Combine results
results <- rbind(
  linear_results,
  rf_results,
  xgb_results
)

results <- results[, c(
  "Model",
  "Samples",
  "MAE",
  "MSE",
  "RMSE",
  "R_squared"
)]

# 8. Verify equal sample counts
if (length(unique(results$Samples)) != 1) {
  stop("ERROR: Models were evaluated on different sample counts.")
}

# 9. Display results
cat("\n========== MODEL COMPARISON ==========\n")

display_results <- results

display_results$MAE <- round(display_results$MAE, 4)
display_results$MSE <- round(display_results$MSE, 4)
display_results$RMSE <- round(display_results$RMSE, 4)
display_results$R_squared <- round(
  display_results$R_squared, 6
)

print(display_results, row.names = FALSE)

# 10. Identify best model by each metric
cat("\n========== BEST MODEL BY METRIC ==========\n")

cat(
  "Lowest MAE:",
  results$Model[which.min(results$MAE)],
  "\n"
)

cat(
  "Lowest MSE:",
  results$Model[which.min(results$MSE)],
  "\n"
)

cat(
  "Lowest RMSE:",
  results$Model[which.min(results$RMSE)],
  "\n"
)

cat(
  "Highest R-squared:",
  results$Model[which.max(results$R_squared)],
  "\n"
)

# 11. Save evaluation results
if (!dir.exists("output")) {
  dir.create("output", recursive = TRUE)
}

output_file <- "output/model_evaluation_results_v2.csv"

write.csv(
  results,
  output_file,
  row.names = FALSE
)

cat("\nEvaluation completed successfully.\n")
cat("Results saved to:", output_file, "\n")
cat("========================================\n")
