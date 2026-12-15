
# Kerala Solar Forecasting
# Stage 11: Improved Model Training and Comparison
# Uses corrected chronological train-test split

# ==================================================
# 1. LOAD REQUIRED PACKAGES
# ==================================================

if (!requireNamespace("randomForest", quietly = TRUE)) {
  stop("Install randomForest using install.packages('randomForest').")
}

if (!requireNamespace("xgboost", quietly = TRUE)) {
  stop("Install xgboost using install.packages('xgboost').")
}

library(randomForest)

set.seed(123)

# ==================================================
# 2. LOAD TRAINING AND TESTING DATA
# ==================================================

train_data <- read.csv(
  "data/kerala_solar_train.csv",
  stringsAsFactors = FALSE
)

test_data <- read.csv(
  "data/kerala_solar_test.csv",
  stringsAsFactors = FALSE
)

cat("\nDatasets loaded successfully.\n")
cat("Training rows:", nrow(train_data), "\n")
cat("Testing rows:", nrow(test_data), "\n")

# ==================================================
# 3. ROBUST DATETIME PARSING
# ==================================================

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

train_data$datetime <- parse_datetime(train_data$datetime)
test_data$datetime <- parse_datetime(test_data$datetime)

if (anyNA(train_data$datetime) || anyNA(test_data$datetime)) {
  stop("ERROR: Datetime parsing failed.")
}

# ==================================================
# 4. ADD CYCLIC TIME FEATURES
# ==================================================

add_time_features <- function(data) {

  dt <- data$datetime

  hour <- as.integer(format(dt, "%H"))
  day_of_year <- as.integer(format(dt, "%j"))

  data$hour_sin <- sin(2 * pi * hour / 24)
  data$hour_cos <- cos(2 * pi * hour / 24)

  data$day_sin <- sin(2 * pi * day_of_year / 365.25)
  data$day_cos <- cos(2 * pi * day_of_year / 365.25)

  data
}

train_data <- add_time_features(train_data)
test_data <- add_time_features(test_data)

# ==================================================
# 5. DEFINE FEATURES AND TARGET
# ==================================================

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

required_columns <- c(features, target)

missing_train <- setdiff(required_columns, names(train_data))
missing_test <- setdiff(required_columns, names(test_data))

if (length(missing_train) > 0 || length(missing_test) > 0) {
  stop("ERROR: Required columns are missing from the datasets.")
}

# ==================================================
# 6. REMOVE INCOMPLETE ROWS
# ==================================================

train_data <- train_data[
  complete.cases(train_data[, required_columns]),
]

test_data <- test_data[
  complete.cases(test_data[, required_columns]),
]

if (nrow(train_data) == 0 || nrow(test_data) == 0) {
  stop("ERROR: No complete training or testing rows available.")
}

cat("\nComplete training rows:", nrow(train_data), "\n")
cat("Complete testing rows:", nrow(test_data), "\n")

# ==================================================
# 7. TRAIN LINEAR REGRESSION
# ==================================================

cat("\nTraining Linear Regression...\n")

linear_formula <- as.formula(
  paste(target, "~", paste(features, collapse = " + "))
)

linear_model <- lm(
  linear_formula,
  data = train_data
)

cat("Linear Regression completed.\n")

# ==================================================
# 8. TRAIN RANDOM FOREST
# ==================================================

rf_sample_size <- min(100000, nrow(train_data))

set.seed(123)

rf_rows <- sample(
  seq_len(nrow(train_data)),
  rf_sample_size
)

cat("\nTraining Random Forest...\n")
cat("Training sample:", rf_sample_size, "\n")
cat("Number of trees: 100\n")

rf_model <- randomForest(
  x = train_data[, features, drop = FALSE][rf_rows, , drop = FALSE],
  y = train_data[[target]][rf_rows],
  ntree = 100,
  importance = TRUE
)

cat("Random Forest completed.\n")

# ==================================================
# 9. TRAIN XGBOOST
# ==================================================

cat("\nTraining XGBoost...\n")

x_train <- as.matrix(
  train_data[, features, drop = FALSE]
)

y_train <- train_data[[target]]

x_test <- as.matrix(
  test_data[, features, drop = FALSE]
)

dtrain <- xgboost::xgb.DMatrix(
  data = x_train,
  label = y_train
)

dtest <- xgboost::xgb.DMatrix(
  data = x_test
)

xgb_params <- list(
  objective = "reg:squarederror",
  eval_metric = "rmse",
  eta = 0.05,
  max_depth = 6,
  subsample = 0.8,
  colsample_bytree = 0.8,
  nthread = 2
)

xgb_model <- xgboost::xgb.train(
  params = xgb_params,
  data = dtrain,
  nrounds = 300,
  verbose = 0
)

cat("XGBoost completed.\n")

# ==================================================
# 10. GENERATE TEST PREDICTIONS
# ==================================================

cat("\nGenerating predictions...\n")

predictions <- data.frame(
  datetime = test_data$datetime,
  district = test_data$district,
  actual = test_data[[target]],

  linear_prediction = as.numeric(
    predict(linear_model, newdata = test_data)
  ),

  random_forest_prediction = as.numeric(
    predict(
      rf_model,
      newdata = test_data[, features, drop = FALSE]
    )
  ),

  xgboost_prediction = as.numeric(
    predict(xgb_model, newdata = dtest)
  )
)

# ==================================================
# 11. USE COMMON VALIDATION ROWS
# ==================================================

prediction_columns <- c(
  "actual",
  "linear_prediction",
  "random_forest_prediction",
  "xgboost_prediction"
)

valid_rows <- complete.cases(
  predictions[, prediction_columns]
)

for (column in prediction_columns) {
  valid_rows <- valid_rows & is.finite(predictions[[column]])
}

cat("\nPrediction validation:\n")
cat("Rows before validation:", nrow(predictions), "\n")
cat("Common valid rows:", sum(valid_rows), "\n")
cat("Invalid rows removed:", sum(!valid_rows), "\n")

predictions <- predictions[valid_rows, ]

if (nrow(predictions) == 0) {
  stop("ERROR: No valid common predictions available.")
}

# ==================================================
# 12. CALCULATE EVALUATION METRICS
# ==================================================

calculate_metrics <- function(actual, predicted) {

  mae <- mean(abs(actual - predicted))

  mse <- mean((actual - predicted)^2)

  rmse <- sqrt(mse)

  r_squared <- if (length(actual) > 1 && var(actual) > 0) {

    1 - sum((actual - predicted)^2) /
      sum((actual - mean(actual))^2)

  } else {
    NA_real_
  }

  data.frame(
    MAE = mae,
    MSE = mse,
    RMSE = rmse,
    R_squared = r_squared
  )
}

model_results <- rbind(

  cbind(
    Model = "Linear Regression",
    calculate_metrics(
      predictions$actual,
      predictions$linear_prediction
    )
  ),

  cbind(
    Model = "Random Forest",
    calculate_metrics(
      predictions$actual,
      predictions$random_forest_prediction
    )
  ),

  cbind(
    Model = "XGBoost",
    calculate_metrics(
      predictions$actual,
      predictions$xgboost_prediction
    )
  )
)

cat("\n====================================\n")
cat("          MODEL COMPARISON\n")
cat("====================================\n")

print(model_results, row.names = FALSE)

# ==================================================
# 13. SAVE TRAINED MODELS
# ==================================================

saveRDS(
  linear_model,
  "output/linear_regression_model_v2.rds"
)

saveRDS(
  rf_model,
  "output/random_forest_model_v2.rds"
)

saveRDS(
  xgb_model,
  "output/xgboost_model_v2.rds"
)

writeLines(
  features,
  "output/model_features_v2.txt"
)

# ==================================================
# 14. SAVE PREDICTIONS AND METRICS
# ==================================================

write.csv(
  predictions,
  "output/forecasting_predictions_v2.csv",
  row.names = FALSE
)

write.csv(
  model_results,
  "output/model_comparison_v2.csv",
  row.names = FALSE
)

cat("\n====================================\n")
cat("       MODEL TRAINING COMPLETED\n")
cat("====================================\n")

cat("Models saved in output/.\n")
cat("Predictions: output/forecasting_predictions_v2.csv\n")
cat("Metrics: output/model_comparison_v2.csv\n")
cat("Valid evaluation observations:", nrow(predictions), "\n")
