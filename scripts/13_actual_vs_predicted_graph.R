
# ============================================================
# STAGE 13: ACTUAL VS PREDICTED GRAPH (VERSION 2)
# Project: Kerala Solar Radiation Forecasting
# Models: Linear Regression, Random Forest, XGBoost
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

# 2. Verify required columns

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

# 3. Validate prediction values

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

valid_rows <- complete.cases(
  predictions[, required_columns]
)

for (column in numeric_columns) {
  valid_rows <- valid_rows &
    is.finite(predictions[[column]])
}

predictions <- predictions[valid_rows, ]

if (nrow(predictions) == 0) {
  stop("No valid prediction observations available.")
}

cat("Valid prediction rows:", nrow(predictions), "\n")

# 4. Convert datetime and sort chronologically

predictions$datetime <- as.POSIXct(
  predictions$datetime,
  tz = "UTC"
)

if (anyNA(predictions$datetime)) {
  stop("ERROR: Some prediction timestamps could not be parsed.")
}

predictions <- predictions[
  order(predictions$datetime, predictions$district),
]

# 5. Select first 500 chronological observations

sample_size <- min(500, nrow(predictions))

sample_data <- predictions[
  seq_len(sample_size),
]

cat("Sample observations:", sample_size, "\n")
cat("Districts represented:",
    length(unique(sample_data$district)), "\n")

# 6. Generate graph

dir.create(
  "output",
  showWarnings = FALSE,
  recursive = TRUE
)

png(
  "output/actual_vs_predicted_graph_v2.png",
  width = 1800,
  height = 1000,
  res = 140
)

par(
  mar = c(5, 5, 5, 2),
  cex.main = 1.5,
  cex.lab = 1.2
)

plot(
  sample_data$actual,
  type = "l",
  col = "black",
  lwd = 2.5,
  xlab = "Chronological Test Observations",
  ylab = "Solar Radiation (W/m²)",
  main = "Actual vs Predicted Solar Radiation",
  ylim = range(
    sample_data[, numeric_columns],
    na.rm = TRUE
  )
)

# Linear Regression

lines(
  sample_data$linear_prediction,
  col = "blue",
  lwd = 1.5
)

# Random Forest

lines(
  sample_data$random_forest_prediction,
  col = "red",
  lwd = 1.5
)

# XGBoost

lines(
  sample_data$xgboost_prediction,
  col = "darkgreen",
  lwd = 1.5
)

# 7. Add legend

legend(
  "topright",
  legend = c(
    "Actual Solar Radiation",
    "Linear Regression",
    "Random Forest",
    "XGBoost"
  ),
  col = c(
    "black",
    "blue",
    "red",
    "darkgreen"
  ),
  lty = 1,
  lwd = c(2.5, 1.5, 1.5, 1.5),
  bg = "white",
  cex = 0.9
)

grid()

dev.off()

# 8. Completion message

cat("\n====================================\n")
cat("ACTUAL VS PREDICTED GRAPH COMPLETED\n")
cat("====================================\n")

cat("Models plotted: 3\n")
cat("Linear Regression\n")
cat("Random Forest\n")
cat("XGBoost\n")

cat("Sample observations:", sample_size, "\n")

cat(
  "Saved: output/actual_vs_predicted_graph_v2.png\n"
)
