
# Kerala Solar Forecasting
# Stage 10: Chronological train-test split
# Corrected to prevent target leakage across the split boundary

# 1. Load model-ready dataset
solar_data <- read.csv(
  "data/kerala_solar_model_data.csv"
)

# 2. Convert datetime
solar_data$datetime <- as.POSIXct(
  solar_data$datetime,
  format = "%Y-%m-%d %H:%M:%S",
  tz = "UTC"
)

# Stop if datetime parsing failed
if (any(is.na(solar_data$datetime))) {
  stop("ERROR: Some datetime values could not be parsed.")
}

# 3. Sort chronologically within each district
solar_data <- solar_data[
  order(solar_data$district, solar_data$datetime),
]

# 4. Create separate training and testing indices
train_indices <- integer(0)
test_indices <- integer(0)

for (d in unique(solar_data$district)) {

  idx <- which(solar_data$district == d)

  cutoff <- floor(length(idx) * 0.8)

  # Ensure a valid split
  if (cutoff < 2 || cutoff >= length(idx)) {
    stop(paste("ERROR: Invalid split for district:", d))
  }

  # Exclude the final training observation.
  # Its next-hour target belongs to the first test observation.
  district_train <- idx[seq_len(cutoff - 1)]

  # Keep the original testing observations
  district_test <- idx[(cutoff + 1):length(idx)]

  train_indices <- c(train_indices, district_train)
  test_indices <- c(test_indices, district_test)
}

# 5. Create datasets
train_data <- solar_data[train_indices, ]
test_data <- solar_data[test_indices, ]

# 6. Add split labels
train_data$dataset_split <- "train"
test_data$dataset_split <- "test"

# 7. Save datasets
write.csv(
  train_data,
  "data/kerala_solar_train.csv",
  row.names = FALSE
)

write.csv(
  test_data,
  "data/kerala_solar_test.csv",
  row.names = FALSE
)

# 8. Display results
cat("\n====================================\n")
cat(" CHRONOLOGICAL TRAIN-TEST SPLIT\n")
cat("====================================\n")

cat("Training rows:", nrow(train_data), "\n")
cat("Testing rows:", nrow(test_data), "\n")
cat("Districts:", length(unique(solar_data$district)), "\n")

cat("\nBOUNDARY CHECK:\n")

for (d in unique(solar_data$district)) {

  district_train <- subset(train_data, district == d)
  district_test <- subset(test_data, district == d)

  train_end <- max(district_train$datetime)
  test_start <- min(district_test$datetime)

  cat(
    d,
    "| Train ends:", format(train_end),
    "| Test starts:", format(test_start),
    "| Correct order:", train_end < test_start,
    "\n"
  )
}

cat("\n====================================\n")
cat(" TRAIN-TEST SPLIT COMPLETED\n")
cat(" Boundary leakage row excluded per district.\n")
cat("====================================\n")
