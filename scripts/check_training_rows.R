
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

train_data <- read.csv("data/kerala_solar_train.csv")
test_data <- read.csv("data/kerala_solar_test.csv")

add_time_features <- function(data) {
  dt <- as.POSIXct(data$datetime, tz = "UTC")
  hour <- as.integer(format(dt, "%H"))
  day <- as.integer(format(dt, "%j"))

  data$hour_sin <- sin(2 * pi * hour / 24)
  data$hour_cos <- cos(2 * pi * hour / 24)
  data$day_sin <- sin(2 * pi * day / 365.25)
  data$day_cos <- cos(2 * pi * day / 365.25)

  data
}

train_data <- add_time_features(train_data)
test_data <- add_time_features(test_data)

cat("Training rows before filtering:", nrow(train_data), "\n")
cat("Testing rows before filtering:", nrow(test_data), "\n")

cat(
  "Complete training rows:",
  sum(complete.cases(train_data[, c(features, target)])),
  "\n"
)

cat(
  "Complete testing rows:",
  sum(complete.cases(test_data[, c(features, target)])),
  "\n"
)
