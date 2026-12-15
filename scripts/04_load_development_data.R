
# Step 1: Load the development dataset

data_path <- "data/kerala_district_hourly_2023_2025.csv"

# Check whether the file exists
if (file.exists(data_path)) {
  cat("Dataset file found successfully!\n")
} else {
  stop("File not found. Please check the data folder.")
}

# Read the CSV file
solar_data <- read.csv(data_path)

# Display dataset size
cat("Number of rows:", nrow(solar_data), "\n")
cat("Number of columns:", ncol(solar_data), "\n")

# Display column names
print(names(solar_data))

# Display the first six rows
head(solar_data)








# Step 2: Check data quality

cat("\n--- Missing Values ---\n")
print(colSums(is.na(solar_data)))

cat("\n--- Synthetic Solar Values ---\n")
print(table(solar_data$solar_value_is_synthetic))

cat("\n--- Synthetic Rainfall Values ---\n")
print(table(solar_data$rainfall_value_is_synthetic))

cat("\n--- Dataset Date Range ---\n")
print(range(as.POSIXct(
  solar_data$datetime,
  format = "%Y-%m-%d %H:%M:%S",
  tz = "UTC"
)))
