
# ============================================================
# PROJECT: KERALA SOLAR RADIATION FORECASTING
# SCRIPT: 01_data_cleaning.R
# PURPOSE: Perform initial data cleaning and validation
# ============================================================


# STEP 1: Clear old objects from R memory
# This helps us start with a fresh environment.

rm(list = ls())


# STEP 2: Load the original dataset
# We read the original CSV file.
# We will not overwrite or modify the original file.

input_file <- "data/kerala_district_hourly_2023_2025.csv"

data <- read.csv(
  input_file,
  stringsAsFactors = FALSE
)


# STEP 3: Record the original dataset size
# We save the row count before cleaning so that
# we can compare the dataset before and after cleaning.

original_row_count <- nrow(data)
original_column_count <- ncol(data)


# STEP 4: Display the original dataset information
# cat() prints headings and messages in the Terminal.

cat("\n============================================\n")
cat(" KERALA SOLAR RADIATION FORECASTING\n")
cat(" DATA CLEANING PROCESS\n")
cat("============================================\n")

cat("\n--- ORIGINAL DATASET ---\n")
cat("Original rows:", original_row_count, "\n")
cat("Original columns:", original_column_count, "\n")


# STEP 5: Check missing values before cleaning
# is.na() identifies missing values.
# colSums() counts missing values in each column.

missing_before <- colSums(is.na(data))

cat("\n--- MISSING VALUES BEFORE CLEANING ---\n")
print(missing_before)


# STEP 6: Remove unnecessary spaces from text columns
# For example, "Ernakulam " becomes "Ernakulam".
# This helps keep district names consistent.

text_columns <- sapply(data, is.character)

data[text_columns] <- lapply(
  data[text_columns],
  trimws
)


# STEP 7: Count exact duplicate rows
# A duplicate row has the same values in every column.
# We count duplicates before removing them.

duplicate_count <- sum(duplicated(data))

cat("\n--- DUPLICATE ROW CHECK ---\n")
cat("Exact duplicate rows found:", duplicate_count, "\n")


# STEP 8: Remove exact duplicate rows
# We keep the first occurrence of each identical row.
# Rows that share only a district or timestamp are not
# removed unless the entire row is identical.

if (duplicate_count > 0) {
  data <- data[!duplicated(data), ]
}

cat("Rows after duplicate removal:", nrow(data), "\n")


# STEP 9: Display district names
# unique() lists each district name only once.
# We do not create or invent any district names.

cat("\n--- DISTRICT NAMES ---\n")

if ("district" %in% names(data)) {
  print(sort(unique(data$district)))
} else {
  cat("No column named 'district' was found.\n")
}


# STEP 10: Check missing values after basic cleaning
# We count missing values again to see whether they remain.
# We will not fill them automatically at this stage.

missing_after <- colSums(is.na(data))

cat("\n--- MISSING VALUES AFTER BASIC CLEANING ---\n")
print(missing_after)


# STEP 11: Check for negative solar radiation values
# Physical solar irradiance should not be negative.
# We count negative values but do not change them yet.

cat("\n--- SOLAR RADIATION VALIDATION ---\n")

if ("solar_radiation_Wm2" %in% names(data)) {

  negative_solar <- sum(
    data$solar_radiation_Wm2 < 0,
    na.rm = TRUE
  )

  cat("Negative solar radiation values:", negative_solar, "\n")

} else {

  cat("Solar radiation column was not found.\n")

}


# STEP 12: Check for negative rainfall values
# Rainfall amounts should not be negative.
# We count negative values but do not change them yet.

cat("\n--- RAINFALL VALIDATION ---\n")

if ("rainfall_mm" %in% names(data)) {

  negative_rainfall <- sum(
    data$rainfall_mm < 0,
    na.rm = TRUE
  )

  cat("Negative rainfall values:", negative_rainfall, "\n")

} else {

  cat("Rainfall column was not found.\n")

}


# STEP 13: Create the output folder if needed
# The cleaned dataset will be saved in the output folder.
# The original dataset stays unchanged.

if (!dir.exists("output")) {
  dir.create("output")
}


# STEP 14: Save the basic cleaned dataset
# We save the dataset after trimming text and removing
# exact duplicate rows.
# Missing values are preserved for further investigation.

output_file <- "output/kerala_solar_basic_cleaned.csv"

write.csv(
  data,
  output_file,
  row.names = FALSE,
  na = ""
)


# STEP 15: Save a missing-value report
# This file records missing values in each column
# after the basic cleaning steps.

missing_report <- data.frame(
  column = names(missing_after),
  missing_values = as.integer(missing_after)
)

write.csv(
  missing_report,
  "output/missing_values_report.csv",
  row.names = FALSE
)


# STEP 16: Display the final cleaning summary
# We compare the original row count with the final count.
# This helps us understand how many rows were removed.

cat("\n============================================\n")
cat(" BASIC DATA CLEANING COMPLETED\n")
cat("============================================\n")

cat("Original rows:", original_row_count, "\n")
cat("Final rows:", nrow(data), "\n")
cat("Original columns:", original_column_count, "\n")
cat("Final columns:", ncol(data), "\n")
cat("Duplicate rows removed:", duplicate_count, "\n")

cat("\nCleaned dataset saved to:\n")
cat(output_file, "\n")

cat("\nMissing-value report saved to:\n")
cat("output/missing_values_report.csv\n")

cat("\nMissing values were not filled automatically.\n")
cat("Negative measurement values were not changed.\n")
cat("Original dataset remains unchanged.\n")

cat("============================================\n")
