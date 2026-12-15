
# ============================================================
# PROJECT: KERALA SOLAR RADIATION FORECASTING
# SCRIPT: 00_data_inspection.R
# PURPOSE: Load and inspect the original dataset
# ============================================================


# STEP 1: Clear the R environment
# Remove previously stored objects from memory.

rm(list = ls())


# STEP 2: Set the project directory
# This is the main Kerala_Solar_Forecasting folder.

project_dir <- "C:/Users/avakh/Downloads/Kerala_Solar_Forecasting_Complete_Dataset_Shiny/Kerala_Solar_Forecasting"

# Set the working directory to the project folder.
setwd(project_dir)

cat("\nProject directory:", getwd(), "\n")


# STEP 3: Define the original dataset path

data_path <- file.path(
  project_dir,
  "data",
  "kerala_district_hourly_2023_2025.csv"
)


# STEP 4: Check whether the dataset exists

cat("\nChecking dataset location...\n")

if (!file.exists(data_path)) {
  stop(
    "Dataset not found at: ",
    data_path,
    "\nPlease verify the project directory and CSV file."
  )
}

cat("Dataset found successfully!\n")


# STEP 5: Load the original dataset
# The original CSV file remains unchanged.

data <- read.csv(
  data_path,
  stringsAsFactors = FALSE
)


# STEP 6: Display project heading

cat("\n")
cat("============================================\n")
cat(" KERALA SOLAR RADIATION FORECASTING\n")
cat(" ORIGINAL DATASET INSPECTION\n")
cat("============================================\n")


# STEP 7: Display dataset dimensions

cat("\n--- DATASET DIMENSIONS ---\n")

cat("Total rows:", nrow(data), "\n")
cat("Total columns:", ncol(data), "\n")


# STEP 8: Display column names

cat("\n--- COLUMN NAMES ---\n")

print(names(data))


# STEP 9: Display data structure

cat("\n--- DATA STRUCTURE ---\n")

str(data)


# STEP 10: Display first 10 rows

cat("\n--- FIRST 10 ROWS ---\n")

print(head(data, 10))


# STEP 11: Display last 10 rows

cat("\n--- LAST 10 ROWS ---\n")

print(tail(data, 10))


# STEP 12: Display summary statistics

cat("\n--- DATASET SUMMARY ---\n")

print(summary(data))


# STEP 13: Check missing values

cat("\n--- MISSING VALUES ---\n")

missing_values <- colSums(is.na(data))

print(missing_values)


# STEP 14: Display district information

if ("district" %in% names(data)) {

  cat("\n--- DISTRICT INFORMATION ---\n")

  districts <- unique(data$district)

  cat("Number of districts:", length(districts), "\n")

  print(sort(districts))

}


# STEP 15: Finish inspection

cat("\n")
cat("============================================\n")
cat(" DATASET INSPECTION COMPLETED\n")
cat(" Original dataset remains unchanged.\n")
cat(" No data cleaning has been performed.\n")
cat("============================================\n")
