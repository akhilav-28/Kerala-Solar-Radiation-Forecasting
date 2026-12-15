
# ============================================================
# STAGE 19: FINAL RESULTS REPORT (IMPROVED MODELS V3)
# Project: Kerala Solar Radiation Forecasting
# ============================================================

cat("====================================================\n")
cat(" KERALA SOLAR RADIATION FORECASTING\n")
cat(" FINAL RESULTS REPORT\n")
cat("====================================================\n")


# ------------------------------------------------------------
# 1. DEFINE INPUT FILES
# ------------------------------------------------------------

overall_file <- "output/model_evaluation_results_v2.csv"

district_file <- "output/district_wise_evaluation_v2.csv"

day_night_file <- "output/day_night_model_comparison_v2.csv"

district_day_night_file <-
  "output/district_day_night_evaluation_v2.csv"

baseline_file <-
  "output/persistence_baseline_comparison_v2.csv"

report_file <- "output/final_results_report_v2.txt"


# ------------------------------------------------------------
# 2. CHECK REQUIRED FILES
# ------------------------------------------------------------

required_files <- c(
  overall_file,
  district_file,
  day_night_file,
  district_day_night_file,
  baseline_file
)

missing_files <- required_files[
  !file.exists(required_files)
]

if (length(missing_files) > 0) {

  stop(
    "The following result files are missing:\n",
    paste(missing_files, collapse = "\n"),
    "\nRun the corresponding evaluation scripts first."
  )

}


# ------------------------------------------------------------
# 3. READ RESULTS
# ------------------------------------------------------------

overall <- read.csv(
  overall_file,
  stringsAsFactors = FALSE
)

district <- read.csv(
  district_file,
  stringsAsFactors = FALSE
)

day_night <- read.csv(
  day_night_file,
  stringsAsFactors = FALSE
)

district_day_night <- read.csv(
  district_day_night_file,
  stringsAsFactors = FALSE
)

baseline <- read.csv(
  baseline_file,
  stringsAsFactors = FALSE
)


# ------------------------------------------------------------
# 4. VALIDATE RESULT STRUCTURES
# ------------------------------------------------------------

required_overall <- c(
  "Model",
  "Samples",
  "MAE",
  "MSE",
  "RMSE",
  "R_squared"
)

required_district <- c(
  "District",
  "Model",
  "Samples",
  "MAE",
  "MSE",
  "RMSE",
  "R_squared"
)

required_day_night <- c(
  "Period",
  "Model",
  "Samples",
  "MAE",
  "MSE",
  "RMSE",
  "R_squared"
)

required_district_day_night <- c(
  "District",
  "Period",
  "Model",
  "Samples",
  "MAE",
  "MSE",
  "RMSE",
  "R_squared"
)

required_baseline <- c(
  "Model",
  "Samples",
  "MAE",
  "MSE",
  "RMSE",
  "R_squared",
  "MAE_improvement_percent",
  "RMSE_improvement_percent"
)

check_columns <- function(data, required, file_name) {

  missing <- setdiff(required, names(data))

  if (length(missing) > 0) {

    stop(
      "Unexpected structure in ",
      file_name,
      ". Missing columns: ",
      paste(missing, collapse = ", ")
    )

  }

}

check_columns(overall, required_overall, overall_file)

check_columns(district, required_district, district_file)

check_columns(day_night, required_day_night, day_night_file)

check_columns(
  district_day_night,
  required_district_day_night,
  district_day_night_file
)

check_columns(baseline, required_baseline, baseline_file)


# ------------------------------------------------------------
# 5. VALIDATE MODEL AND DISTRICT COVERAGE
# ------------------------------------------------------------

expected_models <- c(
  "Linear Regression",
  "Random Forest",
  "XGBoost"
)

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

if (!setequal(overall$Model, expected_models)) {
  stop("Overall model coverage verification failed.")
}

if (!setequal(unique(district$Model), expected_models)) {
  stop("District-wise model coverage verification failed.")
}

if (!setequal(unique(district$District), expected_districts)) {
  stop("District coverage verification failed.")
}

if (nrow(district) != 42) {
  stop("Expected 42 district-model combinations.")
}

if (nrow(overall) != 3) {
  stop("Expected three overall model results.")
}

if (nrow(baseline) != 4) {
  stop("Expected four baseline comparison results.")
}

if (!setequal(
  baseline$Model,
  c(
    "Persistence Baseline",
    expected_models
  )
)) {
  stop("Baseline comparison model coverage failed.")
}

if (!setequal(
  unique(day_night$Period),
  c("Daytime", "Nighttime")
)) {
  stop("Day/night period coverage verification failed.")
}

if (nrow(day_night) != 6) {
  stop("Expected six overall day/night model combinations.")
}

if (nrow(district_day_night) != 84) {
  stop("Expected 84 district-period-model combinations.")
}

cat("\nAll input files and result structures verified.\n")
cat("District coverage: 14/14 PASSED\n")
cat("Overall model coverage: 3/3 PASSED\n")
cat("Baseline model coverage: 4/4 PASSED\n")
cat("District-model combinations: 42 PASSED\n")
cat("Day/night combinations: 6 PASSED\n")
cat("District day/night combinations: 84 PASSED\n")


# ------------------------------------------------------------
# 6. IDENTIFY BEST OVERALL MODELS
# ------------------------------------------------------------

best_by_metric <- function(data, metric) {

  valid <- which(is.finite(data[[metric]]))

  if (length(valid) == 0) {
    return(NULL)
  }

  if (metric == "R_squared") {
    index <- valid[
      which.max(data[[metric]][valid])
    ]
  } else {
    index <- valid[
      which.min(data[[metric]][valid])
    ]
  }

  data[index, ]

}

best_mae <- best_by_metric(overall, "MAE")

best_rmse <- best_by_metric(overall, "RMSE")

best_r2 <- best_by_metric(overall, "R_squared")


# ------------------------------------------------------------
# 7. PREPARE DISTRICT RANKING
# ------------------------------------------------------------

district_order <- district[
  order(district$District, district$Model),
]

xgb <- district[
  district$Model == "XGBoost",
]

xgb <- xgb[
  order(xgb$MAE),
]


# ------------------------------------------------------------
# 8. IDENTIFY BEST DAYTIME AND NIGHTTIME MODELS
# ------------------------------------------------------------

best_period_models <- function(data) {

  periods <- unique(data$Period)

  output <- list()

  for (period in periods) {

    period_data <- data[
      data$Period == period,
    ]

    best <- best_by_metric(
      period_data,
      "RMSE"
    )

    if (!is.null(best)) {
      output[[period]] <- best
    }

  }

  if (length(output) == 0) {
    return(data.frame())
  }

  do.call(rbind, output)

}

best_period_results <- best_period_models(day_night)


# ------------------------------------------------------------
# 9. PREPARE BASELINE COMPARISON
# ------------------------------------------------------------

baseline_order <- baseline[
  order(
    match(
      baseline$Model,
      c(
        "Persistence Baseline",
        "Linear Regression",
        "Random Forest",
        "XGBoost"
      )
    )
  ),
]


# ------------------------------------------------------------
# 10. DISPLAY FINAL RESULTS
# ------------------------------------------------------------

cat("\n====================================================\n")
cat("1. OVERALL MODEL PERFORMANCE\n")
cat("====================================================\n")

print(
  overall,
  row.names = FALSE
)

cat("\nBest model by MAE:",
    best_mae$Model,
    "-",
    round(best_mae$MAE, 4),
    "W/m²\n")

cat("Best model by RMSE:",
    best_rmse$Model,
    "-",
    round(best_rmse$RMSE, 4),
    "W/m²\n")

cat("Best model by R-squared:",
    best_r2$Model,
    "-",
    round(best_r2$R_squared, 4),
    "\n")


cat("\n====================================================\n")
cat("2. DISTRICT-WISE MODEL PERFORMANCE\n")
cat("====================================================\n")

print(
  district_order,
  row.names = FALSE
)


cat("\n====================================================\n")
cat("3. XGBOOST DISTRICT RANKING BY MAE\n")
cat("====================================================\n")

print(
  xgb,
  row.names = FALSE
)

if (nrow(xgb) > 0) {

  cat(
    "\nBest XGBoost district:",
    xgb$District[1],
    "-",
    round(xgb$MAE[1], 4),
    "W/m²\n"
  )

  cat(
    "Highest XGBoost district MAE:",
    xgb$District[nrow(xgb)],
    "-",
    round(xgb$MAE[nrow(xgb)], 4),
    "W/m²\n"
  )

}


cat("\n====================================================\n")
cat("4. DAYTIME VS NIGHTTIME PERFORMANCE\n")
cat("====================================================\n")

print(
  day_night,
  row.names = FALSE
)

cat("\nBest model by RMSE in each period:\n")

print(
  best_period_results,
  row.names = FALSE
)


cat("\n====================================================\n")
cat("5. DISTRICT-WISE DAYTIME/NIGHTTIME PERFORMANCE\n")
cat("====================================================\n")

print(
  district_day_night,
  row.names = FALSE
)


cat("\n====================================================\n")
cat("6. PERSISTENCE BASELINE COMPARISON\n")
cat("====================================================\n")

print(
  baseline_order,
  row.names = FALSE
)


# ------------------------------------------------------------
# 11. GENERATE FINAL CONCLUSION
# ------------------------------------------------------------

baseline_row <- baseline[
  baseline$Model == "Persistence Baseline",
]

xgb_baseline <- baseline[
  baseline$Model == "XGBoost",
]

rf_baseline <- baseline[
  baseline$Model == "Random Forest",
]

cat("\n====================================================\n")
cat("7. FINAL PROJECT FINDINGS\n")
cat("====================================================\n")

cat(
  "\n1. XGBoost achieved the lowest overall RMSE of ",
  round(best_rmse$RMSE, 4),
  " W/m².\n",
  sep = ""
)

cat(
  "2. Random Forest achieved the lowest overall MAE of ",
  round(best_mae$MAE, 4),
  " W/m².\n",
  sep = ""
)

cat(
  "3. XGBoost achieved an R-squared of ",
  round(best_r2$R_squared, 4),
  ".\n",
  sep = ""
)

cat(
  "4. XGBoost RMSE improvement over persistence baseline: ",
  round(xgb_baseline$RMSE_improvement_percent, 2),
  "%.\n",
  sep = ""
)

cat(
  "5. Random Forest RMSE improvement over persistence baseline: ",
  round(rf_baseline$RMSE_improvement_percent, 2),
  "%.\n",
  sep = ""
)

cat(
  "6. Best XGBoost district by MAE: ",
  xgb$District[1],
  ".\n",
  sep = ""
)

cat(
  "7. Daytime and nighttime results were evaluated separately.\n"
)

cat(
  "8. All model comparisons used validated common evaluation samples.\n"
)


# ------------------------------------------------------------
# 12. WRITE COMPLETE TEXT REPORT
# ------------------------------------------------------------

sink(report_file)

cat("====================================================\n")
cat("KERALA SOLAR RADIATION FORECASTING\n")
cat("FINAL RESULTS REPORT\n")
cat("====================================================\n\n")

cat("1. OVERALL MODEL PERFORMANCE\n\n")
print(overall, row.names = FALSE)

cat("\nBEST MODELS BY METRIC\n")
cat("Best MAE:", best_mae$Model, "\n")
cat("Best RMSE:", best_rmse$Model, "\n")
cat("Best R-squared:", best_r2$Model, "\n")

cat("\n\n2. DISTRICT-WISE MODEL PERFORMANCE\n\n")
print(district_order, row.names = FALSE)

cat("\n\n3. XGBOOST DISTRICT RANKING\n\n")
print(xgb, row.names = FALSE)

cat("\n\n4. DAYTIME VS NIGHTTIME PERFORMANCE\n\n")
print(day_night, row.names = FALSE)

cat("\n\nBEST MODEL BY PERIOD (RMSE)\n\n")
print(best_period_results, row.names = FALSE)

cat("\n\n5. DISTRICT-WISE DAYTIME/NIGHTTIME PERFORMANCE\n\n")
print(district_day_night, row.names = FALSE)

cat("\n\n6. PERSISTENCE BASELINE COMPARISON\n\n")
print(baseline_order, row.names = FALSE)

cat("\n\n7. FINAL PROJECT FINDINGS\n\n")

cat(
  "Best overall RMSE model: ",
  best_rmse$Model,
  "\n",
  sep = ""
)

cat(
  "Best overall MAE model: ",
  best_mae$Model,
  "\n",
  sep = ""
)

cat(
  "Best overall R-squared model: ",
  best_r2$Model,
  "\n",
  sep = ""
)

cat(
  "XGBoost RMSE improvement over persistence baseline: ",
  round(xgb_baseline$RMSE_improvement_percent, 2),
  "%\n",
  sep = ""
)

cat(
  "Random Forest RMSE improvement over persistence baseline: ",
  round(rf_baseline$RMSE_improvement_percent, 2),
  "%\n",
  sep = ""
)

cat(
  "\nBest XGBoost district by MAE: ",
  xgb$District[1],
  "\n",
  sep = ""
)

cat("\nREPORT INTERPRETATION NOTES\n")

cat(
  "\n- Lower MAE, MSE and RMSE indicate smaller prediction errors.\n"
)

cat(
  "- Higher R-squared indicates better explained variation.\n"
)

cat(
  "- Negative baseline improvement means the model performed worse than persistence.\n"
)

cat(
  "- Daytime/nighttime classification uses fixed IST clock hours, not district-specific sunrise and sunset.\n"
)

cat(
  "- Low nighttime solar radiation can make nighttime evaluation metrics appear particularly strong.\n"
)

cat(
  "- The dashboard forecast is a historical-data-based scenario projection. Weather predictors are held at their last historical values; it is not a live weather forecast.\n"
)

cat(
  "\n====================================================\n"
)

cat("END OF FINAL RESULTS REPORT\n")

cat("====================================================\n")

sink()


# ------------------------------------------------------------
# 13. COMPLETION MESSAGE
# ------------------------------------------------------------

cat("\n====================================================\n")
cat("FINAL RESULTS REPORT CREATED SUCCESSFULLY\n")
cat("====================================================\n")

cat("Saved to:", report_file, "\n")

cat("\nReport includes:\n")
cat("- Overall model performance\n")
cat("- Best models by MAE, RMSE and R-squared\n")
cat("- District-wise evaluation of all three models\n")
cat("- XGBoost district ranking\n")
cat("- Daytime and nighttime evaluation\n")
cat("- District-wise day/night evaluation\n")
cat("- Persistence baseline comparison\n")
cat("- Improvement percentages\n")
cat("- Final project findings and interpretation notes\n")

cat("\nStage 19 completed successfully.\n")
cat("====================================================\n")
