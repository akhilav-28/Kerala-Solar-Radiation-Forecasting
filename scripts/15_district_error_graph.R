
# ============================================================
# STAGE 15: DISTRICT-WISE MODEL ERROR COMPARISON (V2)
# Project: Kerala Solar Radiation Forecasting
# Models: Linear Regression, Random Forest, XGBoost
# ============================================================

# 1. Load district-wise evaluation results

input_file <- "output/district_wise_evaluation_v2.csv"

if (!file.exists(input_file)) {
  stop(
    "District evaluation file not found: ", input_file,
    "\nRun 14_district_wise_evaluation.R first."
  )
}

results <- read.csv(
  input_file,
  stringsAsFactors = FALSE
)

# 2. Validate required columns

required_columns <- c(
  "District", "Model", "Samples",
  "MAE", "MSE", "RMSE", "R_squared"
)

missing_columns <- setdiff(
  required_columns,
  names(results)
)

if (length(missing_columns) > 0) {
  stop(
    "Missing columns: ",
    paste(missing_columns, collapse = ", ")
  )
}

# 3. Validate expected models

expected_models <- c(
  "Linear Regression",
  "Random Forest",
  "XGBoost"
)

actual_models <- unique(results$Model)

if (!setequal(actual_models, expected_models)) {
  stop(
    "ERROR: Expected exactly three models: ",
    paste(expected_models, collapse = ", ")
  )
}

# 4. Validate district coverage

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

actual_districts <- unique(results$District)

missing_districts <- setdiff(
  expected_districts,
  actual_districts
)

unexpected_districts <- setdiff(
  actual_districts,
  expected_districts
)

if (length(missing_districts) > 0 ||
    length(unexpected_districts) > 0) {

  stop(
    "District coverage validation failed.\n",
    "Missing: ",
    paste(missing_districts, collapse = ", "),
    "\nUnexpected: ",
    paste(unexpected_districts, collapse = ", ")
  )
}

# 5. Verify one result per district per model

if (anyDuplicated(results[, c("District", "Model")])) {
  stop("ERROR: Duplicate district-model combinations found.")
}

expected_rows <- length(expected_districts) *
  length(expected_models)

if (nrow(results) != expected_rows) {
  stop(
    "ERROR: Expected ", expected_rows,
    " rows but found ", nrow(results), "."
  )
}

# 6. Validate metric values

metric_columns <- c(
  "Samples", "MAE", "MSE", "RMSE", "R_squared"
)

for (column in metric_columns) {
  results[[column]] <- as.numeric(results[[column]])
}

if (any(!is.finite(
  as.matrix(results[, metric_columns])
))) {
  stop("ERROR: Missing or non-finite metric values found.")
}

if (any(results$Samples <= 0) ||
    any(results$MAE < 0) ||
    any(results$MSE < 0) ||
    any(results$RMSE < 0)) {
  stop("ERROR: Invalid sample count or error metric values.")
}

# 7. Verify equal sample counts within every district

sample_check <- aggregate(
  Samples ~ District,
  data = results,
  FUN = function(x) length(unique(x))
)

if (any(sample_check$Samples != 1)) {
  stop("ERROR: Unequal model sample counts found.")
}

cat("District coverage: 14/14 PASSED\n")
cat("Model coverage: 3/3 PASSED\n")
cat("District-model combinations: 42 PASSED\n")
cat("Equal sample count verification: PASSED\n")

# 8. Check ggplot2 availability

if (!requireNamespace("ggplot2", quietly = TRUE)) {
  stop(
    "Package ggplot2 is not installed.\n",
    "Run install.packages('ggplot2') and retry."
  )
}

library(ggplot2)

# 9. Prepare district ordering using XGBoost MAE

xgb_results <- results[
  results$Model == "XGBoost",
]

xgb_results <- xgb_results[
  order(xgb_results$MAE),
]

district_order <- xgb_results$District

results$District <- factor(
  results$District,
  levels = district_order
)

# 10. Create output directory

dir.create(
  "output",
  showWarnings = FALSE,
  recursive = TRUE
)

# 11. District-wise MAE comparison

mae_plot <- ggplot(
  results,
  aes(
    x = District,
    y = MAE,
    fill = Model
  )
) +
  geom_col(
    position = position_dodge(width = 0.8),
    width = 0.7
  ) +
  labs(
    title = "District-wise MAE Comparison",
    subtitle = "Comparison of three solar radiation forecasting models",
    x = "District",
    y = "Mean Absolute Error (W/m²)",
    fill = "Model"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    axis.text.x = element_text(
      angle = 45,
      hjust = 1
    ),
    plot.title = element_text(face = "bold"),
    legend.position = "top"
  )

ggsave(
  "output/district_wise_MAE_comparison_v2.png",
  plot = mae_plot,
  width = 13,
  height = 7,
  dpi = 300
)

# 12. District-wise RMSE comparison

rmse_plot <- ggplot(
  results,
  aes(
    x = District,
    y = RMSE,
    fill = Model
  )
) +
  geom_col(
    position = position_dodge(width = 0.8),
    width = 0.7
  ) +
  labs(
    title = "District-wise RMSE Comparison",
    subtitle = "Comparison of squared prediction errors",
    x = "District",
    y = "Root Mean Squared Error (W/m²)",
    fill = "Model"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    axis.text.x = element_text(
      angle = 45,
      hjust = 1
    ),
    plot.title = element_text(face = "bold"),
    legend.position = "top"
  )

ggsave(
  "output/district_wise_RMSE_comparison_v2.png",
  plot = rmse_plot,
  width = 13,
  height = 7,
  dpi = 300
)

# 13. XGBoost district-wise MAE ranking

xgb_plot <- ggplot(
  xgb_results,
  aes(
    x = reorder(District, MAE),
    y = MAE
  )
) +
  geom_col() +
  coord_flip() +
  labs(
    title = "XGBoost: District-wise MAE Ranking",
    subtitle = "Districts ordered from lowest to highest MAE",
    x = "District",
    y = "Mean Absolute Error (W/m²)"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold")
  )

ggsave(
  "output/xgboost_district_MAE_ranking_v2.png",
  plot = xgb_plot,
  width = 9,
  height = 7,
  dpi = 300
)

# 14. Save XGBoost ranking table

xgb_results <- xgb_results[
  order(xgb_results$MAE),
]

write.csv(
  xgb_results,
  "output/xgboost_district_ranking_v2.csv",
  row.names = FALSE
)

# 15. Completion message

cat("\n========================================\n")
cat("STAGE 15 COMPLETED SUCCESSFULLY\n")
cat("========================================\n")

cat("Districts:", length(expected_districts), "\n")
cat("Models:", length(expected_models), "\n")
cat("Total evaluation records:", nrow(results), "\n")

cat("\nGenerated files:\n")
cat("1. output/district_wise_MAE_comparison_v2.png\n")
cat("2. output/district_wise_RMSE_comparison_v2.png\n")
cat("3. output/xgboost_district_MAE_ranking_v2.png\n")
cat("4. output/xgboost_district_ranking_v2.csv\n")

cat("\nBest XGBoost district by MAE:",
    as.character(xgb_results$District[1]), "\n")

cat("Lowest XGBoost MAE:",
    round(xgb_results$MAE[1], 4), "W/m²\n")

cat("\nStage 15 finished.\n")
