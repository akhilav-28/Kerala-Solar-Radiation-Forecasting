# Kerala Solar Radiation Forecasting — Dataset-Only Shiny Dashboard

## Run
1. Extract the project ZIP.
2. Open the `Kerala_Solar_Forecasting` folder in RStudio or VS Code.
3. Ensure the working directory is the folder containing `app.R`, `data/`, and `output/`.
4. Install packages once: `install.packages(c("shiny", "ggplot2", "DT", "xgboost"))`
5. Run: `shiny::runApp("app.R", launch.browser=TRUE)`

## Dashboard
- Next-hour estimate from the latest complete local dataset row and saved XGBoost model.
- 24-hour recursive scenario forecast with a graph, table and CSV download.
- Historical trend chart and table.
- Saved evaluation metrics for Linear Regression, Random Forest and XGBoost.

## Forecasting limitation
This app makes no API requests. The saved XGBoost model uses weather features. For the 24-hour dataset-only scenario, the app updates time features and recursively feeds predicted solar radiation into the next step while holding weather features at the latest observed values. This is not a weather-aware operational forecast and should be described accurately in project documentation and viva. Future weather predictors are not available from historical data alone.

The app displays saved evaluation metrics; it does not retrain the three models or independently recompute their results.
