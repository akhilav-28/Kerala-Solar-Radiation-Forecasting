# Kerala District-Wise Solar Radiation Forecasting

A machine-learning project for **next-hour solar radiation prediction across districts of Kerala, India**. The project includes data preparation, regression model development and evaluation, and an interactive R Shiny dashboard.

The dashboard currently runs locally. It is not connected to a public hosting service, and it does not fetch live weather data from an external API.

## Project Overview

Solar radiation varies with weather conditions and time. This project uses historical hourly observations and machine-learning regression models to estimate solar radiation for the next hour.

**Main objective:** estimate `target_solar_next_hour` using the weather observations and time-based features supplied for a selected observation time.

## Dashboard Features

- Select a Kerala district.
- Select an observation date and hour in **India Standard Time (IST)**.
- Enter the current solar radiation, temperature, dew point, rainfall, wind U component, wind V component, and wind speed.
- Automatically calculate the cyclic time features required by the saved model.
- Generate a next-hour solar radiation estimate using the saved XGBoost model.
- View the model evaluation metrics and model comparison chart.

The district is shown with the forecast result for location context. In the current saved model feature list, the prediction inputs are the seven weather values and four time-based features; the district name is not itself a model predictor.

## Models and Evaluation

The project compares three regression models:

1. Linear Regression
2. Random Forest Regression
3. XGBoost Regression

The models are evaluated using an 80:20 training/testing split and these metrics:

- **MAE** — Mean Absolute Error
- **RMSE** — Root Mean Squared Error
- **R-squared (R²)** — coefficient of determination

### Reported Model Results

| Model | MAE | RMSE | R² |
|---|---:|---:|---:|
| Linear Regression | 58.04 | 71.15 | 0.9254 |
| Random Forest | 21.36 | 42.80 | 0.9730 |
| XGBoost | 21.44 | 42.13 | 0.9738 |

Random Forest has the lowest MAE, while XGBoost has the lowest RMSE and highest R². XGBoost is used by the current dashboard for prediction.

## Input Features

The saved model uses the following 11 features:

| Feature | Description |
|---|---|
| `solar_radiation_Wm2` | Current solar radiation (W/m²) |
| `temperature_C` | Temperature (°C) |
| `dewpoint_C` | Dew point temperature (°C) |
| `rainfall_mm` | Rainfall (mm) |
| `wind_u_ms` | Wind U component (m/s) |
| `wind_v_ms` | Wind V component (m/s) |
| `wind_speed_ms` | Wind speed (m/s) |
| `hour_sin` | Sine encoding of hour of day |
| `hour_cos` | Cosine encoding of hour of day |
| `day_sin` | Sine encoding of day of year |
| `day_cos` | Cosine encoding of day of year |

The target variable used during model development is `target_solar_next_hour`.

The dashboard accepts observation date and hour in IST. It converts the selected timestamp to UTC internally before calculating the time-based features, matching the model's training-time convention.

## Technology Stack

- **R** — data processing and machine-learning workflow
- **Shiny** — interactive dashboard
- **XGBoost** — next-hour prediction model
- **Random Forest** — comparison model
- **Linear Regression** — baseline comparison model
- **ggplot2** — model comparison visualization
- **DT** — evaluation results table

## Repository Structure

The dashboard expects the following core files and folders in the project root:

```text
Kerala_Solar_Forecasting/
├── data/
│   └── kerala_district_hourly_2023_2025.csv
├── output/
│   ├── xgboost_model_v2.rds
│   ├── model_features_v2.txt
│   └── model_evaluation_results_v2.csv
└── scripts/
    └── app.R
```

The model-evaluation CSV may use any one of the filenames supported by the app:

- `output/model_evaluation_results_v2.csv`
- `output/model_comparison_v2.csv`
- `output/model_evaluation_results.csv`

The dataset, saved model, feature list, and evaluation file must be present at the expected paths for the dashboard sections to work correctly.

## Run the Dashboard Locally

### 1. Install R

Install R for Windows, macOS, or Linux from [CRAN](https://cran.r-project.org/).

### 2. Install the required R packages

Open R or RStudio and run:

```r
install.packages(c("shiny", "ggplot2", "DT", "xgboost"))
```

### 3. Open the project root directory

Make sure the working directory is the `Kerala_Solar_Forecasting` project folder — the folder that contains `data`, `output`, and `scripts`.

### 4. Start the Shiny app

From PowerShell, while the current directory is the project root, run:

```powershell
Rscript .\scripts\app.R
```

Or, if Rscript is not on your PATH, use the full path to your R installation. For example:

```powershell
& "C:\Program Files\R\R-4.6.1\bin\Rscript.exe" ".\scripts\app.R"
```

The app will start in the R Shiny process and display its local URL in the console.

## Important Notes

- The dashboard uses a **saved XGBoost model**; it does not retrain the model when a user generates a forecast.
- Weather values are entered manually by the dashboard user.
- The app does not currently retrieve live weather observations or forecasts from an external service.
- Predictions are estimates from the trained model and depend on the quality and plausibility of the entered input values.
- The current forecast output is for the **next hour**, not a 24-hour future forecast.
- No public dashboard URL is provided because the app has not been deployed to a hosting platform.

## Future Improvements

- Integrate a reliable weather data source for automatic weather inputs.
- Deploy the Shiny dashboard so users can access it through a public URL.
- Explore sequence models such as LSTM and GRU for time-series forecasting.
- Evaluate additional features and forecasting strategies to improve generalization.

## License

Akhil A V

Integrated MSc Computer Science (Artificial Intelligence and Machine Learning)
Bharata Mata College, Mahatma Gandhi University

GitHub: https://github.com/akhilav-28
