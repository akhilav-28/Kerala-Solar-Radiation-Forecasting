
# ============================================================
# Kerala District-Wise Solar Radiation Forecasting
# Dataset-only Shiny dashboard
# Local dataset + saved XGBoost model
# No external API calls
# ============================================================


# 1. Required packages ---------------------------------------

required_packages <- c("shiny", "ggplot2", "DT", "xgboost")

missing <- required_packages[
  !vapply(
    required_packages,
    requireNamespace,
    logical(1),
    quietly = TRUE
  )
]

if (length(missing) > 0) {
  stop(
    "Install missing packages using install.packages(): ",
    paste(missing, collapse = ", ")
  )
}

library(shiny)
library(ggplot2)
library(DT)


# 2. Locate project files ------------------------------------

root <- getwd()

data_candidates <- c(
  file.path(
    root, "data",
    "kerala_district_hourly_2023_2025.csv"
  ),
  file.path(
    root,
    "kerala_district_hourly_2023_2025.csv"
  )
)

available_data <- data_candidates[file.exists(data_candidates)]

if (length(available_data) == 0) {
  stop(
    "Dataset not found. Check the CSV filename in the data folder."
  )
}

data_path <- available_data[1]

model_path <- file.path(
  root, "output", "xgboost_model_v2.rds"
)

features_path <- file.path(
  root, "output", "model_features_v2.txt"
)

if (!file.exists(model_path)) {
  stop("Saved XGBoost model not found: ", model_path)
}

if (!file.exists(features_path)) {
  stop("Model feature list not found: ", features_path)
}


# 3. Load dataset and saved model ----------------------------

dat <- read.csv(
  data_path,
  stringsAsFactors = FALSE
)

model <- readRDS(model_path)

features <- trimws(
  readLines(features_path, warn = FALSE)
)

features <- features[nzchar(features)]

# Required features for the forecast inputs.
forecast_required_features <- c(
  "solar_radiation_Wm2", "temperature_C", "dewpoint_C",
  "rainfall_mm", "wind_u_ms", "wind_v_ms", "wind_speed_ms",
  "hour_sin", "hour_cos", "day_sin", "day_cos"
)

missing_forecast_features <- setdiff(forecast_required_features, features)
if (length(missing_forecast_features) > 0) {
  stop(
    "Saved model feature list is missing: ",
    paste(missing_forecast_features, collapse = ", ")
  )
}

needed <- c(
  "datetime",
  "district",
  "solar_radiation_Wm2",
  "temperature_C",
  "dewpoint_C",
  "rainfall_mm",
  "wind_u_ms",
  "wind_v_ms",
  "wind_speed_ms"
)

missing_cols <- setdiff(needed, names(dat))

if (length(missing_cols) > 0) {
  stop(
    "Dataset is missing columns: ",
    paste(missing_cols, collapse = ", ")
  )
}

# Dataset timestamps use UTC.
dat$datetime <- as.POSIXct(
  dat$datetime,
  format = "%Y-%m-%d %H:%M:%S",
  tz = "UTC"
)

dat <- dat[!is.na(dat$datetime), ]

dat <- dat[
  order(dat$district, dat$datetime),
]


# 4. Recreate model time features ----------------------------

hr <- as.integer(
  format(dat$datetime, "%H", tz = "UTC")
)

dy <- as.integer(
  format(dat$datetime, "%j", tz = "UTC")
)

dat$hour_sin <- sin(2 * pi * hr / 24)
dat$hour_cos <- cos(2 * pi * hr / 24)

dat$day_sin <- sin(2 * pi * dy / 365.25)
dat$day_cos <- cos(2 * pi * dy / 365.25)

missing_features <- setdiff(features, names(dat))

if (length(missing_features) > 0) {
  stop(
    "Dataset is missing model features: ",
    paste(missing_features, collapse = ", ")
  )
}

districts <- sort(unique(dat$district))


# 5. Load model evaluation results ---------------------------

metric_candidates <- c(
  file.path(
    root, "output",
    "model_evaluation_results_v2.csv"
  ),
  file.path(
    root, "output",
    "model_comparison_v2.csv"
  ),
  file.path(
    root, "output",
    "model_evaluation_results.csv"
  )
)

available_metrics <- metric_candidates[
  file.exists(metric_candidates)
]

if (length(available_metrics) > 0) {
  metrics <- tryCatch(
    read.csv(
      available_metrics[1],
      check.names = FALSE
    ),
    error = function(e) data.frame()
  )
} else {
  metrics <- data.frame()
}

if (nrow(metrics) > 0 && !"Model" %in% names(metrics)) {
  names(metrics)[1] <- "Model"
}


# 6. Identify the R-squared column ---------------------------

r2_candidates <- c(
  "R2",
  "R²",
  "R-squared",
  "R_squared",
  "R_squared_test",
  "R2_test"
)

r2_matches <- intersect(
  r2_candidates,
  names(metrics)
)

if (length(r2_matches) > 0) {
  r2_column <- r2_matches[1]
} else {
  r2_column <- NULL
}


# 7. XGBoost prediction function -----------------------------

predict_xgb <- function(row) {

  # Preserve the model's original feature order.
  x <- row[, features, drop = FALSE]

  for (nm in features) {
    x[[nm]] <- as.numeric(x[[nm]])
  }

  mx <- as.matrix(x)

  if (!all(is.finite(mx))) {
    stop(
      "Selected historical record contains missing ",
      "or invalid model inputs."
    )
  }

  storage.mode(mx) <- "double"

  as.numeric(
    predict(model, newdata = mx)
  )
}


# 8. Current India time --------------------------------------

get_current_ist <- function() {
  format(
    Sys.time(),
    "%d %B %Y, %I:%M:%S %p",
    tz = "Asia/Kolkata"
  )
}


# 9. Dashboard user interface ---------------------------------

ui <- fluidPage(

  tags$head(
    tags$style(HTML("
      body {
        background: #f3f6fb;
        color: #172b4d;
        font-family: 'Segoe UI', Arial, sans-serif;
      }

      .container-fluid {
        max-width: 1440px;
        padding: 24px 30px 40px 30px;
      }

      .dashboard-header {
        display: flex;
        justify-content: space-between;
        align-items: center;
        gap: 20px;
        padding: 28px 32px;
        margin-bottom: 24px;
        color: #ffffff;
        border-radius: 18px;
        background: linear-gradient(120deg, #103b5c 0%, #176b87 60%, #23899a 100%);
        box-shadow: 0 10px 28px rgba(16, 59, 92, 0.16);
      }

      .header-eyebrow {
        margin-bottom: 8px;
        color: #bfe7ed;
        font-size: 11px;
        font-weight: 700;
        letter-spacing: 1.8px;
      }

      .dashboard-header h2 {
        margin: 0;
        color: #ffffff;
        font-size: 27px;
        font-weight: 700;
      }

      .header-subtitle {
        margin-top: 8px;
        color: #d7edf2;
        font-size: 13px;
      }

      .header-chip {
        flex: 0 0 auto;
        padding: 12px 18px;
        border: 1px solid rgba(255,255,255,0.28);
        border-radius: 12px;
        background: rgba(255,255,255,0.12);
        text-align: center;
      }

      .header-chip span {
        display: block;
        color: #c5e8ed;
        font-size: 10px;
        font-weight: 700;
        letter-spacing: 1.4px;
      }

      .header-chip strong {
        display: block;
        margin-top: 3px;
        color: #ffffff;
        font-size: 16px;
      }

      .nav-tabs {
        border-bottom: 1px solid #dce5ef;
      }

      .nav-tabs > li > a {
        padding: 13px 22px;
        color: #587087;
        font-weight: 600;
        border: 0;
        border-radius: 10px 10px 0 0;
      }

      .nav-tabs > li > a:hover {
        color: #176b87;
        background: #eaf1f7;
        border: 0;
      }

      .nav-tabs > li.active > a,
      .nav-tabs > li.active > a:hover,
      .nav-tabs > li.active > a:focus {
        color: #176b87;
        background: transparent;
        border: 0;
        border-bottom: 3px solid #176b87;
      }

      .tab-content {
        padding-top: 22px;
      }

      .tab-page {
        display: flex;
        flex-direction: column;
        gap: 20px;
      }

      .clock-card {
        display: flex;
        justify-content: space-between;
        align-items: center;
        gap: 16px;
        padding: 16px 22px;
        background: #e8f3f7;
        border: 1px solid #d2e7ed;
        border-radius: 14px;
      }

      .clock-label {
        color: #587087;
        font-size: 11px;
        font-weight: 700;
        letter-spacing: 1.1px;
        text-transform: uppercase;
      }

      .clock-zone {
        margin-top: 3px;
        color: #176b87;
        font-size: 15px;
        font-weight: 700;
      }

      #current_clock {
        color: #123b55;
        font-size: 17px;
        font-weight: 700;
        text-align: right;
      }

      .dashboard-card {
        padding: 24px 26px;
        background: #ffffff;
        border: 1px solid #e0e8f0;
        border-radius: 16px;
        box-shadow: 0 5px 18px rgba(31, 55, 80, 0.045);
      }

      .section-heading {
        display: flex;
        align-items: flex-start;
        gap: 12px;
        margin-bottom: 20px;
      }

      .section-number {
        display: inline-flex;
        align-items: center;
        justify-content: center;
        flex: 0 0 32px;
        width: 32px;
        height: 32px;
        color: #176b87;
        background: #e7f3f6;
        border-radius: 9px;
        font-size: 12px;
        font-weight: 800;
      }

      .section-heading h4 {
        margin: 1px 0 0 0;
        color: #173b56;
        font-size: 17px;
        font-weight: 700;
      }

      .section-heading p {
        margin: 5px 0 0 0;
        color: #718397;
        font-size: 12px;
      }

      .control-label {
        margin-bottom: 7px;
        color: #40566b;
        font-size: 12px;
        font-weight: 600;
      }

      .form-control {
        height: 40px;
        color: #23384d;
        background: #fbfdff;
        border: 1px solid #d7e1eb;
        border-radius: 8px;
        box-shadow: none;
      }

      .form-control:focus {
        border-color: #4b9db0;
        box-shadow: 0 0 0 3px rgba(23, 107, 135, 0.10);
      }

      .form-group {
        margin-bottom: 18px;
      }

      .input-note {
        margin-top: 12px;
        padding: 11px 13px;
        color: #587087;
        background: #f3f8fb;
        border-left: 3px solid #7bb7c4;
        border-radius: 7px;
        font-size: 12px;
      }

      .action-row {
        display: flex;
        align-items: center;
        gap: 12px;
        margin-top: 4px;
      }

      .btn-primary {
        padding: 11px 22px;
        color: #ffffff;
        background: #176b87;
        border: 1px solid #176b87;
        border-radius: 9px;
        font-size: 13px;
        font-weight: 700;
        box-shadow: 0 4px 10px rgba(23, 107, 135, 0.15);
      }

      .btn-primary:hover,
      .btn-primary:focus {
        color: #ffffff;
        background: #10566e;
        border-color: #10566e;
      }

      .result-heading {
        margin: 0 0 15px 0;
        color: #173b56;
        font-size: 17px;
        font-weight: 700;
      }

      .dashboard-card h3 {
        margin-top: 0;
        margin-bottom: 18px;
        color: #173b56;
        font-size: 19px;
        font-weight: 700;
      }

      table.dataTable thead th {
        color: #38536b;
        background: #f1f6fa;
        border-bottom: 1px solid #dce6ef;
      }

      .dataTables_wrapper {
        color: #40566b;
      }

      @media (max-width: 767px) {
        .container-fluid { padding: 14px 12px 28px 12px; }
        .dashboard-header { align-items: flex-start; padding: 22px 20px; }
        .dashboard-header h2 { font-size: 21px; }
        .header-chip { padding: 9px 12px; }
        .dashboard-card { padding: 19px 16px; }
        .clock-card { align-items: flex-start; flex-direction: column; }
        #current_clock { text-align: left; }
      }
    "))
  ),

  div(
    class = "dashboard-header",
    div(
      div(class = "header-eyebrow", "KERALA  |  SOLAR ENERGY"),
      h2("District-Wise Solar Radiation Forecasting"),
      div(class = "header-subtitle", "Machine learning prediction dashboard")
    ),
    div(
      class = "header-chip",
      span("PREDICTION MODEL"),
      strong("XGBoost")
    )
  ),

  tabsetPanel(

    # Forecast page ------------------------------------------

    tabPanel(
      "Forecast",

      div(
        class = "tab-page",

        div(
          class = "clock-card",
          div(
            div(class = "clock-label", "CURRENT LOCAL TIME"),
            div(class = "clock-zone", "India Standard Time (IST)")
          ),
          textOutput("current_clock")
        ),

        div(
          class = "dashboard-card",
          div(
            class = "section-heading",
            span(class = "section-number", "01"),
            div(
              h4("Location and observation time"),
              p("Choose the district and observation timestamp.")
            )
          ),

          fluidRow(
            column(
              4,
              selectInput(
                "forecast_district",
                "Select district",
                choices = districts,
                selected = if ("Ernakulam" %in% districts) {
                  "Ernakulam"
                } else {
                  districts[1]
                }
              )
            ),
            column(
              4,
              dateInput(
                "forecast_date",
                "Observation date (IST)",
                value = as.Date(
                  format(Sys.time(), "%Y-%m-%d", tz = "Asia/Kolkata")
                )
              )
            ),
            column(
              4,
              selectInput(
                "forecast_hour",
                "Observation hour (IST)",
                choices = setNames(
                  sprintf("%02d", 0:23),
                  sprintf("%02d:00", 0:23)
                ),
                selected = sprintf(
                  "%02d",
                  as.integer(format(Sys.time(), "%H", tz = "Asia/Kolkata"))
                )
              )
            )
          )
        ),

        div(
          class = "dashboard-card",
          div(
            class = "section-heading",
            span(class = "section-number", "02"),
            div(
              h4("Weather observations"),
              p("Provide the weather values for the selected observation time.")
            )
          ),

          fluidRow(
            column(
              6,
              numericInput(
                "forecast_solar",
                "Current solar radiation (W/m²)",
                value = 0,
                min = 0,
                max = 1500,
                step = 1
              )
            ),
            column(
              6,
              numericInput(
                "forecast_temperature",
                "Temperature (°C)",
                value = 25,
                step = 0.1
              )
            )
          ),

          fluidRow(
            column(
              6,
              numericInput(
                "forecast_dewpoint",
                "Dew point (°C)",
                value = 20,
                step = 0.1
              )
            ),
            column(
              6,
              numericInput(
                "forecast_rainfall",
                "Rainfall (mm)",
                value = 0,
                min = 0,
                step = 0.1
              )
            )
          ),

          fluidRow(
            column(
              6,
              numericInput(
                "forecast_wind_u",
                "Wind U component (m/s)",
                value = 0,
                step = 0.1
              )
            ),
            column(
              6,
              numericInput(
                "forecast_wind_v",
                "Wind V component (m/s)",
                value = 0,
                step = 0.1
              )
            )
          ),

          fluidRow(
            column(
              6,
              numericInput(
                "forecast_wind_speed",
                "Wind speed (m/s)",
                value = 0,
                min = 0,
                step = 0.1
              )
            ),
            column(
              6,
              div(
                class = "input-note",
                "Time-based model features are calculated automatically."
              )
            )
          ),

          div(
            class = "action-row",
            actionButton(
              "generate_forecast",
              "Generate Forecast",
              class = "btn-primary"
            )
          )
        ),

        div(
          class = "dashboard-card",
          h4(class = "result-heading", "Forecast result"),
          uiOutput("forecast_result")
        )
      )
    ),

    # Model evaluation tab -----------------------------------

    tabPanel(
      "Model evaluation",

      div(
        class = "tab-page",
        div(
          class = "dashboard-card",
          h3("Model evaluation results"),
          DTOutput("metrics_table")
        ),
        div(
          class = "dashboard-card",
          h3("Model comparison: MAE, RMSE and R-squared"),
          plotOutput(
            "comparison_plot",
            height = "420px"
          )
        )
      )
    )
  )
)


# 10. Dashboard server ---------------------------------------

server <- function(input, output, session) {

  # Live India clock; refresh every second.
  output$current_clock <- renderText({
    invalidateLater(1000, session)
    get_current_ist()
  })

  # Generate the next-hour forecast from user-entered observations.
  forecast_result <- eventReactive(
    input$generate_forecast,
    {
      values <- list(
        solar_radiation = input$forecast_solar,
        temperature = input$forecast_temperature,
        dewpoint = input$forecast_dewpoint,
        rainfall = input$forecast_rainfall,
        wind_u = input$forecast_wind_u,
        wind_v = input$forecast_wind_v,
        wind_speed = input$forecast_wind_speed
      )

      missing_inputs <- names(values)[
        vapply(values, function(x) {
          is.null(x) ||
            length(x) != 1 ||
            is.na(x) ||
            !is.finite(x)
        }, logical(1))
      ]

      validate(
        need(
          !is.null(input$forecast_district) &&
            input$forecast_district %in% districts,
          "Please select a district."
        ),
        need(
          length(missing_inputs) == 0,
          paste(
            "Please enter valid values for:",
            paste(missing_inputs, collapse = ", ")
          )
        ),
        need(
          input$forecast_solar >= 0,
          "Solar radiation cannot be negative."
        ),
        need(
          input$forecast_rainfall >= 0,
          "Rainfall cannot be negative."
        ),
        need(
          input$forecast_wind_speed >= 0,
          "Wind speed cannot be negative."
        )
      )

      # The user enters local Kerala time (IST).
      # Convert to UTC for time features, matching model training.
      observation_text <- paste(
        as.character(input$forecast_date),
        paste0(input$forecast_hour, ":00:00")
      )

      observation_time <- as.POSIXct(
        observation_text,
        format = "%Y-%m-%d %H:%M:%S",
        tz = "Asia/Kolkata"
      )

      validate(
        need(
          !is.na(observation_time),
          "Please select a valid observation date and hour (IST)."
        )
      )

      hour_value <- as.integer(
        format(observation_time, "%H", tz = "UTC")
      )
      day_value <- as.integer(
        format(observation_time, "%j", tz = "UTC")
      )

      # Prepare one row using the exact saved-model feature names.
      forecast_row <- as.data.frame(
        as.list(setNames(rep(NA_real_, length(features)), features)),
        check.names = FALSE
      )

      forecast_row$solar_radiation_Wm2 <- as.numeric(input$forecast_solar)
      forecast_row$temperature_C <- as.numeric(input$forecast_temperature)
      forecast_row$dewpoint_C <- as.numeric(input$forecast_dewpoint)
      forecast_row$rainfall_mm <- as.numeric(input$forecast_rainfall)
      forecast_row$wind_u_ms <- as.numeric(input$forecast_wind_u)
      forecast_row$wind_v_ms <- as.numeric(input$forecast_wind_v)
      forecast_row$wind_speed_ms <- as.numeric(input$forecast_wind_speed)

      # Calculate the four cyclic time features automatically.
      forecast_row$hour_sin <- sin(2 * pi * hour_value / 24)
      forecast_row$hour_cos <- cos(2 * pi * hour_value / 24)
      forecast_row$day_sin <- sin(2 * pi * day_value / 365.25)
      forecast_row$day_cos <- cos(2 * pi * day_value / 365.25)

      prediction <- max(0, predict_xgb(forecast_row))

      list(
        district = input$forecast_district,
        observation_time = observation_time,
        prediction_time = observation_time + 3600,
        predicted_value = prediction
      )
    },
    ignoreInit = TRUE
  )

  # Display the forecast in a styled result card.
  output$forecast_result <- renderUI({

    r <- forecast_result()

    # Helpful placeholder before the first forecast is generated.
    if (is.null(r)) {
      return(
        tags$div(
          style = paste(
            "padding: 20px;",
            "border: 1px dashed #b8c7d6;",
            "border-radius: 12px;",
            "background: #f8fafc;",
            "color: #64748b;",
            "text-align: center;"
          ),
          tags$div(
            style = "font-size: 16px; font-weight: 600; margin-bottom: 5px;",
            "Your forecast will appear here"
          ),
          tags$div(
            style = "font-size: 13px;",
            "Enter the observation values and select Generate Forecast."
          )
        )
      )
    }

    tags$div(
      style = paste(
        "background: #ffffff;",
        "border: 1px solid #dbe5ee;",
        "border-left: 6px solid #176B87;",
        "border-radius: 14px;",
        "padding: 22px 24px;",
        "margin: 10px 0 18px 0;",
        "box-shadow: 0 4px 14px rgba(15, 23, 42, 0.06);"
      ),

      tags$div(
        style = paste(
          "font-size: 11px;",
          "font-weight: 700;",
          "letter-spacing: 1.2px;",
          "color: #176B87;",
          "text-transform: uppercase;"
        ),
        "SOLAR RADIATION FORECAST"
      ),

      tags$div(
        style = "font-size: 15px; color: #475569; margin-top: 5px;",
        paste("District:", r$district)
      ),

      tags$div(
        style = "display: flex; align-items: baseline; flex-wrap: wrap; gap: 10px; margin: 17px 0 20px 0;",
        tags$span(
          style = "font-size: 38px; line-height: 1.15; font-weight: 750; color: #0f2f46;",
          formatC(
            r$predicted_value,
            format = "f",
            digits = 2,
            big.mark = ","
          )
        ),
        tags$span(
          style = "font-size: 16px; font-weight: 600; color: #64748b;",
          "W/m²"
        )
      ),

      tags$div(
        style = "font-size: 13px; font-weight: 600; color: #334155; margin-bottom: 10px;",
        "Predicted next-hour solar radiation"
      ),

      tags$div(
        style = "display: flex; flex-wrap: wrap; gap: 12px;",

        tags$div(
          style = paste(
            "flex: 1 1 220px;",
            "background: #f1f6fa;",
            "border-radius: 9px;",
            "padding: 12px 14px;"
          ),
          tags$div(
            style = "font-size: 11px; color: #64748b; font-weight: 700; text-transform: uppercase; margin-bottom: 5px;",
            "Observation time (IST)"
          ),
          tags$div(
            style = "font-size: 14px; color: #1e293b; font-weight: 600;",
            format(
              r$observation_time,
              "%d %b %Y, %I:%M %p",
              tz = "Asia/Kolkata"
            )
          )
        ),

        tags$div(
          style = paste(
            "flex: 1 1 220px;",
            "background: #f1f6fa;",
            "border-radius: 9px;",
            "padding: 12px 14px;"
          ),
          tags$div(
            style = "font-size: 11px; color: #64748b; font-weight: 700; text-transform: uppercase; margin-bottom: 5px;",
            "Prediction time (IST)"
          ),
          tags$div(
            style = "font-size: 14px; color: #1e293b; font-weight: 600;",
            format(
              r$prediction_time,
              "%d %b %Y, %I:%M %p",
              tz = "Asia/Kolkata"
            )
          )
        )
      )
    )
  })


  # Evaluation results table ---------------------------------

  output$metrics_table <- renderDT({

    validate(
      need(
        nrow(metrics) > 0,
        "Saved model evaluation CSV not found. Check the output folder."
      )
    )

    datatable(
      metrics,
      rownames = FALSE,
      options = list(
        paging = FALSE,
        searching = FALSE,
        info = FALSE,
        ordering = FALSE,
        scrollX = TRUE,
        dom = "t"
      )
    )
  })


  # Single graph: MAE, RMSE and R-squared --------------------

  output$comparison_plot <- renderPlot({

    validate(
      need(
        nrow(metrics) > 0,
        "Model evaluation results are unavailable."
      )
    )

    validate(
      need(
        all(c("Model", "MAE", "RMSE") %in% names(metrics)),
        "Evaluation file must contain Model, MAE and RMSE."
      )
    )

    # Locate R-squared column.
    r2_candidates <- c(
      "R2",
      "R²",
      "R-squared",
      "R_squared",
      "R_squared_test",
      "R2_test"
    )

    r2_matches <- intersect(
      r2_candidates,
      names(metrics)
    )

    validate(
      need(
        length(r2_matches) > 0,
        paste(
          "R-squared column not found in the evaluation CSV."
        )
      )
    )

    r2_column <- r2_matches[1]

    # Combine the three evaluation metrics.
    comparison <- rbind(

      data.frame(
        Model = metrics$Model,
        Metric = "MAE",
        Value = as.numeric(metrics$MAE)
      ),

      data.frame(
        Model = metrics$Model,
        Metric = "RMSE",
        Value = as.numeric(metrics$RMSE)
      ),

      data.frame(
        Model = metrics$Model,
        Metric = "R-squared",
        Value = as.numeric(metrics[[r2_column]])
      )
    )

    # Set the requested legend order.
    comparison$Metric <- factor(
      comparison$Metric,
      levels = c("MAE", "RMSE", "R-squared")
    )

    comparison <- comparison[
      is.finite(comparison$Value),
    ]

    validate(
      need(
        nrow(comparison) > 0,
        "No valid evaluation values are available to plot."
      )
    )

    ggplot(
      comparison,
      aes(
        x = Model,
        y = Value,
        fill = Metric
      )
    ) +

      geom_col(
        position = position_dodge(width = 0.8),
        width = 0.7
      ) +

      labs(
        title = "Model performance comparison",
        x = "Model",
        y = "Metric value",
        fill = "Evaluation metric"
      ) +

      theme_minimal(base_size = 12) +

      theme(
        axis.text.x = element_text(
          angle = 15,
          hjust = 1
        ),
        legend.position = "top"
      )
  })
}


# 11. Launch dashboard --------------------------------------

shinyApp(
  ui = ui,
  server = server
)
