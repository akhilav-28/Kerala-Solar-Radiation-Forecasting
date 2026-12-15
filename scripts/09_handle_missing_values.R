
# Kerala Solar Forecasting
# Stage 9: Prepare valid forecasting observations

solar_data <- read.csv(
  "data/kerala_solar_forecasting_prepared.csv"
)

# Remove rows without a known current or next-hour target.
# Do not invent solar-radiation measurements.
model_data <- subset(
  solar_data,
  !is.na(solar_radiation_Wm2) &
  !is.na(target_solar_next_hour)
)

# Save usable observations for modelling
write.csv(
  model_data,
  "data/kerala_solar_model_data.csv",
  row.names = FALSE
)

cat("Model dataset prepared.\n")
cat("Rows retained:", nrow(model_data), "\n")
cat(
  "Rows removed due to missing current or next-hour solar values:",
  nrow(solar_data) - nrow(model_data),
  "\n"
)
