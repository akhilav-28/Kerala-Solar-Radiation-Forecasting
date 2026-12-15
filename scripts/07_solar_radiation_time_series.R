
# Kerala Solar Forecasting
# Graph 2: Solar Radiation Over Time

library(ggplot2)

# Load the original dataset
solar_data <- read.csv(
  "data/kerala_district_hourly_2023_2025.csv"
)

# Convert datetime to date-time format
solar_data$datetime <- as.POSIXct(
  solar_data$datetime,
  format = "%Y-%m-%d %H:%M:%S",
  tz = "UTC"
)

# Select one district for a clear time-series graph
district_name <- "Ernakulam"

district_data <- subset(
  solar_data,
  district == district_name
)

# Create the graph
p <- ggplot(
  district_data,
  aes(x = datetime, y = solar_radiation_Wm2)
) +
  geom_line(color = "steelblue", na.rm = TRUE) +
  labs(
    title = paste("Hourly Solar Radiation Over Time -", district_name),
    x = "Date",
    y = "Solar Radiation (W/m²)"
  ) +
  theme_minimal()

print(p)

# Save the graph
ggsave(
  "output/solar_radiation_time_series_ernakulam.png",
  plot = p,
  width = 11,
  height = 6,
  dpi = 300
)
