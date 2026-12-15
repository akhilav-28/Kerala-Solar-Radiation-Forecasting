
# Kerala Solar Forecasting
# Graph 1: Average Solar Radiation by District

library(ggplot2)

# Load the original dataset
solar_data <- read.csv(
  "data/kerala_district_hourly_2023_2025.csv"
)

# Calculate district averages using available observations
district_summary <- aggregate(
  solar_radiation_Wm2 ~ district,
  data = solar_data,
  FUN = mean,
  na.action = na.omit
)

# Create the bar chart
p <- ggplot(
  district_summary,
  aes(
    x = reorder(district, solar_radiation_Wm2),
    y = solar_radiation_Wm2
  )
) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(
    title = "Average Solar Radiation by District in Kerala",
    x = "District",
    y = "Average Solar Radiation (W/m²)"
  ) +
  theme_minimal()

print(p)

# Save the graph
ggsave(
  "output/average_solar_radiation_by_district.png",
  plot = p,
  width = 9,
  height = 7,
  dpi = 300
)
