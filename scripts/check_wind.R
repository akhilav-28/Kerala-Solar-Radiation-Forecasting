
d <- read.csv("data/kerala_district_hourly_2023_2025.csv")

calculated_speed <- sqrt(
  d$wind_u_ms^2 + d$wind_v_ms^2
)

result <- data.frame(
  recorded_speed = d$wind_speed_ms,
  calculated_speed = calculated_speed,
  difference = d$wind_speed_ms - calculated_speed
)

print(head(result, 10))

cat(
  "Mean absolute difference:",
  mean(abs(result$difference), na.rm = TRUE),
  "\n"
)
