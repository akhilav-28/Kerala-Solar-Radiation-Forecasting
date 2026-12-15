
prepared <- read.csv(
  "data/kerala_solar_forecasting_prepared.csv",
  stringsAsFactors = FALSE
)

cat("ORIGINAL DATETIME VALUES:\n")
print(head(prepared$datetime, 5))

cat("\nDATETIME STRUCTURE:\n")
str(prepared$datetime)

cat("\nPARSED DATETIME VALUES:\n")

parsed <- as.POSIXct(
  prepared$datetime,
  format = "%Y-%m-%d %H:%M:%S",
  tz = "UTC"
)

print(head(parsed, 5))

cat("\nMISSING AFTER PARSING:\n")
print(sum(is.na(parsed)))
