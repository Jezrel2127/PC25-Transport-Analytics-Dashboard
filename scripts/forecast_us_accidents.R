cat("US ACCIDENTS - FORECAST ANALYSIS\n")

monthly <- read.csv("output/us_accidents_monthly.csv")

monthly$Month <- as.Date(paste0(monthly$Month, "-01"))
monthly$Accidents <- as.numeric(monthly$Accidents)

monthly <- monthly[order(monthly$Month), ]
monthly$Trend <- seq_len(nrow(monthly))
monthly$MonthNumber <- as.integer(format(monthly$Month, "%m"))

n <- nrow(monthly)
train_n <- n - 12

train <- monthly[1:train_n, ]
test <- monthly[(train_n + 1):n, ]

cat("TOTAL MONTHS:", n, "\n")
cat("TRAINING MONTHS:", nrow(train), "\n")
cat("TEST MONTHS:", nrow(test), "\n")

# Train model using trend and monthly seasonality
model <- lm(
  log1p(Accidents) ~ Trend + factor(MonthNumber),
  data = train
)

predicted <- expm1(
  predict(model, newdata = test)
)

predicted <- pmax(0, predicted)

# Seasonal naive baseline: same month from previous year
baseline <- monthly$Accidents[(train_n + 1 - 12):(n - 12)]

actual <- test$Accidents

mae <- function(actual, predicted) {
  mean(abs(actual - predicted))
}

rmse <- function(actual, predicted) {
  sqrt(mean((actual - predicted)^2))
}

cat("\nMODEL EVALUATION\n")
cat("Model MAE:", round(mae(actual, predicted), 2), "\n")
cat("Model RMSE:", round(rmse(actual, predicted), 2), "\n")
cat("Seasonal Naive MAE:", round(mae(actual, baseline), 2), "\n")
cat("Seasonal Naive RMSE:", round(rmse(actual, baseline), 2), "\n")

comparison <- data.frame(
  Month = format(test$Month, "%Y-%m"),
  Actual = actual,
  Model_Predicted = round(predicted),
  Seasonal_Naive = baseline
)

write.csv(
  comparison,
  "output/forecast_test_results.csv",
  row.names = FALSE
)

# Fit final model using all 87 months
final_model <- lm(
  log1p(Accidents) ~ Trend + factor(MonthNumber),
  data = monthly
)

future <- data.frame(
  Trend = (n + 1):(n + 6),
  MonthNumber = rep(1:12, length.out = 6)
)

future$MonthNumber <- factor(
  future$MonthNumber,
  levels = levels(factor(monthly$MonthNumber))
)

future_prediction <- expm1(
  predict(final_model, newdata = future)
)

forecast <- data.frame(
  Month = format(
    seq(as.Date("2023-04-01"), by = "month", length.out = 6),
    "%Y-%m"
  ),
  Forecast_Accidents = round(pmax(0, future_prediction))
)

write.csv(
  forecast,
  "output/us_accidents_6_month_forecast.csv",
  row.names = FALSE
)

cat("\nSIX-MONTH FORECAST\n")
print(forecast)

cat("\nSUCCESS: Forecast files created.\n")
