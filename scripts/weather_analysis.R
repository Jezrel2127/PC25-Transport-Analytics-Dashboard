d <- read.csv("data/rta_cleaned.csv", stringsAsFactors=FALSE)

weather <- as.data.frame(table(d[["Weather_conditions"]]))
names(weather) <- c("Weather_Condition", "Frequency")

weather <- weather[order(-weather$Frequency), ]

weather$Percentage <- round(
  weather$Frequency / sum(weather$Frequency) * 100, 2
)

print(weather)

write.csv(weather, "output/weather_summary.csv", row.names=FALSE)

cat("\nWeather analysis saved successfully!\n")
