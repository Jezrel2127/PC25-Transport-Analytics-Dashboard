d <- read.csv("data/rta_cleaned.csv", stringsAsFactors=FALSE)

# 1. Accident Severity
png("figures/accident_severity.png", width=1000, height=700)
barplot(
  table(d[["Accident_severity"]]),
  main="Accident Severity Distribution",
  xlab="Accident Severity",
  ylab="Number of Accidents",
  col="steelblue",
  las=1
)
dev.off()

# 2. Weather Conditions
png("figures/weather_conditions.png", width=1000, height=700)
barplot(
  sort(table(d[["Weather_conditions"]]), decreasing=TRUE),
  main="Accidents by Weather Condition",
  xlab="Weather Condition",
  ylab="Number of Accidents",
  col="darkseagreen",
  las=2
)
dev.off()

# 3. Road Surface
png("figures/road_surface.png", width=1000, height=700)
barplot(
  table(d[["Road_surface_conditions"]]),
  main="Accidents by Road Surface Condition",
  xlab="Road Surface",
  ylab="Number of Accidents",
  col="orange",
  las=2
)
dev.off()

# 4. Day of the Week
png("figures/accidents_by_day.png", width=1000, height=700)
barplot(
  table(d[["Day_of_week"]]),
  main="Accidents by Day of the Week",
  xlab="Day",
  ylab="Number of Accidents",
  col="skyblue",
  las=1
)
dev.off()

cat("\nAll four graphs generated successfully!\n")
