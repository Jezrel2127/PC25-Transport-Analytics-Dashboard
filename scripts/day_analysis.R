d <- read.csv("data/rta_cleaned.csv", stringsAsFactors=FALSE)

days <- as.data.frame(table(d[["Day_of_week"]]))
names(days) <- c("Day_of_Week", "Frequency")

days <- days[order(-days$Frequency), ]

days$Percentage <- round(
  days$Frequency / sum(days$Frequency) * 100, 2
)

print(days)

write.csv(
  days,
  "output/day_of_week_summary.csv",
  row.names=FALSE
)

cat("\nDay analysis saved successfully!\n")
