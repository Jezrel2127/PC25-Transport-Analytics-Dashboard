d <- read.csv("data/rta_cleaned.csv", stringsAsFactors=FALSE)

causes <- as.data.frame(table(d[["Cause_of_accident"]]))
names(causes) <- c("Accident_Cause", "Frequency")

causes <- causes[order(-causes$Frequency), ]

causes$Percentage <- round(
  causes$Frequency / sum(causes$Frequency) * 100, 2
)

print(head(causes, 15))

write.csv(
  causes,
  "output/accident_cause_summary.csv",
  row.names=FALSE
)

cat("\nAccident cause analysis saved successfully!\n")
