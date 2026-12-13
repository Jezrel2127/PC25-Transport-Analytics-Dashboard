d <- read.csv("data/rta_cleaned.csv", stringsAsFactors=FALSE)

severity <- as.data.frame(table(d[["Accident_severity"]]))
names(severity) <- c("Accident_Severity", "Frequency")

severity$Percentage <- round(
  severity$Frequency / sum(severity$Frequency) * 100, 2
)

print(severity)

write.csv(
  severity,
  "output/severity_summary.csv",
  row.names=FALSE
)

cat("\nSeverity summary saved successfully!\n")
