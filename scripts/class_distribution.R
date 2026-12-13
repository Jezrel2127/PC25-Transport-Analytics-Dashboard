d <- read.csv("data/rta_cleaned.csv", stringsAsFactors=FALSE)

d$Severe_Accident <- ifelse(
  d[["Accident_severity"]] %in% c("Fatal injury", "Serious Injury"),
  1, 0
)

class_summary <- as.data.frame(
  table(d$Severe_Accident)
)

names(class_summary) <- c("Class", "Frequency")

class_summary$Percentage <- round(
  class_summary$Frequency / sum(class_summary$Frequency) * 100,
  2
)

print(class_summary)

write.csv(
  class_summary,
  "output/class_distribution.csv",
  row.names=FALSE
)

cat("\nClass distribution analysis completed!\n")
