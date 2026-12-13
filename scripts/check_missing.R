d <- read.csv("data/rta_cleaned.csv", stringsAsFactors=FALSE)

missing_summary <- data.frame(
  Column = names(d),
  Missing = colSums(is.na(d)),
  Percentage = round(colMeans(is.na(d)) * 100, 2)
)

missing_summary <- missing_summary[order(-missing_summary$Missing), ]

print(missing_summary, row.names=FALSE)
