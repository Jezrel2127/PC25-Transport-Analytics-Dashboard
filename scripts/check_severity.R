d <- read.csv("data/rta_cleaned.csv", stringsAsFactors=FALSE)
cat("Rows:", nrow(d), "\n")
cat("Columns:", ncol(d), "\n")
print(table(d[["Accident_severity"]]))
