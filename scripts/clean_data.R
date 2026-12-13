d <- read.csv("data/RTA Dataset.csv", stringsAsFactors=FALSE)

# Convert blank strings to NA
d[] <- lapply(d, function(x) {
  if (is.character(x)) {
    x[trimws(x) == ""] <- NA
  }
  x
})

# Fill missing categorical values with Unknown
for (col in names(d)) {
  if (is.character(d[[col]])) {
    d[[col]][is.na(d[[col]])] <- "Unknown"
  }
}

# Remove duplicate records
d <- d[!duplicated(d), ]

# Save cleaned dataset
write.csv(d, "data/rta_cleaned.csv", row.names=FALSE)

# Final summary
cat("CLEANED DATASET SUMMARY\n")
cat("Rows:", nrow(d), "\n")
cat("Columns:", ncol(d), "\n")
cat("Missing values:", sum(is.na(d)), "\n")
cat("Duplicates:", sum(duplicated(d)), "\n")
