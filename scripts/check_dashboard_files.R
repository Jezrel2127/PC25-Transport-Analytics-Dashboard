files <- c(
  "output/severity_summary.csv",
  "output/weather_summary.csv",
  "output/road_surface_summary.csv",
  "output/day_of_week_summary.csv",
  "output/accident_cause_summary.csv",
  "output/model_comparison.csv",
  "output/logistic_significance_test.csv"
)

for (f in files) {
  cat("\n==========", f, "==========\n")

  if (file.exists(f)) {
    d <- read.csv(f, check.names = FALSE)
    cat("Columns:\n")
    print(names(d))
    cat("First 2 rows:\n")
    print(head(d, 2))
  } else {
    cat("FILE NOT FOUND\n")
  }
}
