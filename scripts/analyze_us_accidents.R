file <- "data/US_Accidents_March23.csv"

cat("Reading Start_Time column only...\n")

column_classes <- rep("NULL", 46)
column_classes[4] <- "character"

d <- read.csv(
  file,
  colClasses = column_classes,
  stringsAsFactors = FALSE
)

cat("TOTAL ROWS:", nrow(d), "\n")

dates <- as.POSIXct(
  d$Start_Time,
  format = "%Y-%m-%d %H:%M:%S",
  tz = "UTC"
)

cat("MISSING DATES:", sum(is.na(dates)), "\n")

valid_dates <- dates[!is.na(dates)]

if (length(valid_dates) == 0) {
  stop("No valid dates found.")
}

cat(
  "DATE RANGE:",
  format(min(valid_dates)),
  "to",
  format(max(valid_dates)),
  "\n"
)

monthly <- as.data.frame(
  table(format(valid_dates, "%Y-%m"))
)

names(monthly) <- c("Month", "Accidents")

cat("NUMBER OF MONTHS:", nrow(monthly), "\n")
print(head(monthly, 12))

write.csv(
  monthly,
  "output/us_accidents_monthly.csv",
  row.names = FALSE
)

cat("SUCCESS: Monthly CSV created.\n")
