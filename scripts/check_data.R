d <- read.csv("data/RTA Dataset.csv", stringsAsFactors=FALSE)

cat("ACCIDENT SEVERITY:\n")
print(table(d[["Accident_severity"]]))

cat("\nWEATHER CONDITIONS:\n")
print(sort(table(d[["Weather_conditions"]]), decreasing=TRUE))

cat("\nROAD SURFACE CONDITIONS:\n")
print(sort(table(d[["Road_surface_conditions"]]), decreasing=TRUE))
