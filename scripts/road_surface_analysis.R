d <- read.csv("data/rta_cleaned.csv", stringsAsFactors=FALSE)

road <- as.data.frame(table(d[["Road_surface_conditions"]]))
names(road) <- c("Road_Condition", "Frequency")

road <- road[order(-road$Frequency), ]

road$Percentage <- round(
  road$Frequency / sum(road$Frequency) * 100, 2
)

print(road)

write.csv(road, "output/road_surface_summary.csv", row.names=FALSE)

cat("\nRoad surface analysis saved successfully!\n")
