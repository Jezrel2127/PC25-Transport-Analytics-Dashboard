d <- read.csv("data/rta_cleaned.csv", stringsAsFactors=FALSE)

d$Severe_Accident <- ifelse(
  d[["Accident_severity"]] %in% c("Fatal injury", "Serious Injury"),
  1, 0
)

model_data <- d[, c(
  "Severe_Accident",
  "Weather_conditions",
  "Road_surface_conditions",
  "Day_of_week",
  "Light_conditions",
  "Types_of_Junction",
  "Number_of_vehicles_involved",
  "Number_of_casualties"
)]

model_data <- na.omit(model_data)

set.seed(2027)

train_index <- sample(
  seq_len(nrow(model_data)),
  floor(0.80 * nrow(model_data))
)

train_data <- model_data[train_index, ]

model <- glm(
  Severe_Accident ~ .,
  data=train_data,
  family=binomial()
)

cat("\nLOGISTIC REGRESSION SUMMARY\n")
print(summary(model))

coef_table <- as.data.frame(summary(model)$coefficients)

coef_table$Variable <- rownames(coef_table)

names(coef_table) <- c(
  "Estimate", "Std_Error", "Z_Value", "P_Value", "Variable"
)

coef_table$Significance <- ifelse(
  coef_table$P_Value < 0.05,
  "Significant",
  "Not Significant"
)

coef_table <- coef_table[, c(
  "Variable", "Estimate", "Std_Error",
  "Z_Value", "P_Value", "Significance"
)]

cat("\nSIGNIFICANCE TEST RESULTS (Alpha = 0.05)\n")
print(coef_table, row.names=FALSE)

write.csv(
  coef_table,
  "output/logistic_significance_test.csv",
  row.names=FALSE
)

cat("\nSignificance test saved successfully!\n")
