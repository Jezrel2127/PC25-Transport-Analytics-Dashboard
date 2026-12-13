d <- read.csv("data/rta_cleaned.csv", stringsAsFactors=FALSE)

# Create binary target
d$Severe_Accident <- ifelse(
  d[["Accident_severity"]] %in% c("Fatal injury", "Serious Injury"),
  1, 0
)

# Select predictor variables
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

# Remove incomplete rows
model_data <- na.omit(model_data)

# Split data: 80% training, 20% testing
set.seed(2027)

train_index <- sample(
  seq_len(nrow(model_data)),
  size = floor(0.80 * nrow(model_data))
)

train_data <- model_data[train_index, ]
test_data <- model_data[-train_index, ]

# Train logistic regression
model <- glm(
  Severe_Accident ~ .,
  data = train_data,
  family = binomial()
)

# Predict test data
probabilities <- predict(model, newdata=test_data, type="response")

predictions <- ifelse(probabilities >= 0.5, 1, 0)

# Confusion matrix
actual <- test_data$Severe_Accident

confusion <- table(
  Actual = factor(actual, levels=c(0,1)),
  Predicted = factor(predictions, levels=c(0,1))
)

print(confusion)

# Evaluation metrics
TP <- confusion["1","1"]
TN <- confusion["0","0"]
FP <- confusion["0","1"]
FN <- confusion["1","0"]

accuracy <- (TP + TN) / sum(confusion)
precision <- ifelse(TP + FP == 0, 0, TP / (TP + FP))
recall <- ifelse(TP + FN == 0, 0, TP / (TP + FN))
f1 <- ifelse(precision + recall == 0, 0,
             2 * precision * recall / (precision + recall))

results <- data.frame(
  Metric=c("Accuracy", "Precision", "Recall", "F1 Score"),
  Value=round(c(accuracy, precision, recall, f1), 4)
)

print(results)

write.csv(results, "output/logistic_regression_metrics.csv",
          row.names=FALSE)

write.csv(as.data.frame.matrix(confusion),
          "output/logistic_confusion_matrix.csv")

cat("\nLogistic regression evaluation completed!\n")
