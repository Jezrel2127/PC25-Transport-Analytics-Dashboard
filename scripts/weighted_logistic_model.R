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
  size=floor(0.80 * nrow(model_data))
)

train_data <- model_data[train_index, ]
test_data <- model_data[-train_index, ]

# Calculate class weights using training data only
class_counts <- table(train_data$Severe_Accident)

class_weights <- nrow(train_data) /
  (2 * as.numeric(class_counts))

names(class_weights) <- names(class_counts)

train_weights <- class_weights[
  as.character(train_data$Severe_Accident)
]

# Train weighted logistic regression
model <- glm(
  Severe_Accident ~ .,
  data=train_data,
  family=binomial(),
  weights=train_weights
)

probabilities <- predict(
  model,
  newdata=test_data,
  type="response"
)

# Use 0.5 threshold initially
predictions <- ifelse(probabilities >= 0.5, 1, 0)

confusion <- table(
  Actual=factor(test_data$Severe_Accident, levels=c(0,1)),
  Predicted=factor(predictions, levels=c(0,1))
)

print(confusion)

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
  Metric=c("Accuracy","Precision","Recall","F1 Score"),
  Value=round(c(accuracy,precision,recall,f1),4)
)

print(results)

write.csv(
  results,
  "output/weighted_logistic_metrics.csv",
  row.names=FALSE
)

write.csv(
  as.data.frame.matrix(confusion),
  "output/weighted_logistic_confusion_matrix.csv"
)

cat("\nWeighted logistic regression completed!\n")
