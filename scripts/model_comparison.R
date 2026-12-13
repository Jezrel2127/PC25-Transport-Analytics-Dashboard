comparison <- data.frame(
  Model = c("Original Logistic Regression",
            "Weighted Logistic Regression"),
  Accuracy = c(0.8429, 0.5065),
  Precision = c(0.0000, 0.1848),
  Recall = c(0.0000, 0.6279),
  F1_Score = c(0.0000, 0.2855)
)

print(comparison)

write.csv(
  comparison,
  "output/model_comparison.csv",
  row.names=FALSE
)

cat("\nModel comparison saved successfully!\n")
