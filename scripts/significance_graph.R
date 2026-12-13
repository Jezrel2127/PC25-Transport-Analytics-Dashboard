results <- read.csv(
  "output/logistic_significance_test.csv",
  stringsAsFactors=FALSE
)

results <- results[results$Variable != "(Intercept)", ]

results <- results[order(results$P_Value), ]

png(
  "figures/logistic_significance.png",
  width=1400,
  height=1000
)

par(mar=c(5, 18, 4, 2))

barplot(
  -log10(results$P_Value),
  names.arg=results$Variable,
  horiz=TRUE,
  las=1,
  main="Logistic Regression: Predictor Significance",
  xlab="-log10(P-value)",
  col=ifelse(results$P_Value < 0.05, "steelblue", "gray"),
  cex.names=0.65
)

abline(v=-log10(0.05), col="red", lty=2, lwd=2)

dev.off()

cat("Significance graph generated successfully!\n")
