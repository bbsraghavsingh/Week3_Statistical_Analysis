# ==========================================
# WEEK 3 PROJECT
# Statistical Analysis and Predictive Modeling
# Dataset: mtcars
# ==========================================

# 1. Load Dataset
data(mtcars)
df <- mtcars

# 2. Dataset Information
cat("Dataset Dimensions:\n")
print(dim(df))

cat("\nDataset Structure:\n")
str(df)

cat("\nDataset Summary:\n")
summary(df)

# 3. Exploratory Data Analysis
cat("\nMean MPG:\n")
print(mean(df$mpg))

cat("\nMedian MPG:\n")
print(median(df$mpg))

cat("\nStandard Deviation:\n")
print(sd(df$mpg))

# 4. Correlation Analysis
cat("\nWeight vs MPG:\n")
print(cor.test(df$wt, df$mpg))

cat("\nHorsepower vs MPG:\n")
print(cor.test(df$hp, df$mpg))

# 5. Data Visualization
png("weight_vs_mpg.png")
plot(df$wt, df$mpg,
     main = "Weight vs Fuel Economy",
     xlab = "Weight",
     ylab = "Miles Per Gallon",
     col = "blue",
     pch = 19)
abline(lm(mpg ~ wt, data = df), col = "red")
dev.off()

# 6. Multiple Linear Regression
model <- lm(mpg ~ wt + hp, data = df)

cat("\nRegression Model:\n")
print(summary(model))

# 7. Normality Test
cat("\nShapiro-Wilk Test:\n")
print(shapiro.test(residuals(model)))

# 8. Residual Diagnostics
png("residual_diagnostics.png")
par(mfrow = c(2, 2))
plot(model)
dev.off()

# 9. Model Prediction
predictions <- predict(model, newdata = df)
actual <- df$mpg

# 10. Model Performance
RMSE <- sqrt(mean((actual - predictions)^2))
MAE <- mean(abs(actual - predictions))
R2 <- summary(model)$r.squared

cat("\nModel Performance:\n")
cat("RMSE:", RMSE, "\n")
cat("MAE:", MAE, "\n")
cat("R-Squared:", R2, "\n")

# 11. Leave-One-Out Cross Validation
n <- nrow(df)
loocv_pred <- numeric(n)

for (i in seq_len(n)) {
  train <- df[-i, ]
  test <- df[i, , drop = FALSE]
  
  fit <- lm(mpg ~ wt + hp, data = train)
  loocv_pred[i] <- predict(fit, newdata = test)
}

LOOCV_RMSE <- sqrt(mean((actual - loocv_pred)^2))
LOOCV_MAE <- mean(abs(actual - loocv_pred))

LOOCV_R2 <- 1 -
  sum((actual - loocv_pred)^2) /
  sum((actual - mean(actual))^2)

cat("\nCross Validation Results:\n")
cat("LOOCV RMSE:", LOOCV_RMSE, "\n")
cat("LOOCV MAE:", LOOCV_MAE, "\n")
cat("LOOCV R-Squared:", LOOCV_R2, "\n")

# 12. Save Predictions
write.csv(
  data.frame(Actual = actual,
             Predicted = predictions),
  "model_predictions.csv",
  row.names = FALSE
)

cat("\nWEEK 3 PROJECT COMPLETED SUCCESSFULLY!\n")