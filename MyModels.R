# Load cleaned data
data <- read.csv("auto_mpg(cleaned).csv")
data$car_name <- NULL

set.seed(42)
id <- sample(seq_len(nrow(data)), 0.8 * nrow(data))
train <- data[id, ]
test <- data[-id, ]

m1 <- lm(mpg ~ ., data = train)
m1
summary(m1)
attributes(m1)
m1$coefficients
head(residuals(m1))
cor(train[, c("mpg", "displacement", "horsepower", "weight", "acceleration", "model_year")])
p1 <- predict(m1, newdata = test)

train$class <- factor(ifelse(train$mpg >= 25, "High", "Low"), levels = c("Low", "High"))
test$class <- factor(ifelse(test$mpg >= 25, "High", "Low"), levels = c("Low", "High"))

m2 <- glm(class ~ . - mpg, data = train, family = binomial)
summary(m2)
confint(m2)

prob <- predict(m2, newdata = test, type = "response")
p2 <- factor(ifelse(prob >= 0.5, "High", "Low"), levels = c("Low", "High"))

evaluate <- function(actual, predicted) {
  c(
    RMSE = sqrt(mean((actual - predicted)^2)),
    MAE = mean(abs(actual - predicted)),
    R2 = 1 - sum((actual - predicted)^2) / sum((actual - mean(actual))^2)
  )
}

linear_results <- evaluate(test$mpg, p1)
logistic_accuracy <- mean(p2 == test$class) * 100

print(round(linear_results, 3))
print(logistic_accuracy)

results <- data.frame(
  Model = c("Linear Regression", "Logistic Regression"),
  RMSE = c(linear_results["RMSE"], NA),
  MAE = c(linear_results["MAE"], NA),
  R2 = c(linear_results["R2"], NA),
  Accuracy = c(NA, logistic_accuracy)
)

print(results)
write.csv(results, "model_results.csv", row.names = FALSE)
