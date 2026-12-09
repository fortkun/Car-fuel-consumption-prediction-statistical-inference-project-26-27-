
# Load cleaned data
data <- read.csv("my_cleaned_data.csv")
data$car_name <- NULL

# Split data
set.seed(123)
id <- sample(seq_len(nrow(data)), 0.8 * nrow(data))
train <- data[id, ]
test <- data[-id, ]

# 1. Linear Regression (Lab)
m1 <- lm(mpg ~ ., data = train)

# Model details (Lab 9)
summary(m1)

# Model coefficients
m1$coefficients

# Residuals
head(residuals(m1))

# Correlation between MPG and numeric variables
cor(train[, c("mpg", "displacement", "horsepower",
              "weight", "acceleration", "model_year")])

# Prediction
p1 <- predict(m1, test)


# 2. Logistic Regression (Lab)
train$class <- factor(ifelse(train$mpg >= 25, "High", "Low"),
                      levels = c("Low", "High"))
test$class <- factor(ifelse(test$mpg >= 25, "High", "Low"),
                     levels = c("Low", "High"))

m2 <- glm(class ~ . - mpg, data = train, family = binomial)

# Model details (Lab 9)
summary(m2)

# Confidence intervals
confint(m2)

# Predicted probabilities
probabilities <- predict(m2, test, type = "response")

# Convert probabilities to classes
p2 <- factor(ifelse(probabilities >= 0.5, "High", "Low"),
             levels = c("Low", "High"))

head(probabilities)


# 3. Decision Tree (AI)
library(rpart)
m3 <- rpart(mpg ~ . - class, data = train)
p3 <- predict(m3, test)


# 4. Random Forest (AI)
library(randomForest)
m4 <- randomForest(mpg ~ . - class, data = train, ntree = 500)
p4 <- predict(m4, test)


# Evaluation function
evaluate <- function(actual, predicted) {
  c(
    RMSE = sqrt(base::sum((actual - predicted)^2) / length(actual)),
    MAE = mean(abs(actual - predicted)),
    R2 = 1 - base::sum((actual - predicted)^2) /
      base::sum((actual - mean(actual))^2)
  )
}


# Compare regression models
results <- rbind(
  Linear_Regression = evaluate(test$mpg, p1),
  Decision_Tree = evaluate(test$mpg, p3),
  Random_Forest = evaluate(test$mpg, p4)
)

print(round(results, 3))


# Logistic Regression Accuracy
cat("Logistic Accuracy:",
    mean(p2 == test$class) * 100, "%\n")


# Save results
write.csv(results, "model_results.csv")


# Feature Impact Experiment

features <- setdiff(names(train), c("mpg", "class"))

# Full model
full_model <- lm(reformulate(features, "mpg"), data = train)

# Without weight
no_weight <- lm(reformulate(setdiff(features, "weight"), "mpg"),
                data = train)

# Without horsepower
no_horsepower <- lm(reformulate(setdiff(features, "horsepower"), "mpg"),
                    data = train)

# Compare results
feature_results <- rbind(
  All_Features = evaluate(test$mpg, predict(full_model, test)),
  Without_Weight = evaluate(test$mpg, predict(no_weight, test)),
  Without_Horsepower = evaluate(test$mpg, predict(no_horsepower, test))
)

print(round(feature_results, 3))
write.csv(feature_results, "feature_impact_results.csv")
