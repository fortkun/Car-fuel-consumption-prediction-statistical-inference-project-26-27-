
# ==========================================
# 1. Load and prepare the dataset
# ==========================================

data <- read.csv("auto_mpg(cleaned).csv")

data$car_name <- NULL

# Convert categorical variables into factors
data$cylinders <- as.factor(data$cylinders)
data$origin <- as.factor(data$origin)


# ==========================================
# 2. Split the dataset
# ==========================================

set.seed(123)

id <- sample(seq_len(nrow(data)), 0.8 * nrow(data))

train <- data[id, ]
test <- data[-id, ]


# ==========================================
# 3. Create the evaluation function
# ==========================================

evaluate <- function(actual, predicted) {
  
  c(
    RMSE = sqrt(mean((actual - predicted)^2)),
    
    MAE = mean(abs(actual - predicted)),
    
    R2 = 1 - sum((actual - predicted)^2) /
      sum((actual - mean(actual))^2)
  )
}


# ==========================================
# 4. Create the results table
# ==========================================

results <- data.frame(
  Configuration = character(),
  RMSE = numeric(),
  MAE = numeric(),
  R2 = numeric()
)


# ==========================================
# 5. Train the model using all features
# ==========================================

model <- lm(mpg ~ ., data = train)

predictions <- predict(model, newdata = test)

baseline <- evaluate(test$mpg, predictions)

results <- rbind(
  results,
  data.frame(
    Configuration = "All_Features",
    RMSE = unname(baseline["RMSE"]),
    MAE = unname(baseline["MAE"]),
    R2 = unname(baseline["R2"])
  )
)


# ==========================================
# 6. Test the effect of removing each feature
# ==========================================

features <- c(
  "cylinders",
  "displacement",
  "horsepower",
  "weight",
  "acceleration",
  "model_year",
  "origin"
)

for (feature in features) {
  
  # Remove one feature from the training and testing data
  reduced_train <- train[, !names(train) %in% feature, drop = FALSE]
  
  reduced_test <- test[, !names(test) %in% feature, drop = FALSE]
  
  # Train a new model without that feature
  model <- lm(mpg ~ ., data = reduced_train)
  
  # Predict MPG using the reduced model
  predictions <- predict(model, newdata = reduced_test)
  
  # Evaluate the new model
  metrics <- evaluate(test$mpg, predictions)
  
  # Add the results to the table
  results <- rbind(
    results,
    data.frame(
      Configuration = paste0("Without_", feature),
      RMSE = unname(metrics["RMSE"]),
      MAE = unname(metrics["MAE"]),
      R2 = unname(metrics["R2"])
    )
  )
}


# ==========================================
# 7. Display the results
# ==========================================

print(results)


# ==========================================
# 8. Calculate the change in RMSE
# ==========================================

importance <- results

importance$RMSE_Change <- importance$RMSE - baseline["RMSE"]

# Keep All_Features first and sort the remaining features
importance <- importance[
  c(1, order(importance$RMSE_Change[-1], decreasing = TRUE) + 1),
]

print(importance)

# ==========================================
# 9. Export the results to a CSV file
# ==========================================

write.csv(importance, file = "Feature_Impact_Results.csv",row.names = FALSE)
