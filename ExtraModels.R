# install.packages(c("randomForest", "xgboost", "e1071"))
library(randomForest)
library(xgboost)
library(e1071)
library(emeans)
#base cleaned data frame
cleaneddf <- read.csv("auto_mpg(cleaned).csv")
print(head(cleaneddf),5)

<<<<<<< HEAD
#remove non numeric columns
cleaneddf$car_name<-NULL 
cleaneddf$origin<-as.factor(cleaneddf$origin)
str(cleaneddf)

#print correlation between mpg and other fields
for (i in 2:7) {
  correlationvector <- cor(cleaneddf$mpg, cleaneddf[, i])
  print(paste("Correlation MPG and", names(cleaneddf)[i], ":", correlationvector))
}

#draw a heatmap of the correlation matrix
cormatrix <- cor(cleaneddf[1:7])
heatmap(
  cormatrix,
  Rowv = NA, Colv = NA,  # keep variables in their original order
  scale = "none",         #negative              #positive
  col = colorRampPalette(c("blue", "white", "red"))(100),
  margins = c(8, 8),
  main = "Correlation Heatmap"
)

=======
>>>>>>> fbd05722b6bd3840952aa7dba3c886eb3638ec06
#making a train & test datasets 
set.seed(42)

train_idx <- sample(seq_len(nrow(cleaneddf)), size = floor(0.8 * nrow(cleaneddf)))
trainDatadf <- cleaneddf[train_idx, , drop = FALSE]
testDatadf  <- cleaneddf[-train_idx, , drop = FALSE]
print(str(trainDatadf))
print(str(testDatadf))

#1)random forest
RandomForest <- randomForest(mpg ~ ., data = trainDatadf, ntree = 100)
predictionsRF <- predict(RandomForest, newdata = testDatadf)
print("==== Random Forest test metrics ====")
RFMetricsTest <- data.frame(
  predicted_mpg = round(predictionsRF, 2),
  actual_mpg    = testDatadf$mpg,
  residual      = round(predictionsRF - testDatadf$mpg, 2)
)
print(paste("RMSE: ", round(sqrt(mean((predictionsRF - testDatadf$mpg)^2)), 4)))
print(paste("MAE: ", round(mean(abs(predictionsRF - testDatadf$mpg)), 4)))
print(paste("R-squared: ", round((1 - sum((predictionsRF - testDatadf$mpg)^2) / sum((testDatadf$mpg - mean(testDatadf$mpg))^2)),4)))

#2) XGBoost
trainMatrix <- model.matrix(mpg ~ ., data = trainDatadf)[, -1, drop = FALSE]
testMatrix <- model.matrix(mpg ~ ., data = testDatadf)[, -1, drop = FALSE]
XGBoost <- xgboost(
  data = trainMatrix,
  label = trainDatadf$mpg,
  objective = "reg:squarederror",
  #based on tune 4
  max_depth = 6,#depth of a single tree
  eta = 0.05,#learning rate
  nround = 300,#number of training rounds
)

# print("=== XGBoost training metrics ===")
# train_predictions <- predict(XGBoost, newdata = trainMatrix)
# XGBMetrics <- data.frame(
#   predicted_mpg = round(train_predictions, 2),
#   actual_mpg    = trainDatadf$mpg,
#   residual      = round(train_predictions - trainDatadf$mpg, 2)
# )
#tuning(1):max_depth = 4,eta = 0.1,nround = 500
#tuning(1):RMSE:0.122253765507119,MAE:0.090145773476305,R-squared:0.999745734017955
#tuning(2):max_depth = 4,eta = 0.05,nround = 150
#tuning(2):RMSE:0.979466685628587,MAE:0.739560113852016,R-squared:0.983679137379593
#tuning(3):max_depth = 4,eta = 0.05,nround = 300
#tuning(3):RMSE: 0.666109579013549,MAE:0.490374491999324,R-squared:0.99245159611835
#tuning(4):max_depth = 6,eta = 0.05,nround = 300
#tuning(4):RMSE:0.159351539151111,MAE:0.112912647259502,R-squared:0.999568007411057
# print(paste("RMSE:", sqrt(mean((train_predictions - trainDatadf$mpg)^2))))
# print(paste("MAE:", mean(abs(train_predictions - trainDatadf$mpg))))
# print(paste("R-squared:", 1 - sum((train_predictions - trainDatadf$mpg)^2) / sum((trainDatadf$mpg - mean(trainDatadf$mpg))^2)))

print("==== XGBoost test metrics ====")
predictionsXGB <- predict(XGBoost, newdata = testMatrix )
XGBMetricsTest <- data.frame(
  predicted_mpg = round(predictionsXGB, 2),
  actual_mpg    = testDatadf$mpg,
  residual      = round(predictionsXGB - testDatadf$mpg, 2)
)
#test based on tune 4 #RMSE:2.538,MAE:1.79,R^2=0.9
print(paste("RMSE: ", round(sqrt(mean((predictionsXGB - testDatadf$mpg)^2)), 4)))
print(paste("MAE: ", round(mean(abs(predictionsXGB - testDatadf$mpg)), 4)))
print(paste("R-squared: ", round((1 - sum((predictionsXGB - testDatadf$mpg)^2) / sum((testDatadf$mpg - mean(testDatadf$mpg))^2)),4)))

#3) SVM
SVMtrainDatadf <- trainDatadf
SVMTestDatadf <- testDatadf
#mpg 3 classes lw anta 22al mn Q1=25% low , Q3=75% high lw mbnhom mid 
q1 <- quantile(cleaneddf$mpg, 1/4, type = 2, names = FALSE) #17
q3 <- quantile(cleaneddf$mpg, 3/4, type = 2, names = FALSE) #29
# print(paste("Q1: ",q1," Q3: ",q3))
# print(head(cleaneddf),5) 
#high= alot of miles per gallon, low=bad consumption 
SVMtrainDatadf$MPGConsumptionTag<-as.factor(ifelse(trainDatadf$mpg < q1,"low",ifelse(trainDatadf$mpg > q3,"high","medium")))
SVMTestDatadf$MPGConsumptionTag<-as.factor(ifelse(testDatadf$mpg < q1,"low",ifelse(testDatadf$mpg > q3,"high","medium")))

SVM <- svm(MPGConsumptionTag ~ ., data = SVMtrainDatadf[-1])
SVMPredictions <- predict(SVM, newdata = SVMTestDatadf[-1])
print("==== SVM confusion matrix ====")
confusionMatrix <- table(Predicted = SVMPredictions, Actual = SVMTestDatadf$MPGConsumptionTag)
print(confusionMatrix)
print("==== SVM test metrics ====")
classes <- colnames(confusionMatrix)
metrics <- data.frame(
  Class     = classes,
  Precision = round(sapply(classes, function(c) confusionMatrix[c, c] / sum(confusionMatrix[c, ])), 4),
  Recall    = round(sapply(classes, function(c) confusionMatrix[c, c] / sum(confusionMatrix[, c])), 4),
  row.names = NULL
)
print(metrics)
accuracy <- sum(diag(confusionMatrix)) / sum(confusionMatrix)
print(paste("Accuracy:", round(accuracy, 4)))

#4)E-means clustering(FAISS 2026)
print("==== E-means clustering metrics ====")
x_train_num <- model.matrix(~cylinders+displacement+horsepower+
weight+acceleration+model_year+origin-1,data=trainDatadf)

x_test_num  <- model.matrix(~cylinders+displacement+horsepower+
weight+acceleration+model_year+origin-1,data = testDatadf)

x_train_scaled <- scale(x_train_num)

x_test_scaled  <- scale(x_test_num,
                        center = attr(x_train_scaled, "scaled:center"),
                        scale  = attr(x_train_scaled, "scaled:scale"))

k <- 3

em_fit <- emeans(x_train_scaled, centers = k, epochs = 10, nstart = 10)

km_fit <- kmeans(x_train_scaled, centers = k, nstart = 10)

# Compare total within-cluster sum of squares (lower = tighter clusters)
wss_comparison <- data.frame(
  Model        = c("emeans", "kmeans"),
  tot.withinss = c(em_fit$tot.withinss, km_fit$tot.withinss),
  betweenss    = c(em_fit$betweenss,    km_fit$betweenss),
  row.names    = NULL
)
print(wss_comparison, row.names = FALSE)

# Compare cluster sizes side-by-side
size_comparison <- data.frame(
  Cluster = seq_len(k),
  emeans  = as.integer(em_fit$size),
  kmeans  = as.integer(km_fit$size)
)
print(size_comparison, row.names = FALSE)

# Optional: cross-tabulate cluster assignments between both methods
print(table(emeans_cluster = em_fit$cluster, kmeans_cluster = km_fit$cluster))