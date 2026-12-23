#include the data cleaning file to use the cleaned data for visualization
source("DataCleaning.R")
df = read.csv("auto_mpg(cleaned).csv")
par(mfrow=c(2,3))

###histogram of fuel gallons###
hist(df$mpg, xlab = "gallons", main = "fuel consumption", col = "blue")

###scatter plots to compare distribution of an attribute based on another###
plot(df$weight, df$mpg, col = "blue", xlab="weight of car", ylab="fuel consumption", main="MPG based on weight")
plot(df$displacement, df$mpg, col = "blue", xlab="displacement", ylab="fuel consumption", main="MPG based on displacement")
plot(df$horsepower, df$displacement, col = "blue", xlab="horsepower", ylab="displacement", main="displacement based on horsepower")

###barplot for cars distribution by origin###
origin_count <- table(df$origin)
barplot(origin_count, col = "blue", main = "Cars by Origin", xlab = "Origin",ylab = "Number of Cars")

###boxplot for outliers###
boxplot(mpg ~ cylinders, data = df, col = "lightblue", main = "fuel consumption by cylinders", xlab = "cylinders", ylab = "MPG")

###remove non numeric columns###
df$car_name<-NULL 
df$origin<-as.factor(df$origin)
str(df)

###print correlation between mpg and other fields###
for (i in 2:7) {
  correlationvector <- cor(df$mpg, df[, i])
  print(paste("Correlation MPG and", names(df)[i], ":", correlationvector))
}

###draw a heatmap of the correlation matrix###
cormatrix <- cor(df[1:7])
heatmap(
  cormatrix,
  Rowv = NA, Colv = NA,  # keep variables in their original order
  scale = "none",
  col = colorRampPalette(c("blue", "white", "red"))(100),
  margins = c(8, 8),
  main = "Correlation Heatmap"
)