# Customer Churn Prediction Model
# Author: Faheed Ibukun Lamid
# Date: April 2026

# Step 1 - Set working directory
setwd("C:/churn_project")

# Step 2 - Load libraries
library(caret)
library(randomForest)
library(ggplot2)

# Step 3 - Load data
data <- read.csv("Customer-Churn-Records.csv")

# Step 4 - Clean data
data <- data[, !names(data) %in% c("RowNumber", "CustomerId", "Surname")]
data$Exited <- as.factor(data$Exited)

# Step 5 - Split data
set.seed(123)
trainIndex <- createDataPartition(data$Exited, p = 0.8, list = FALSE)
trainData <- data[trainIndex, ]
testData <- data[-trainIndex, ]

# Step 6 - Build model
model <- randomForest(Exited ~ ., data = trainData, ntree = 100)

# Step 7 - Test accuracy
predictions <- predict(model, testData)
confusionMatrix(predictions, testData$Exited)

# Step 8 - Feature importance
importance(model)

# Step 9 - Graph 1 - Feature importance chart
importance_df <- data.frame(
  Factor = rownames(importance(model)),
  Importance = importance(model)[,1]
)
ggplot(importance_df, aes(x = reorder(Factor, Importance), y = Importance)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  coord_flip() +
  labs(title = "What Drives Customer Churn?",
       x = "Factor",
       y = "Importance Score") +
  theme_minimal()

# Step 10 - Graph 2 - Churn by age group
data$AgeGroup <- cut(as.numeric(as.character(data$Age)),
                     breaks = c(0, 30, 40, 50, 60, 100),
                     labels = c("Under 30", "30-40", "40-50", "50