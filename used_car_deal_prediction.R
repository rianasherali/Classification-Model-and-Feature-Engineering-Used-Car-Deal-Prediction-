#install/load
install.packages("rpart")
install.packages("rpart.plot")
library(rpart)
library(rpart.plot)

#load/adjust data
setwd("~/Desktop/data101")
train <- read.csv("CarsTrainNew.csv")
test <- read.csv("CarsTestNew+Truncated.csv")
train$Deal <- factor(train$Deal)
train$Location <- factor(train$Location)
test$Location  <- factor(test$Location, levels = levels(train$Location))

#feature engineering
train$LogPrice <- log(train$Price + 1)
test$LogPrice <- log(test$Price + 1)

train$LogDiff <- train$LogPrice - train$ValueBenchmark
test$LogDiff <- test$LogPrice - test$ValueBenchmark

train$LogDiff2 <- train$LogDiff^2
test$LogDiff2 <- test$LogDiff^2

#train and visualize model
control <- rpart.control(cp = 0.002, minsplit = 5, maxdepth = 15)

model <- rpart(
  Deal ~  Price + ValueBenchmark + Mileage + LogDiff,
  data = train,
  method = "class",
  control = control
)
rpart.plot(model)

#accuracy on train
train_pred <- predict(model, train, type="class")
mean(train_pred == train$Deal)

#cross validate
cv_results <- function(train, formula, control, n_iter = 5, train_fraction = 0.6, seed = 123) {  
  set.seed(seed)
  accuracies <- numeric(n_iter)
  
  for (i in 1:n_iter) { 
    train_idx <- sample(1:nrow(train), size = floor(train_fraction * nrow(train)))
    train_data <- train[train_idx, ]
    test_data  <- train[-train_idx, ]
    
    fold_model <- rpart(formula, data = train_data, method = "class", control = control)
    preds <- predict(fold_model, newdata = test_data, type = "class")
    accuracies[i] <- mean(preds == test_data$Deal)
  }
  
  return(list(fold_accuracies = accuracies, mean_accuracy = mean(accuracies), variance = var(accuracies)))
}

cv <- cv_results(train, Deal ~ Price + ValueBenchmark + Mileage + LogDiff, control, 10, 0.6)
cv

#predict on test
test_pred <- predict(model, test, type="class")

#submission
submission <- data.frame(ID = test$id, Target = test_pred)
write.csv(submission, "submission.csv", row.names = FALSE)

