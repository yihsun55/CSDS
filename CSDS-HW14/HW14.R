# Data preparation
# Load the data and remove missing values 
cars <- read.table("auto-data.txt", header=FALSE, na.strings = "?") 
names(cars) <- c("mpg", "cylinders", "displacement", "horsepower", "weight", "acceleration", "model_year", "origin", "car_name") 
cars$car_name <- NULL 
cars <- na.omit(cars)

# IMPORTANT: Shuffle the rows of data in advance
set.seed(14867)
cars <- cars[sample(1:nrow(cars)),]

# DV and IV of formulas we are interested in 
cars_full <- mpg ~ cylinders + displacement + horsepower + weight + acceleration + model_year + factor(origin) 

cars_reduced <- mpg ~ weight + acceleration + model_year + factor(origin) 

cars_full_poly2 <- mpg ~ poly(cylinders, 2) + poly(displacement, 2) + poly(horsepower, 2) +  poly(weight, 2) + poly(acceleration, 2) + model_year + factor(origin) 

cars_reduced_poly2 <- mpg ~ poly(weight, 2) + poly(acceleration,2) + model_year + factor(origin) 

cars_reduced_poly6 <- mpg ~ poly(weight, 6) + poly(acceleration,6) + model_year + factor(origin) 

# Question 1
install.packages("rpart")
install.packages("knitr")
library(rpart)
library(knitr)

mse_in <- function(dataset, model, actuals){
  predictions <- predict(model, dataset)
  pred_error <- actuals - predictions
  mse <- mean(pred_error^2)
  mse
}

# 1. A full model (cars_full) using linear regression 
lm_full <- lm(cars_full, data = cars)
mse_in1 <- mse_in(cars, lm_full, cars$mpg)

# 2. A reduced model (cars_reduced) using linear regression 
lm_reduced <- lm(cars_reduced, data = cars)
mse_in2 <-mse_in(cars, lm_reduced, cars$mpg)

# 3. A full quadratic model (cars_full_poly2) using linear regression 
lm_poly2_full <- lm(cars_full_poly2, data = cars)
mse_in3 <- mse_in(cars, lm_poly2_full, cars$mpg)

# 4. A reduced quadratic model (cars_reduced_poly2) using linear regression 
lm_poly2_reduced <- lm(cars_reduced_poly2, data = cars)
mse_in4 <- mse_in(cars, lm_poly2_reduced, cars$mpg)

# 5. A reduced 6th order polynomial (cars_reduced_poly6) using linear regression 
lm_poly6_reduced <- lm(cars_reduced_poly6, data = cars)
mse_in5 <- mse_in(cars, lm_poly6_reduced, cars$mpg)

# 6. A full model (cars_full) using a regression tree 
rt_full <- rpart(cars_full, data = cars)
mse_in6 <- mse_in(cars, rt_full, cars$mpg)

# 7. A reduced model (cars_reduced) using a regression tree 
rt_reduced <- rpart(cars_reduced, data = cars)
mse_in7 <- mse_in(cars, rt_reduced, cars$mpg)

kable(data.frame(
  Model = c("lm_full", "lm_reduced", "lm_poly2_full", "lm_poly2_reduced", "lm_poly6_reduced", "rt_full", "rt_reduced"),
  MSE_in = c(mse_in1, mse_in2, mse_in3, mse_in4, mse_in5, mse_in6, mse_in7)
))

# Question 2(a)
set.seed(148963)
train_indices <- sample(1:nrow(cars), size = 0.7 * nrow(cars))
train_set <- cars[train_indices, ]
test_set <- cars[-train_indices, ]

# Question 2(b)
trained_model <- lm(cars_reduced, data = train_set)
trained_model$coefficients

# Question 2(c)
mpg_pred <- predict(trained_model, test_set)
mpg_actual <- test_set$mpg
mse_out <- mean((mpg_actual-mpg_pred)^2)

cat("MSE of in-sample (fitting error): ", mse_in(train_set, trained_model, train_set$mpg), "\n")
cat("MSE of out-of-sample (prediction error): ", mse_out, "\n")

# Question 2(d)
test_df <- data.frame(Actual_values = mpg_actual, Predicted_values = mpg_pred, Predictive_error = mpg_actual - mpg_pred)
head(test_df, 10)

# Question 3(a)
k_fold_mse <- function(formula, dataset, k, actuals, method = "lm"){
  # shuffle the data
  shuffle_order <- sample(1:nrow(dataset))
  shuffled_dataset <- dataset[shuffle_order, ]
  shuffled_actuals <- actuals[shuffle_order]
  fold_pred_errors <- sapply(1:k, \(i){
    fold_i_pred_error(i, k, formula, shuffled_dataset, shuffled_actuals, method = method)
  })
  pred_errors <- unlist(fold_pred_errors)
  mean(pred_errors^2)
}

fold_i_pred_error <- function(i, k, formula, dataset, actuals, method){
  folds <- cut(1:nrow(dataset), k, labels = FALSE)
  train_indices <- which(folds != i)
  train_set <- dataset[train_indices, ]
  test_set <- dataset[-train_indices, ]
  if(method == "rpart"){
    train_model <- rpart(formula, train_set)
  }else{
    train_model <- lm(formula, train_set)
  }
  predictions <- predict(train_model, test_set)
  actuals_test <- actuals[-train_indices]
  actuals_test - predictions
}

## i & ii
# 1. A full model (cars_full) using linear regression 
mse_out1 <- k_fold_mse(cars_full, cars, 10, cars$mpg, method = "lm")

# 2. A reduced model (cars_reduced) using linear regression 
mse_out2 <- k_fold_mse(cars_reduced, cars, 10, cars$mpg, method = "lm")

# 3. A full quadratic model (cars_full_poly2) using linear regression 
mse_out3 <- k_fold_mse(cars_full_poly2, cars, 10, cars$mpg, method = "lm")

# 4. A reduced quadratic model (cars_reduced_poly2) using linear regression 
mse_out4 <- k_fold_mse(cars_reduced_poly2, cars, 10, cars$mpg, method = "lm")

# 5. A reduced 6th order polynomial (cars_reduced_poly6) using linear regression 
mse_out5 <- k_fold_mse(cars_reduced_poly6, cars, 10, cars$mpg, method = "lm")

# 6. A full model (cars_full) using a regression tree 
mse_out6 <- k_fold_mse(cars_full, cars, 10, cars$mpg, method = "rpart")

# 7. A reduced model (cars_reduced) using a regression tree 
mse_out7 <- k_fold_mse(cars_reduced, cars, 10, cars$mpg, method = "rpart")

kable(data.frame(
  Model = c("lm_full", "lm_reduced", "lm_poly2_full", "lm_poly2_reduced", "lm_poly6_reduced", "rt_full", "rt_reduced"),
  MSE_in = c(mse_in1, mse_in2, mse_in3, mse_in4, mse_in5, mse_in6, mse_in7),
  MSE_out = c(mse_out1, mse_out2, mse_out3, mse_out4, mse_out5, mse_out6, mse_out7)
))

## iii
replicate(5, k_fold_mse(cars_full, cars, 10, cars$mpg, method = "lm"))
replicate(5, k_fold_mse(cars_full, cars, 10, cars$mpg, method = "rpart"))

# Question 3(b)
## ii
# 1. A full model (cars_full) using linear regression 
mse_out1_392 <- k_fold_mse(cars_full, cars, 392, cars$mpg, method = "lm")

# 2. A reduced model (cars_reduced) using linear regression 
mse_out2_392 <- k_fold_mse(cars_reduced, cars, 392, cars$mpg, method = "lm")

# 3. A full quadratic model (cars_full_poly2) using linear regression 
mse_out3_392 <- k_fold_mse(cars_full_poly2, cars, 392, cars$mpg, method = "lm")

# 4. A reduced quadratic model (cars_reduced_poly2) using linear regression 
mse_out4_392 <- k_fold_mse(cars_reduced_poly2, cars, 392, cars$mpg, method = "lm")

# 5. A reduced 6th order polynomial (cars_reduced_poly6) using linear regression 
mse_out5_392 <- k_fold_mse(cars_reduced_poly6, cars, 392, cars$mpg, method = "lm")

# 6. A full model (cars_full) using a regression tree 
mse_out6_392 <- k_fold_mse(cars_full, cars, 392, cars$mpg, method = "rpart")

# 7. A reduced model (cars_reduced) using a regression tree 
mse_out7_392 <- k_fold_mse(cars_reduced, cars, 392, cars$mpg, method = "rpart")

kable(data.frame(
  Model = c("lm_full", "lm_reduced", "lm_poly2_full", "lm_poly2_reduced", "lm_poly6_reduced", "rt_full", "rt_reduced"),
  MSE_out = c(mse_out1_392, mse_out2_392, mse_out3_392, mse_out4_392, mse_out5_392, mse_out6_392, mse_out7_392)
))

## iii
replicate(5, k_fold_mse(cars_full, cars, 392, cars$mpg, method = "lm"))
replicate(5, k_fold_mse(cars_full, cars, 392, cars$mpg, method = "rpart"))

## iv
kable(data.frame(
  Model = c("lm_full", "lm_reduced", "rt_full", "rt_reduced"),
  MSE_in = c(mse_in1, mse_in2, mse_in6, mse_in7),
  MSE_out = c(mse_out1_392, mse_out2_392, mse_out6_392, mse_out7_392)
))

## v
kable(data.frame(
  Model = c("lm_poly2_reduced", "lm_poly6_reduced"),
  MSE_in = c(mse_in4, mse_in5),
  MSE_out = c(mse_out4_392, mse_out5_392)
))
