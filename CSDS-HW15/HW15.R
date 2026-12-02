# load packages & data preparation
install.packages(c("rpart", "knitr", "rpart.plot", "dplyr"))
library(rpart)
library(knitr)
library(rpart.plot)
library(dplyr)

insurance <- read.csv("insurance.csv", header = TRUE)
insurance <- na.omit(insurance)
str(insurance) # check data structure of insurance
# deal with categorical variable
insurance$sex <- as.factor(insurance$sex)
insurance$smoker <- as.factor(insurance$smoker)
insurance$region <- as.factor(insurance$region)
set.seed(87645)
insurance <- insurance[sample(1:nrow(insurance)), ] # shuffle the data

# Question 1(a)
ins_lm <- lm(charges ~ ., data = insurance)
kable(summary(ins_lm)$coefficients, digits = 4, caption = "Coefficients of OLS Regression")

# Question 1(b)
## i
ins_tree <- rpart(charges ~ ., data = insurance)
rpart.plot(ins_tree, type = 4, digits = 3)
summary(ins_tree)
## iv
rpart.rules(ins_tree)
kable(data.frame(
  "non-smoker, age < 43" = insurance %>% filter(smoker == "no" & age<43) %>% nrow(),
  "non-smoker, age >= 43" = insurance %>% filter(smoker == "no" & age>=43) %>% nrow(),
  "smoker, bmi < 30" = insurance %>% filter(smoker == "yes" & bmi<30) %>% nrow(),
  "smoker, bmi >= 30" = insurance %>% filter(smoker == "yes" & bmi>=30) %>% nrow(),
  check.names = FALSE
), caption = "Sample Counts per Leaf Group Conditions")

# Question 2
# recall the k-folds function in HW14
k_fold_mse <- function(formula, dataset, k, actuals, method = "lm"){
  # shuffle the data
  shuffle_order <- sample(1:nrow(dataset))
  shuffled_dataset <- dataset[shuffle_order, ]
  shuffled_actuals <- actuals[shuffle_order]
  fold_pred_errors <- sapply(1:k, \(i){
    fold_i_pred_error(i, k, formula, shuffled_dataset, shuffled_actuals, method = method)
  })
  pred_errors <- unlist(fold_pred_errors)
  sqrt(mean(pred_errors^2)) #RMSE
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

n <- nrow(insurance)
rmse_lm <- k_fold_mse(charges ~ ., insurance, n, insurance$charges, "lm")
rmse_tree <- k_fold_mse(charges ~ ., insurance, n, insurance$charges, "rpart")
kable(data.frame(
  "OLS regr" = rmse_lm,
  "decision tree" = rmse_tree,
  check.names = FALSE
), caption = "RMSEout for the models")

# split data into training and test set
set.seed(24684)
train_indices <- sample(1:n, 0.8*n)
train_set <- insurance[train_indices, ]
test_set <- insurance[-train_indices, ]

# Question 3(a)
bagged_learn <- function(model, dataset, b = 100){
  lapply(1:b, \(i){
    train_idx <- sample(1:nrow(dataset), nrow(dataset), replace = TRUE)
    train_set <- dataset[train_idx, ]
    train_model <- update(model, data = train_set)
  })
}
bagged_predict <- function(bagged_models, new_data){
  predictions <- lapply(bagged_models, \(x){
    predict(x, newdata = new_data)
  })
  as.data.frame(predictions) |> apply(1, mean)
}

# Question 3(b), (c)
rmse_out <- function(predictions, actuals){
  mean((actuals - predictions)^2) |> sqrt()
}

bagged_rmse_lm <- bagged_learn(ins_lm, train_set, b = 100) |>
  bagged_predict(test_set) |>
  rmse_out(test_set$charges)

bagged_rmse_tree <- bagged_learn(ins_tree, train_set, b = 100) |>
  bagged_predict(test_set) |>
  rmse_out(test_set$charges)

kable(data.frame(
  "bagged OLS regr" = bagged_rmse_lm,
  "bagged decision tree" = bagged_rmse_tree,
  check.names = FALSE
), caption = "Bagged RMSEout for the models")

# Question 4(a)
boosted_learn <- function(model, dataset, outcome, n = 100, rate = 0.1){
  predictors <- dataset[, !(names(dataset) %in% outcome)]
  res <- dataset[, outcome]
  models <- list()
  for(i in 1:n){
    this_model <- update(model, data = cbind(charges = res, predictors))
    pred <- predict(this_model, dataset)
    res <- res - rate * pred
    models[[i]] <- this_model
  }
  list(models = models, rate = rate)
}

boosted_predict <- function(boosted_learning, new_data){
  boosted_models <- boosted_learning$models
  rate <- boosted_learning$rate
  n <- nrow(new_data)
  predictions <- lapply(boosted_models, \(x){
    predict(x, newdata = new_data)
  })
  pred_frame <- as.data.frame(predictions) |> unname()
  apply(pred_frame, 1, \(x){
    sum(x * rate)
  })
}

# Question 4(b), (c)
boosted_rmse_lm <- boosted_learn(ins_lm, train_set, outcome = "charges", n = 1000, rate = 0.01) |>
  boosted_predict(test_set) |>
  rmse_out(test_set$charges)

boosted_rmse_tree <- boosted_learn(ins_tree, train_set, outcome = "charges", n = 1000, rate = 0.01) |>
  boosted_predict(test_set) |>
  rmse_out(test_set$charges)

kable(data.frame(
  "boosted OLS regr" = boosted_rmse_lm,
  "boosted decision tree" = boosted_rmse_tree,
  check.names = FALSE
), caption = "Boosted RMSEout for the models")

# Question 5
# split the data into 70:15:15
set.seed(35687)
n <- nrow(insurance)
n_train <- floor(0.7 * n)
n_val <- floor(0.15 * n)
n_test <- n - n_train - n_val

train_index <- sample(1:n, n_train)
remain_index <- setdiff(1:n, train_index)
val_index <- sample(remain_index, n_val)
test_index <- setdiff(remain_index, val_index)

train_set <- insurance[train_index, ]
val_set <- insurance[val_index, ]
test_set <- insurance[test_index, ]

# Question 5(a)
flag <- 0  # determine break loop or not
max_dep <- 1  # initial tree depth
rmse_tmp <- Inf  # initial RMSE value

while(flag == 0){
  ins_tree_bagged <- rpart(charges ~ ., data = train_set, cp = 0, maxdepth = max_dep)
  rmse <- bagged_learn(ins_tree_bagged, train_set, b = 100) |>
    bagged_predict(val_set) |>
    rmse_out(val_set$charges)
  cat("When depth is ", max_dep, ",the validation RMSE: ", round(rmse, 3), "\n")
  if(rmse <= rmse_tmp){
    rmse_tmp <- rmse
    max_dep <- max_dep + 1  # update the maximum depth
  }else{
    flag <- 1
  }
}

best_dep <- max_dep - 1
ins_tree_bagged_best <- rpart(charges ~ ., data = train_set, cp = 0, maxdepth = best_dep)
final_rmse_bagged <- bagged_learn(ins_tree_bagged_best, train_set, b = 100) |>
    bagged_predict(test_set) |>
    rmse_out(test_set$charges)
cat("final bagged RMSEout = ", final_rmse_bagged, "\n")

# Question 5(b)
rates <- seq(0.01, 0.20, by = 0.01)
rmse <- matrix(NA, nrow = 5, ncol = length(rates))
# k is max depth, and j is learning rate index
for(k in 1:5){
  ins_tree_boosted <- rpart(charges ~ ., data = train_set, cp = 0, maxdepth = k)
  for(j in 1:length(rates)){
    num_trees <- round(10 / rates[j])
    rmse[k, j] <- boosted_learn(ins_tree_boosted, train_set, outcome = "charges", n = num_trees, rate = rates[j]) |>
      boosted_predict(val_set) |>
      rmse_out(val_set$charges)
  }
}
# find minimum RMSE index
best_coord <- which(rmse == min(rmse), arr.ind = TRUE)
depth_min  <- best_coord[1, 1]  # Row coordinate corresponds to depth
rate_idx   <- best_coord[1, 2]  # Column coordinate corresponds to rate index

ins_tree_boosted_best <- rpart(charges ~ ., data = train_set, cp = 0, maxdepth = depth_min)
num_trees <- round(10/rates[rate_idx])
final_rmse_boosted <- boosted_learn(ins_tree_boosted_best, train_set, outcome = "charges", n = num_trees, rate = rates[rate_idx]) |>
    boosted_predict(test_set) |>
    rmse_out(test_set$charges)
cat("final boosted RMSEout = ", final_rmse_boosted, "\n")