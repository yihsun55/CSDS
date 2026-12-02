# Question 1
library(compstatslib)
interactive_regression()

# Question 2(a)
salary <- read.csv("programmer_salaries.txt", sep = "\t")
salary_regr <- lm(Salary ~ Experience + Score + Degree, salary)
summary(salary_regr)
head(salary_regr$fitted.values, 5)
head(salary_regr$residuals, 5)

# Question 2(b)
## i
X <- matrix( , nrow = nrow(salary), ncol = 4)
X[ ,1] <- 1
X[ ,2] <- salary$Experience
X[ ,3] <- salary$Score
X[ ,4] <- salary$Degree
## ii
y <- salary$Salary
## iii
beta_hat <- solve(t(X) %*% X) %*% t(X) %*% y
beta_hat
## iv
y_hat <- X %*% beta_hat
res <- y - y_hat
head(y_hat, 5)
head(res, 5)
## v
SSR <- sum((y_hat - mean(y))^2)
SSE <- sum((y - y_hat)^2)
SST <- sum((y - mean(y))^2)
cat("SSR = ", SSR, "SSE = ", SSE, "SST = ", SST, "\n")

# Question 2(c)
## i
R_sqr1 <- SSR/SST
## ii
R_sqr2 <- (cor(y, y_hat))^2
cat("R square = ", R_sqr1, R_sqr2, "\n")

# Question 3(a)
auto <- read.table("auto-data.txt", header=FALSE, na.strings = "?")
names(auto) <- c("mpg", "cylinders", "displacement", "horsepower", "weight", "acceleration", "model_year", "origin", "car_name")
## i
library(tidyverse)
library(corrplot)

auto %>%
  select(where(is.numeric)) %>%
  cor(use = "pairwise.complete.obs") %>%
  round(2) %>%
  corrplot(method = "color", type = "upper",
           addCoef.col = "black", number.cex = 0.7,
           tl.cex = 0.8, tl.col = "black")

plot(auto$mpg, auto$cylinders, 
    main = "mpg vs. cylinders",
    xlab = "mpg",
    ylab = "cylinders")

plot(auto$mpg, auto$displacement, 
    main = "mpg vs. displacement",
    xlab = "mpg",
    ylab = "displacement")

plot(auto$mpg, auto$horsepower, 
    main = "mpg vs. horsepower",
    xlab = "mpg",
    ylab = "horsepower")

plot(auto$mpg, auto$weight, 
    main = "mpg vs. weight",
    xlab = "mpg",
    ylab = "weight")

plot(auto$mpg, auto$acceleration, 
    main = "mpg vs. acceleration",
    xlab = "mpg",
    ylab = "acceleration")

plot(auto$mpg, auto$model_year, 
    main = "mpg vs. model_year",
    xlab = "mpg",
    ylab = "model_year")

plot(auto$mpg, auto$origin, 
    main = "mpg vs. origin",
    xlab = "mpg",
    ylab = "origin")

## ii
cor_matrix <- cor(auto[ , colnames(auto) != "car_name"], use="pairwise.complete.obs")
round(cor_matrix, 2)

## v
abs(cor_matrix) > 0.7

# Question 3(b)
## i
auto_regr <- lm(mpg ~ . - origin + factor(origin) - car_name, auto)
summary(auto_regr)

# Question 3(c)
## i
auto_std <- as.data.frame(scale(auto[ , !colnames(auto) %in% c("origin", "car_name")]))
auto_std$origin <- factor(auto$origin)
auto_std_regr <- lm(mpg ~ ., auto_std)
summary(auto_std_regr)
## ii
cy <- lm(mpg ~ cylinders, auto_std)
summary(cy)
hp <- lm(mpg ~ horsepower, auto_std)
summary(hp)
ac <- lm(mpg ~ acceleration, auto_std)
summary(ac)
## iii
hist(auto_std_regr$residuals, main = "Histogram of residuals", xlab = "residuals", prob = TRUE, ylim=c(0,1), col = "lightblue")
lines(density(auto_std_regr$residuals))