# Question 1
# data preparation
cars <- read.table("auto-data.txt", header = FALSE, na.strings = "?")
names(cars) <- c("mpg", "cylinders", "displacement", "horsepower", "weight", "acceleration", "model_year", "origin", "car_name")
cars_log <- with(cars, data.frame(log(mpg), log(cylinders), log(displacement),   log(horsepower), log(weight), log(acceleration),  model_year, origin))
cars_log <- na.omit(cars_log)

# Question 1(a)
## i 
car_pw <- cars_log[, c("log.cylinders.", "log.displacement.", "log.horsepower.", "log.weight.")]  # pw means power capacity of cars

## ii
n <- 4 # number of dimensions
car_pw_eigen <- eigen(cor(car_pw))
cat("Variance explained by PC1 = ", car_pw_eigen$values[1]/n, "\n")

## iii
car_pw_eigen$vectors[, 1]

# Question 1(b)
## i
car_pw_pca <- prcomp(car_pw)
scores <- car_pw_pca$x
cars_log$engine_magnitude <- scores[, 1]

## ii
pca_regr <- lm(log.mpg. ~ engine_magnitude + log.acceleration. + model_year + factor(origin) , cars_log)
summary(pca_regr)

## iii
# car_pw_scaled_eigen <- eigen(cor(car_pw))
# car_pw_scaled_eigen$vectors
cars_log_scaled <- as.data.frame(sapply(cars_log, scale))
cars_log_scaled$origin <- cars_log$origin
car_pw_scaled_pca <- prcomp(scale(car_pw))
scores_scaled <- car_pw_scaled_pca$x
cars_log_scaled$engine_magnitude <- scores_scaled[, 1]

pca_scaled_regr <- lm(log.mpg. ~ engine_magnitude + log.acceleration. + model_year + factor(origin) , cars_log_scaled)
summary(pca_scaled_regr)

# Question 2(a)
security <- read.csv("security_questions.csv")
security_pca <- prcomp(security, scale. = TRUE)
summary(security_pca)

# Question 2(b)
security_eigen <- eigen(cor(security))
security_eigen$values
screeplot(security_pca, type = "lines")
abline(h = 1, col = "red", lwd = 2, lty = "dashed")

# Question 2(c)
security_pca$rotation[, 1:5]


# Question 3
library(compstatslib)
interactive_pca()