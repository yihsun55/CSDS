# data preparation
cars <- read.table("auto-data.txt", header=FALSE, na.strings = "?")
names(cars) <- c("mpg", "cylinders", "displacement", "horsepower", "weight", "acceleration", "model_year", "origin", "car_name")
cars_log <- with(cars, data.frame(log(mpg), log(cylinders), log(displacement),   log(horsepower), log(weight), log(acceleration),  model_year, origin))

# Question 1(a)
regr_log_mpg <- lm(log.mpg. ~ . - origin + factor(origin), cars_log, na.action = na.exclude)
summary(regr_log_mpg)

# Question 1(b)
## i
regr_wt <- lm(mpg ~ weight, cars, na.action = na.exclude)
summary(regr_wt)

## ii
regr_wt_log <- lm(log.mpg. ~ log.weight. , cars_log, na.action = na.exclude)
summary(regr_wt_log)

## iii
plot(density(regr_wt$residuals), main = "Residulas", col = "steelblue", lwd = 2)
plot(cars$weight, regr_wt$residuals, xlab = "weight", ylab = "residuals", main = "scatterplot of weight. vs. residuals")
abline(h=0, col = "red")

plot(density(regr_wt_log$residuals), main = "Log Residulas",col = "darkred", lwd = 2)
plot(cars_log$log.weight., regr_wt_log$residuals, xlab = "log.weight.", ylab = "residuals", main = "scatterplot of log.weight. vs. residuals")
abline(h=0, col = "red")

## vi
confint.lm(regr_wt_log, level = 0.95)

# Question 2(a)
regr_weight <- lm(log.weight. ~ log.cylinders. + log.displacement. + log.horsepower. + log.acceleration. + model_year + factor(origin), data=cars_log, na.action = na.exclude)
r2_weight <- summary(regr_weight)$r.squared
vif_weight <- 1 / (1 - r2_weight)
cat("VIF of log.weight. = ", vif_weight, "\n")

# Question 2(b)
install.packages("car")
library(car)

## i
regr_log <- lm(log.mpg. ~ log.cylinders. + log.displacement. + log.horsepower. + log.weight. + log.acceleration. + model_year + factor(origin), data=cars_log)
vif(regr_log)

## ii
regr_log <- lm(log.mpg. ~ log.cylinders. + log.horsepower. + log.weight. + log.acceleration. + model_year + factor(origin), data=cars_log)
vif(regr_log)

## iii
regr_log <- lm(log.mpg. ~ log.cylinders. + log.weight. + log.acceleration. + model_year + factor(origin), data=cars_log)
vif(regr_log)

regr_log <- lm(log.mpg. ~  log.weight. + log.acceleration. + model_year + factor(origin), data=cars_log)
vif(regr_log)

## iv
summary(regr_log)

# Question 3(a)
origin_colors = c("steelblue", "darkgreen", "darkred")
with(cars_log, plot(log.weight., log.mpg., pch=origin, col=origin_colors[origin]))

cars_us <- subset(cars_log, origin == 1)
wt_regr_us <- lm(log.mpg. ~ log.weight., data = cars_us)
abline(wt_regr_us, col = origin_colors[1], lwd = 2)

cars_euro <- subset(cars_log, origin == 2)
wt_regr_euro <- lm(log.mpg. ~ log.weight., data = cars_euro)
abline(wt_regr_euro, col = origin_colors[2], lwd = 2)

cars_japan <- subset(cars_log, origin == 3)
wt_regr_japan <- lm(log.mpg. ~ log.weight., data = cars_japan)
abline(wt_regr_japan, col = origin_colors[3], lwd = 2)