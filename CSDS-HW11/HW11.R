# data preparation
cars <- read.table("auto-data.txt", header = FALSE, na.strings = "?")
names(cars) <- c("mpg", "cylinders", "displacement", "horsepower", "weight", "acceleration", "model_year", "origin", "car_name")
cars_log <- with(cars, data.frame(log(mpg), log(cylinders), log(displacement),   log(horsepower), log(weight), log(acceleration),  model_year, origin))

# Question 1(a)
## i
log_weight_mean <- mean(cars_log$log.weight., na.rm = TRUE)
light_wt_cars <- subset(cars_log, log.weight. < log_weight_mean)
heavy_wt_cars <- subset(cars_log, log.weight. >= log_weight_mean)

## ii, iii
install.packages("ggplot2")
library(ggplot2)
ggplot(cars_log, aes(x = log.acceleration., y = log.mpg., color = log.weight. >= log_weight_mean)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", aes(linetype = log.weight. >= log_weight_mean)) +
  scale_color_manual(values = c("skyblue", "salmon"), labels = c("Light Cars", "Heavy Cars"), name = "Weight Group") +
  scale_linetype_manual(values = c("dashed", "solid"), labels = c("Light Cars", "Heavy Cars"), name = "Weight Group") +
  labs(title = "Relationship between Acceleration and MPG moderated by Weight",
       x = "Log Acceleration",
       y = "Log MPG") +
  theme_minimal()

# Question 1(b)
regr_lt_cars <- lm(log.mpg. ~ log.weight. + log.acceleration. + model_year + factor(origin), light_wt_cars)
summary(regr_lt_cars)

regr_hv_cars <- lm(log.mpg. ~ log.weight. + log.acceleration. + model_year + factor(origin), heavy_wt_cars)
summary(regr_hv_cars)

# Question 2(b)
## i
regr_cars <- lm(log.mpg. ~ log.weight. + log.acceleration. + model_year + factor(origin), cars_log)
summary(regr_cars)

## ii
regr_cars_wa <- lm(log.mpg. ~ log.weight. + log.acceleration. + model_year + factor(origin) + log.weight.*log.acceleration., cars_log)
summary(regr_cars_wa)

## iii
log.weight_mc <- scale(cars_log$log.weight., center = TRUE, scale = FALSE)
log.acceleration_mc <- scale(cars_log$log.acceleration., center = TRUE, scale = FALSE)
regr_cars_mc <- lm(log.mpg. ~ log.weight_mc + log.acceleration_mc + model_year + factor(origin) + log.weight_mc*log.acceleration_mc, cars_log)
summary(regr_cars_mc)

## iv
wt_x_ac <- cars_log$log.weight. * cars_log$log.acceleration.
interaction_regr <- lm(wt_x_ac ~ cars_log$log.weight. + cars_log$log.acceleration.)
interaction_ortho <- interaction_regr$residuals

regr_cars_ortho <- lm(log.mpg. ~ log.weight. + log.acceleration. + model_year + factor(origin) + interaction_ortho, cars_log)
summary(regr_cars_ortho)

# Question 2(c)
## raw
raw_cor <- round(cor(cbind(cars_log$log.weight., cars_log$log.acceleration., wt_x_ac)), 2)
colnames(raw_cor) <- c("weight", "acceleration", "interaction")
rownames(raw_cor) <- c("weight", "acceleration", "interaction")
raw_cor

## mean-centered
mc_cor <- round(cor(cbind(log.weight_mc, log.acceleration_mc, log.weight_mc*log.acceleration_mc)), 2)
colnames(mc_cor) <- c("weight", "acceleration", "interaction")
rownames(mc_cor) <- c("weight", "acceleration", "interaction")
mc_cor

## orthogonalized
ortho_cor <- round(cor(cbind(cars_log$log.weight., cars_log$log.acceleration., interaction_ortho)), 2)
colnames(ortho_cor) <- c("weight", "acceleration", "interaction")
rownames(ortho_cor) <- c("weight", "acceleration", "interaction")
ortho_cor

# Question 2(d)
library(compstatslib)
interactive_moderation_3d(log.mpg. ~ log.weight. * log.acceleration., cars_log)
plot_moderation_3d(log.mpg. ~ log.weight. * log.acceleration., cars_log, z_rot = 130, x_rot = -70)
plot_moderation_3d(log.mpg. ~ log.weight. * log.acceleration., cars_log, z_rot = 180, x_rot = -90)

# Question 3(a)
regr_model1 <- lm(log.weight. ~ log.cylinders., cars_log)
summary(regr_model1)

regr_model2 <- lm(log.mpg. ~ log.weight. + log.acceleration. + model_year + factor(origin), cars_log)
summary(regr_model2)

# Question 3(b)
indrt_ef <- regr_model1$coefficients[2] * regr_model2$coefficients[2]
cat("indirect effect of cylinders = ", indrt_ef, "\n")

# Question 3(c)
## i
boot_mediation <- function(model1, model2, dataset){
  boot_index <- sample(1:nrow(dataset), replace = TRUE)
  data_boot <- dataset[boot_index, ]
  regr1 <- lm(model1, data_boot)
  regr2 <- lm(model2, data_boot)
  return(regr1$coefficients[2] * regr2$coefficients[2])
}

set.seed(123)
indirect <- replicate(2000, boot_mediation(regr_model1, regr_model2, cars_log))
CI <- quantile(indirect, probs = c(0.025, 0.975))
cat("95% CI of the indirect effect = ", CI, "\n")

## ii
plot(density(indirect), col = "steelblue", lwd = 3, main = " distribution of indirect effect")
abline(v = quantile(indirect, probs = c(0.025, 0.975)), lty = "dashed")