# Question 1
# read data and set some basic statistic
verizon_time <- read.csv("verizon.csv")$Time
verizon_mean <- mean(verizon_time)
version_size <- length(verizon_time)
version_sd <- sd(verizon_time)
version_se <- version_sd/sqrt(version_size) # standard error
hyp <- 7.6 # null hypothesis mean

# Question 1(a)
# visilize data
plot(density(verizon_time), col="blue", lwd = 2, main = "Veriton Repair Time")
abline(v = mean(verizon_time))

# estimate population mean
pop_CI <- verizon_mean + c(-2.58, 2.58)*version_se
cat("99% CI of population mean = ", pop_CI, "\n")

# t-statistic and p-value
t_stat <- (verizon_mean - hyp)/version_se
df <- version_size - 1    # degree of freedom
p_value <- 2*(1- pt(t_stat, df))   # two tail t-test 
cat("t statistic = ", t_stat, "p-value = ", p_value, "\n")

# Question 1(b)
set.seed(123)
num_boots <- 10000
bootstrap <- function(sample0, stat_func) {
  resample <- sample(sample0, size = length(sample0), replace = TRUE)
  stat_func(resample)
}

# Bootstrapped Percentile
boots_means <- replicate(num_boots, bootstrap(verizon_time, mean))
boots_means_CI <- quantile(boots_means, probs = c(0.005, 0.995))
cat("Bootstrapped Means 99% CI = ", boots_means_CI, "\n")

# Bootstrapped Difference of Means
boots_diffs <- replicate(num_boots, bootstrap(verizon_time, function(resample){mean(resample)-hyp}))
boots_diffs_CI <- quantile(boots_diffs, probs = c(0.005, 0.995))
cat("Bootstrapped Difference of Means 99% CI = ", boots_diffs_CI, "\n")

# Bootstrapped t-statistic
# function to calculate t-statistic
t_stats_func <- function(resample){
  (mean(resample)-hyp)/(sd(resample)/sqrt(length(resample)))
}

boots_t_stats <- replicate(num_boots, bootstrap(verizon_time, t_stats_func))
boots_t_stats_CI <- quantile(boots_t_stats, probs = c(0.005, 0.995))
cat("Bootstrapped t-statistics 99% CI = ", boots_t_stats_CI, "\n")

# plots of 3 bootstrapped distribution
plot(density(boots_means), col = "blue", lwd = 2, main = "Bootstrapped Percentile")
abline(v=boots_means_CI)

plot(density(boots_diffs), col = "green", lwd = 2, main = "Bootstrapped Difference of Means")
abline(v=boots_diffs_CI)

plot(density(boots_t_stats), col = "red", lwd = 2, main = "Bootstrapped t-statistic")
abline(v=boots_t_stats_CI)

# Question 1(c)
set.seed(123)
num_boots <- 10000
hyp_median <- 3.5
bootstrap_median <- function(sample0) {
  resample <- sample(sample0, size = length(sample0), replace = TRUE)
  median(resample)
}

boots_medians <- replicate(num_boots, bootstrap_median(verizon_time))

# Bootstrapped Percentile
boots_medians_CI <- quantile(boots_medians, probs = c(0.005, 0.995))
cat("Bootstrapped Medians 99% CI = ", boots_medians_CI, "\n")

# Bootstrapped Difference of of Medians
boots_median_diffs <- boots_medians - hyp_median
boots_median_diffs_CI <- quantile(boots_median_diffs, probs = c(0.005, 0.995))
cat("Bootstrapped Difference of of Medians 99% CI = ", boots_median_diffs_CI, "\n")

# plots of 3 bootstrapped distribution
plot(density(boots_medians), col = "blue", lwd = 2, main = "Bootstrapped Percentile")
abline(v=boots_medians_CI)

plot(density(boots_median_diffs), col = "red", lwd = 2, main = "Bootstrapped Difference of Medians")
abline(v=boots_median_diffs_CI)


# Question 2
library(compstatslib)
interactive_t_test()