# Question 1(a)
rnormal <- rnorm(n = 1000, mean = 940, sd =  190)
rnorm_std <- (rnormal - mean(rnormal))/sd(rnormal)
cat("mean = ", mean(rnorm_std), "sd = ", sd(rnorm_std), "\n")
plot(density(rnorm_std), col = "blue", lwd = 2, main = "rnorm_std")

# Question 1(b)
bookings <- read.table("first_bookings_datetime_sample.txt", header=TRUE)
bookings$datetime[1:9]
hours  <- as.POSIXlt(bookings$datetime, format="%m/%d/%Y %H:%M")$hour
mins   <- as.POSIXlt(bookings$datetime, format="%m/%d/%Y %H:%M")$min
minday <- hours*60 + mins
plot(density(minday), main="Minute (of the day) of first ever booking", col="blue", lwd=2)

minday_std <- (minday - mean(minday))/sd(minday)
cat("mean = ", mean(minday_std), "sd = ", sd(minday_std), "\n")

plot(density(minday), col = "blue", lwd = 2, main = "minday")
plot(density(minday_std), col = "blue", lwd = 2, main = "minday_std")

# Question 2(a)
library(compstatslib)
plot_sample_ci(num_samples = 100, sample_size = 100, pop_size = 10000, distr_func = rnorm, mean = 20, sd = 3)

# Quesiton 2(b)
plot_sample_ci(num_samples = 100, sample_size = 300, pop_size = 10000, distr_func = rnorm, mean = 20, sd = 3)

# Question 2(c)
plot_sample_ci(num_samples = 100, sample_size = 100, pop_size = 10000, distr_func = runif, min = -1, max = 1)

plot_sample_ci(num_samples = 100, sample_size = 300, pop_size = 10000, distr_func = runif, min = -1, max = 1)

# Question 3(a)
bookings <- read.table("first_bookings_datetime_sample.txt", header=TRUE)
bookings$datetime[1:9]
hours  <- as.POSIXlt(bookings$datetime, format="%m/%d/%Y %H:%M")$hour
mins   <- as.POSIXlt(bookings$datetime, format="%m/%d/%Y %H:%M")$min
minday <- hours*60 + mins

# (i)
CI_tra <- mean(minday) + c(-1.96, 1.96)*sd(minday)
cat("mean = ",mean(minday), "sd = ", sd(minday), "95% CI = ", CI_tra, "\n")

# (ii)
compute_sample_mean <- function(sample0) {
  resample <- sample(sample0, length(sample0), replace=TRUE)
  mean(resample)
}
mean_sample <- replicate(2000, compute_sample_mean(minday))

# (iii)
plot(density(mean_sample), col = "blue", lwd = 2, main = "mean of bootstrapped samples")

# (iv)
quantile(mean_sample, probs = c(0.025, 0.975))

# Question 3(b)
# (i)
cat("median = ", median(minday), "\n")

# (ii)
compute_sample_median <- function(sample0) {
  resample <- sample(sample0, length(sample0), replace=TRUE)
  median(resample)
}
median_sample <- replicate(2000, compute_sample_median(minday))

plot(density(median_sample), col = "blue", lwd = 2, main = "median of bootstrapped samples")

# (iii)
quantile(median_sample, probs = c(0.025, 0.975))
