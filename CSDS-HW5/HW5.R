# Question 1(b)
install.packages("reshape2")
library(reshape2)
verizon_wide <- read.csv("verizon_wide.csv")
verizon_long <- melt(verizon_wide, na.rm = TRUE, variable.name = "Type", value.name = "Time")

# Question 1(c)
head(verizon_long)
tail(verizon_long)

# Question 1(d)
verizon <- split(x = verizon_long$Time, f = verizon_long$Type)
plot(density(verizon$ILEC), col = "steelblue", lwd = 2, main = "ILEC vs. CLEC")
lines(density(verizon$CLEC), col = "darkred", lwd = 2)
legend(120, 0.1, lty = 1, c("ILEC", "CLEC"), col = c("steelblue", "darkred"))

# Question 2(b)
# (i)
t.test(verizon$CLEC, verizon$ILEC, alt = "greater", var.equal = TRUE, conf.level = 0.99)
# (ii)
t.test(verizon$CLEC, verizon$ILEC, alt = "greater", var.equal = FALSE, conf.level = 0.99)

# Question 2(c)
diff_obs <- mean(verizon$CLEC) - mean(verizon$ILEC)
permute_diff <- function(values, groups){
  permuted <- sample(values, replace = FALSE)
  grouped <- split(x = permuted, f = groups)
  diff_perm <- mean(grouped$CLEC) - mean(grouped$ILEC)
}

nperms <- 10000
permute_diffs <- replicate(nperms, permute_diff(verizon_long$Time, verizon_long$Type))
hist(permute_diffs, breaks = "fd", probability = TRUE)
lines(density(permute_diffs), lwd = 2)
abline(v = diff_obs, lty = "dashed")

p_1tailed <- sum(permute_diffs > diff_obs) / nperms
p_2tailed <- sum(abs(permute_diffs) > abs(diff_obs)) / nperms
cat("one-tailed p-value = ", p_1tailed, "\n")
cat("two-tailed p-value = ", p_2tailed, "\n")

# Question 3(a)
gt_eq <- function(a, b){
  ifelse(a>b, 1, ifelse(a<b, 0, 0.5))
}
W <- sum(outer(verizon$CLEC, verizon$ILEC, FUN = gt_eq))
cat("W statistic = ", W, "\n")

# Question 3(b)
n1 <- length(verizon$CLEC)
n2 <- length(verizon$ILEC)
wilcox_p_1tail <- 1 - pwilcox(W, n1, n2)
cat("W one-tailed p-value = ", wilcox_p_1tail, "\n")

# Question 3(c)
wilcox.test(verizon$CLEC, verizon$ILEC, alternative = "greater", conf.level = 0.99)

# Question 4(a)
norm_qq_plot <- function(values){
  probs1000 <- seq(0, 1, 0.001)
  q_vals <- quantile(values, probs = probs1000)
  q_norm <- qnorm(probs1000, mean(values), sd(values))
  plot(q_norm, q_vals, xlab="normal quantiles", ylab="values quantiles")
  abline(a=0, b=1 , col="red", lwd=2)
}

# Question 4(b)
set.seed(978234)
d1 <- rnorm(n=500, mean=15, sd=5)
d2 <- rnorm(n=200, mean=30, sd=5)
d3 <- rnorm(n=100, mean=45, sd=5)
d123 <- c(d1, d2, d3)

plot(density(d123))
norm_qq_plot(d123)

# Question 4(c)
norm_qq_plot(verizon$CLEC)
norm_qq_plot(verizon$ILEC)