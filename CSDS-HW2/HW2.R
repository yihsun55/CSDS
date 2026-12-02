# Question 1(a)

# Three normally distributed data sets
d1 <- rnorm(n=500, mean=45, sd=3)
d2 <- rnorm(n=200, mean=30, sd=6)
d3 <- rnorm(n=100, mean=15, sd=9)

# Combining them into a composite dataset
d123 <- c(d1, d2, d3)

# Let’s plot the density function of d123
plot(density(d123), col="blue", lwd=2, 
     main = "Distribution 2")

# Add vertical lines showing mean and median
abline(v=mean(d123))
abline(v=median(d123), lty="dashed")

cat("mean = ", mean(d123), "median = ", median(d123), "\n")

# Question 1(b)
d4 <- rnorm(n=800, mean=15, sd=5)

# Let’s plot the density function of d4
plot(density(d4), col="blue", lwd=2, 
     main = "Distribution 3")

# Add vertical lines showing mean and median
abline(v=mean(d4))
abline(v=median(d4), lty="dashed")

cat("mean = ", mean(d4), "median = ", median(d4), "\n")

# Question 2(a)
rdata <- rnorm(n = 2000, mean = 0, sd = 1)
plot(density(rdata), col = "blue", lwd = 2, main = "rdata")
abline(v = mean(rdata))
for(i in -3:3){
  abline(v = i*sd(rdata), lty = "dashed")
}

# Question 2(b)
q <- quantile(rdata)
q
q2 <- (q - mean(rdata))/sd(rdata)
q2

# Question 2(c)
rdata <- rnorm(n = 2000, mean = 35, sd = 3.5)
q <- quantile(rdata)
q
q2 <- (q - mean(rdata))/sd(rdata)
q2

# Question 2(d)
q <- quantile(d123)
q
q2 <- (q - mean(d123))/sd(d123)
q2

# Question 3(b)
rand_data <- rnorm(800, mean=20, sd = 5) 
# i. Sturges’ formula
k <- ceiling(log(length(rand_data), base = 2)) + 1
h <- (max(rand_data) - min(rand_data))/k
cat("numbers of bins = ", k, "width = ", h, "\n")

# ii. Scott’s normal reference rule (uses standard deviation)
h1 <- (3.49*sd(rand_data)) / (length(rand_data)^(1/3))
k1 <- ceiling((max(rand_data) - min(rand_data))/h1)
cat("numbers of bins = ", k1, "width = ", h1, "\n")

# iii. Freedman-Diaconis’ choice (uses IQR)
h2 <- 2*IQR(rand_data) / length(rand_data)^(1/3)
k2 <- ceiling((max(rand_data) - min(rand_data))/h2)
cat("numbers of bins = ", k2, "width = ", h2, "\n")

# Question 3(c)
out_data <- c(rand_data, runif(10, min=40, max=60))

# i. Sturges’ formula
k <- ceiling(log(length(out_data), base = 2)) + 1
h <- (max(out_data) - min(out_data))/k
cat("width = ", h, "\n")

# ii. Scott’s normal reference rule (uses standard deviation)
h1 <- (3.49*sd(out_data)) / (length(out_data)^(1/3))
cat("width = ", h1, "\n")

# iii. Freedman-Diaconis’ choice (uses IQR)
h2 <- 2*IQR(out_data) / length(out_data)^(1/3)
cat("width = ", h2, "\n")