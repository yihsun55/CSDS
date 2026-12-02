# Question 1
media1 <- read.csv("pls-media1.csv")$INTEND.0
media2 <- read.csv("pls-media2.csv")$INTEND.0
media3 <- read.csv("pls-media3.csv")$INTEND.0
media4 <- read.csv("pls-media4.csv")$INTEND.0

# Question 1(a)
mean_media1 <- mean(media1)
mean_media2 <- mean(media2)
mean_media3 <- mean(media3)
mean_media4 <- mean(media4)
cat("Mean of viewer intention = ", mean_media1, mean_media2, mean_media3, mean_media4, "\n")

# Question 1(b)
plot(density(media1), col = "steelblue", lwd = 2, main = "Distribution of Four Media", xlim=c(0, 9), ylim=c(0,0.35))
lines(density(media2), col = "darkred", lwd = 2)
lines(density(media3), col = "orange", lwd = 2)
lines(density(media4), col = "darkgreen", lwd = 2)
abline(v = mean_media1, col = "steelblue", lty = "dashed")
abline(v = mean_media2, col = "darkred", lty = "dashed")
abline(v = mean_media3, col = "orange", lty = "dashed")
abline(v = mean_media4, col = "darkgreen", lty = "dashed")
legend(7, 0.35, legend = c("media1", "media2", "media3", "media4"), col = c("steelblue", "darkred", "orange", "darkgreen"), lty = 1:1, cex = 1)

# Question 2(b)-(i)
# Compute MSTR
media <- list(media1, media2, media3, media4)
grand_mean <- mean(sapply(media, mean))
sstr <- sum(sapply(media, length)*(sapply(media,mean)-grand_mean)^2)
df_mstr <- 4-1
mstr <- sstr/df_mstr
# Compute MSE
sse <- sum((sapply(media, length)-1)*sapply(media, var))
df_mse <- sum(sapply(media, length)) - 4
mse <- sse/df_mse
# Compute F
f_value <- mstr/mse
cat("MSTR = ", mstr, "MSE = ", mse, "F = ", f_value, "\n")

# Question 2(b)-(ii)
qf(p = 0.95, df1 = df_mstr, df2 = df_mse)
p_value <- pf(f_value, df_mstr, df_mse, lower.tail = FALSE)
cat("The p-value of F = ", p_value, "\n")

# Question 2(c)
library(reshape2)
mda <- melt(media, id.vars = NULL, variable.name = "type", value.name = "intend")
anova_model <- aov(mda$intend ~ factor(mda$L1))
summary(anova_model)

# Question 2(d)
TukeyHSD(anova_model, conf.level = 0.05)

# Question 2(e)
# check normality
norm_qq_plot <- function(values){
  probs1000 <- seq(0, 1, 0.001)
  q_vals <- quantile(values, probs = probs1000)
  q_norm <- qnorm(probs1000, mean(values), sd(values))
  plot(q_norm, q_vals, xlab="normal quantiles", ylab="values quantiles")
  abline(a=0, b=1 , col="red", lwd=2)
}
norm_qq_plot(media1)
norm_qq_plot(media2)
norm_qq_plot(media3)
norm_qq_plot(media4)

# check equal variance
var_media1 <- var(media1)
var_media2 <- var(media2)
var_media3 <- var(media3)
var_media4 <- var(media4)
cat("Variance of viewer intention = ", var_media1, var_media2, var_media3, var_media4, "\n")

install.packages("car")
library(car)
leveneTest(intend ~ factor(L1), mda)

# Question 3(b)
# Compute H
intend_ranks <- rank(mda$intend)
group_ranks <- split(intend_ranks, mda$L1)
rank_sums <- sapply(group_ranks, sum)
N <- sum(sapply(media, length))
h_value <- (12/(N*(N+1))) * sum(rank_sums^2/sapply(media, length)) - 3*(N+1)
# Compute p-value
kw_p <- 1 - pchisq(h_value, df = 4-1)
cat("H = ", h_value, "p-value of H = ", kw_p, "\n")

# Question 3(c)
kruskal.test(intend ~ L1, mda)

# Question 3(d)
install.packages("FSA")
library(FSA)
dunnTest(intend ~ factor(L1), mda)