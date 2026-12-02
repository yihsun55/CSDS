# data preparation
install.packages("readxl")
library(readxl)

security_questions <- read_excel("security_questions.xlsx", sheet = "questions", col_names = FALSE)
security <- read_excel("security_questions.xlsx", sheet = "data")
security <- na.omit(as.data.frame(security))

# Question 1(a)
## i
security_pca <- prcomp(security, scale. = TRUE)
screeplot(security_pca, type = "lines", col = "black", lwd = 2, main = "Eigenvalues: Original data vs. Simulated noise")

## ii
sim_noise_ev <- function(n, p){
  noise <- data.frame(replicate(p, rnorm(n)))
  eigen(cor(noise))$values
}

evalues_noise <- replicate(1000, sim_noise_ev(nrow(security), ncol(security)))

evalues_mean <- apply(evalues_noise, 1, mean)
evalues_5p <- apply(evalues_noise, 1, function(x) quantile(x, prob = 0.05))
evalues_95p <- apply(evalues_noise, 1, function(x) quantile(x, prob = 0.95))

p <- ncol(security)

# draw ribbon of 90% CI
polygon(c(1:p, p:1), c(evalues_95p, rev(evalues_5p)), 
        col = rgb(0.2, 0.4, 0.8, alpha = 0.15), border = NA)

# two lines for mean and 95th percentile
lines(1:p, evalues_mean, type = "b", col = "steelblue", lwd = 2)
lines(1:p, evalues_95p, col = "navy", lty = "dashed", lwd = 1.5)

# a horizontal line of eigenvalue = 1 cutoff
abline(h = 1, col = "darkred", lty = "dashed", lwd = 2)

# Question 2
install.packages("psych")
library(psych)
security_principal <- principal(security, nfactors = 3, rotate = "none", scores = TRUE)

security_principal

install.packages("knitr")
library(knitr)
kable(data.frame(Number = security_questions$...1, Description = security_questions$...2))

# Question 3(a~d)
security_principal_rotate <- principal(security, nfactors = 3, rotate = "varimax", scores = TRUE)

security_principal_rotate

# Question 3(e)
security_principal_rotate2 <- principal(security, nfactors = 2, rotate = "varimax", scores = TRUE)

security_principal_rotate2 
