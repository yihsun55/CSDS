# Question 1
customers <- read.table(file = "customers.txt", header = TRUE)
ages <- customers$age
ages[5]

# Question 2
sorted_ages <- sort(ages)
sorted_ages[5]

# Question 3
sorted_ages[c(1:5)]

# Question 4
sorted_ages_de <- sort(ages, decreasing = TRUE)
sorted_ages_de[c(1:5)]

# Question 5
mean <- mean(ages)
mean

# Question 6
sd(ages, na.rm = FALSE)

# Question 7
age_diff <- ages - mean

# Question 8
mean(age_diff)

# Question 9
hist(ages)
plot(density(ages))
boxplot(ages, horizontal = TRUE)
stripchart(ages, method = "stack", add = TRUE)