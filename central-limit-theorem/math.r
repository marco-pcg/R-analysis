set.seed(123)

population_size <- 50000
population_income <- rlnorm(population_size, meanlog = 2, sdlog = 0.8) * 1000

simulate_clt <- function(pop, sample_size, iterations = 1000) {
    sample_means <- replicate(iterations, mean(sample(pop, size = sample_size, replace = TRUE)))
    return(data.frame(Means = sample_means, Size = as.factor(sample_size)))
}

df_n5 <- simulate_clt(population_income, sample_size = 5)
df_n30 <- simulate_clt(population_income, sample_size = 30)
df_n100 <- simulate_clt(population_income, sample_size = 100)

all_samples <- rbind(df_n5, df_n30, df_n100)

# 4. Plot the transitions
# Plot the Original Skewed Population First
hist(population_income, breaks = 100, col = "grey", main = "Original Highly Skewed Population Income", 
     xlab = "Income ($)", xlim = c(0, 30000))

# Plot the Sampling Distributions using ggplot2 to show the magic normalization
ggplot(all_samples, aes(x = Means, fill = Size)) +
  geom_histogram(bins = 40, color = "black", alpha = 0.6, position = "identity") +
  facet_wrap(~Size, scales = "free", labeller = label_both) +
  labs(title = "The Central Limit Theorem at Work",
       subtitle = "As sample size (n) increases, the distribution of sample means becomes normal.",
       x = "Calculated Sample Mean", y = "Frequency") +
  theme_minimal() + 
  theme(legend.position = "none")