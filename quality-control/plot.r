install.packages("ggplot2")

library(ggplot2)

pop_mean <- 70000
pop_sd <- 10000

warranty_cutoff <- qnorm(0.01, mean = pop_mean, sd = pop_sd)
print(paste("To replace only 1% of products, set warranty to: ", round(warranty_cutoff, 2)))

x_vals <- seq(pop_mean - 4*pop_sd, pop_mean + 4*pop_sd, length.out = 1000)
y_vals <- dnorm(x_vals, mean = pop_mean, sd = pop_sd)
df_norm <- data.frame(x = x_vals, y = y_vals)

df_tail <- subset(df_norm, x <= warranty_cutoff)

# 4. Plot the Distribution with a shaded Financial Risk Zone
ggplot(df_norm, aes(x = x, y = y)) +
  geom_line(color = "blue", size = 1) +
  geom_area(data = df_tail, aes(x = x, y = y), fill = "red", alpha = 0.5) +
  geom_vline(xintercept = warranty_cutoff, linetype = "dashed", color = "darkred", size = 1) +
  annotate("text", x = warranty_cutoff - 8000, y = max(df_norm$y)/4, 
           label = paste("Warranty Cutoff:\n", round(warranty_cutoff, 0)), color = "darkred") +
  annotate("text", x = pop_mean + 15000, y = max(df_norm$y)/2, 
           label = "99% of Products\nOutlast Warranty", color = "darkgreen") +
  labs(title = "Normal Distribution: Maximizing Profit & Minimizing Warranty Claims",
       subtitle = "Red area represents the 1% targeted financial risk zone",
       x = "Product Lifespan", y = "Probability Density") +
  theme_minimal()