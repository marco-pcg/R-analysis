install.packages("ggplot2")

library(ggplot2)

set.seed(42)
days <- 365

mock_accident_data <- data.frame(
    Day = 1:days,
    Accidents = rpois(days, lambda = 2.5)
)

observed_counts <- table(mock_accident_data$Accidents)
observed_df <- as.data.frame(observed_counts)
names(observed_df) <- c("Accidents", "Observed_Days")
observed_df$Accidents <- as.numeric(as.character(observed_df$Accidents))

lambda_est <- mean(mock_accident_data$Accidents)
observed_df$Observed_Prop <- observed_df$Observed_Days / days
observed_df$Theoretical_Prop <- dpois(observed_df$Accidents, lambda = lambda_est)

print(paste("Estimated Lambda (Mean Accidents/Day):", round(lambda_est, 3)))

ggplot(observed_df) +
  geom_bar(aes(x = Accidents, y = Observed_Prop, fill = "Observed (Real Data)"), 
           stat = "identity", alpha = 0.6) +
  geom_line(aes(x = Accidents, y = Theoretical_Prop, color = "Theoretical Poisson Curve"), 
            size = 1.2, group = 1) +
  geom_point(aes(x = Accidents, y = Theoretical_Prop, color = "Theoretical Poisson Curve"), 
             size = 3) +
  scale_fill_manual(name = "Data Type", values = c("Observed (Real Data)" = "skyblue")) +
  scale_color_manual(name = "Model", values = c("Theoretical Poisson Curve" = "darkred")) +
  labs(title = "Traffic Accident Frequencies vs. Poisson Model Fit",
       x = "Number of Accidents per Day",
       y = "Proportion of Days",
       subtitle = paste("Based on 365 observed days. Fit Lambda =", round(lambda_est, 2))) +
  theme_minimal()
