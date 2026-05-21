install.packages("ggplot2")

library(ggplot2)

set.seed(7)
survey_sleep_hours <- c(6.5, 5.2, 7.6, 6.2, 7.6, 6.9, 7.1, 6.0,
                        7.2, 7.7, 7.3, 6.6, 7.1, 7.8, 7.0, 5.5,
                        7.6, 6.7, 6.8, 6.5, 7.2, 5.8, 8.6, 6.9)

n <- length(survey_sleep_hours)
x_bar <- mean(survey_sleep_hours)
s <- sd(survey_sleep_hours)
se <- s / sqrt(n)

calc_bounds <- function(conf_level) {
    alpha <- 1 - conf_level
    t_crit <- qt(1 - alpha/2, df = n - 1)
    margin_error <- t_crit * se
    return(c(lower = x_bar - margin_error, upper = x_bar + margin_error))
}

ci_90 <- calc_bounds(0.90)
ci_95 <- calc_bounds(0.95)
ci_99 <- calc_bounds(0.99)

# Build a dataframe to easily plot the visual margins
ci_df <- data.frame(
  Confidence = c("90%", "95%", "99%"),
  Mean = rep(x_bar, 3),
  Lower = c(ci_90[1], ci_95[1], ci_99[1]),
  Upper = c(ci_90[2], ci_95[2], ci_99[2])
)

# 3. Plot Intervals visually to demonstrate margin costs to your class
ggplot(ci_df, aes(x = Confidence, y = Mean)) +
  geom_point(size = 4, color = "darkblue") +
  geom_errorbar(aes(ymin = Lower, ymax = Upper), width = 0.2, size = 1.2, color = "darkred") +
  geom_hline(yintercept = x_bar, linetype = "dotted", color = "grey40") +
  labs(title = "Confidence Interval Width vs. Certainty Level",
       subtitle = paste("Sample Mean =", round(x_bar, 2), "hours of sleep (n =", n, ")"),
       x = "Target Confidence Level",
       y = "Estimated Population Mean Hours (With Margins)") +
  theme_minimal()