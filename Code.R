# Load necessary libraries
library(dplyr)
library(ggplot2)
library(readr)

btc_data <- read_csv("Statistics for Business Analytics/Individual Coursework/coin_Bitcoin.csv")
btc_data

# Convert Date column to Date format
btc_data$Date <- as.Date(btc_data$Date, format="%Y-%m-%d")




# Q1: Summary statistics for Close price
close_summary_stats <- btc_data %>%
  summarise(
    Mean = round(mean(Close, na.rm = TRUE), 4),
    Median = round(median(Close, na.rm = TRUE), 4),
    Maximum = round(max(Close, na.rm = TRUE), 4),
    Minimum = round(min(Close, na.rm = TRUE), 4),
    Std_Dev = round(sd(Close, na.rm = TRUE), 4)
  )

print(close_summary_stats)

# Q1: Summary statistics for Trading Volume
volume_summary_stats <- btc_data %>%
  summarise(
    Mean = paste0(signif(mean(Volume, na.rm = TRUE) / 1e9, 3), "e9"),
    Median = paste0(signif(median(Volume, na.rm = TRUE) / 1e9, 3), "e9"),
    Maximum = paste0(signif(max(Volume, na.rm = TRUE) / 1e9, 3), "e9"),
    Minimum = paste0(signif(min(Volume, na.rm = TRUE) / 1e9, 3)),
    Std_Dev = paste0(signif(sd(Volume, na.rm = TRUE) / 1e9, 3), "e9")
  )
# I used significant figures and divided by a billion as the trading volume values were very large.

print(volume_summary_stats)

#Q1: Line Chart for Traded Volume
ggplot(btc_data, aes(x = Date, y = Volume)) +
  geom_line() +
  labs(title = "Line Chart: Volume", x = "Date", y = "Volume")

#Q1: Line Chart for Closing Price
ggplot(btc_data, aes(x = Date, y = Close)) +
  geom_line() +
  labs(title = "Line Chart: Closing Price", x = "Date", y = "Close")








#Q2: Daily Returns of Bitcoin using the closing prices
btc_data <- btc_data %>% mutate(
  log_return = log(Close) - lag(log(Close))
)

#Q2: Box plot for Daily Returns 
ggplot(btc_data, aes(y = log_return)) +
  geom_boxplot(fill = "skyblue", color = "black") +
  labs(title = "Box Plot of Daily Returns",
       y = "Daily Returns (log)") +
  theme_minimal()

#Q2: Histogram for Daily Returns
ggplot(btc_data, aes(x = log_return)) +
  geom_histogram(binwidth = 0.008, fill = "skyblue", color = "black", alpha = 0.5) +
  labs(title = "Histogram of Daily Returns",
       x = "Daily Returns (log)",
       y = "Frequency") +
  theme_minimal()









#Q3: Hypothesis Test, Mean Daily Return = 0 (two-sided test)  
returns <- na.omit(btc_data$log_return)

hypo_test_0 <- t.test(returns, mu = 0, alternative = "two.sided", conf.level = 0.95)
hypo_test_0 

#Q3: Hypothesis Test, Mean Daily Return = 5% (one-sided test) 
hypo_test_5 <- t.test(returns, mu = 0.05, alternative = "greater", conf.level = 0.95)
hypo_test_5 

#Q3: Hypothesis Test, Mean Daily Return = 10% (one-sided test) 
hypo_test_10 <- t.test(returns, mu = 0.10, alternative = "greater", conf.level = 0.95)
hypo_test_10









#Q4: Test whether the variance of daily returns exceeds 10%

s2 <- var(returns) 
n <- length(returns)
df <- n - 1       

sigma2_0 <- 0.10 ^ 2    

chi_sq_stat <- df * s2 / sigma2_0


p_value_upper <-  1 - pchisq(chi_sq_stat, df)

df
chi_sq_stat
p_value_upper

if (p_value_upper < 0.05) {
  print("Reject H0: Variance of daily returns exceeds 10%")
  } else {
  print("Don't Reject H0: Variance of daily returns is not significantly greater than 10%")}









#Q5) Regression Model to predict log trading volume values from abs return values

btc_clean <- btc_data %>%
  filter(Volume > 0)

volume_return_model <- btc_clean %>% mutate(
  abs_return = abs(log_return),
  log_volume = log(Volume)
)

reg_data <- na.omit(volume_return_model)

X <- reg_data$abs_return
Y <- reg_data$log_volume


plot(X, Y, main = "Scatter plot of Log Trading Volume vs Absolute Daily Return",
     xlab = "Absolute Daily Return", ylab = "Log Trading Volume", pch = 19, col = "blue",
     xlim = c(0, max(X) ), ylim = c(0, max(Y) ))  # Set x,y-axis to start from 0


regression_model <- lm(log_volume ~ abs_return, data = reg_data)


summary(regression_model)


confint(regression_model, level=0.95)


new_data <- data.frame(abs_return = 0.02)  
predicted_log_volume <- predict(regression_model, newdata = new_data)
predicted_log_volume


