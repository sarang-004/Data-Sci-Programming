install.packages("ggplot2")
install.packages("dplyr")
install.packages("forecast")

library(ggplot2)
library(dplyr)
library(forecast)

set.seed(123)
n <- 120
data <- data.frame(
  Date = seq.Date(from = as.Date("2015-01-01"), by = "month", length.out = n),
  Investment = cumsum(rnorm(n, mean = 1000000, sd = 50000)),
  Funding = cumsum(rnorm(n, mean = 500000, sd = 40000))
)

ggplot(data, aes(x = Date)) +
  geom_line(aes(y = Investment, color = "Investment")) +
  geom_line(aes(y = Funding, color = "Funding")) +
  labs(title = "Investment and Funding Over Time", y = "Amount", x = "Date", color = "Type") +
  theme_minimal()

ts_invest <- ts(data$Investment, frequency = 12)
fit_invest <- auto.arima(ts_invest)
future_invest <- forecast(fit_invest, h = 12)
plot(future_invest, main = "Forecast: Investment Trend")

data <- data %>%
  arrange(Date) %>%
  mutate(
    Lag1_Invest = lag(Investment, 1),
    Lag2_Invest = lag(Investment, 2),
    Lag1_Funding = lag(Funding, 1),
    Lag2_Funding = lag(Funding, 2)
  ) %>%
  na.omit()

set.seed(123)
train_index <- sample(seq_len(nrow(data)), size = 0.8 * nrow(data))
train_data <- data[train_index, ]
test_data <- data[-train_index, ]

model <- lm(Funding ~ Lag1_Invest + Lag2_Invest + Lag1_Funding + Lag2_Funding, data = train_data)
predictions <- predict(model, newdata = test_data)

results <- data.frame(Actual = test_data$Funding, Predicted = predictions)
rmse <- sqrt(mean((results$Actual - results$Predicted)^2))
cat("Root Mean Squared Error (RMSE) for Funding Trend Prediction:", rmse, "\n")

ggplot(results, aes(x = Actual, y = Predicted)) +
  geom_point() +
  geom_abline(intercept=0, slope=1, color="red") +
  labs(title = "Actual vs Predicted Funding", x = "Actual Funding", y = "Predicted Funding") +
  theme_minimal()
