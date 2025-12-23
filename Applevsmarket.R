# CAPM Analysis: Apple vs Market
# Quantitative Economics | Data Science
# Author: Jordan Small
# Date: 2025-12-23

rm(list = ls())

library(quantmod)
library(ggplot2)

# Load Financial Data
quantmod::getSymbols(c("AAPL", "SPY"), src = "yahoo", from = "2019-01-01")

# Convert Prices to Returns
aapl_returns <- dailyReturn(Ad(AAPL))
market_returns <- dailyReturn(Ad(SPY))

# Build Data Frame
returns <- data.frame(
  date   = index(aapl_returns),
  aapl   = coredata(aapl_returns),
  market = coredata(market_returns)
)

returns <- na.omit(returns)

# CAPM Regression
capm_model <- lm(aapl ~ market, data = returns)
summary(capm_model)

# Interpretation:
# The estimated beta for Apple is greater than 1, indicating that
# Apple is more sensitive to market movements than the overall market.
# This suggests higher systematic risk relative to the market portfolio.

# Visualization 1: Returns Over Time
p1 <- ggplot(returns, aes(x = date)) +
  geom_line(aes(y = aapl, color = "Apple")) +
  geom_line(aes(y = market, color = "Market")) +
  labs(
    title = "Daily Returns: Apple vs Market",
    x = "Date",
    y = "Daily Return",
    color = ""
  ) +
  theme_minimal()

# Visualization 2: Beta Scatter Plot
p2 <- ggplot(returns, aes(x = market, y = aapl)) +
  geom_point(alpha = 0.25) +
  geom_smooth(method = "lm", se = FALSE, color = "blue") +
  labs(
    title = "Apple vs Market Returns",
    x = "Market Return",
    y = "Apple Return"
  ) +
  theme_minimal()
