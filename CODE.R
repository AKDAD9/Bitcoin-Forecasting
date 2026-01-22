# =========================================
# Bitcoin Price Forecast & Technical Indicators
# Professional & Modular R Script
# =========================================

# -------------------------------
# Load Libraries
# -------------------------------
library(TTR)
library(dplyr)
library(forecast)
library(ggplot2)
library(lubridate)

# -------------------------------
# Load Historical Data
# -------------------------------
data <- Bitcoin_Historical_Data %>%
  mutate(
    Date = as.Date(Date),
    Price = as.numeric(Price)  # renamed Close to Price for consistency
  ) %>%
  arrange(Date)

# -------------------------------
# Function to Calculate Technical Indicators
# -------------------------------
calculate_indicators <- function(prices) {
  indicators <- data.frame(
    Price = prices,
    SMA20 = SMA(prices, n = 20),
    RSI14 = RSI(prices, n = 14)
  )
  
  # Signals
  indicators$signal_SMA20 <- ifelse(indicators$Price > indicators$SMA20, "BUY", "SELL")
  indicators$signal_RSI   <- ifelse(indicators$RSI14 < 30, "BUY",
                                    ifelse(indicators$RSI14 > 70, "SELL", "HOLD"))
  
  macd_vals <- MACD(prices, nFast = 12, nSlow = 26, nSig = 9)
  indicators$MACD <- macd_vals[,1]
  indicators$Signal <- macd_vals[,2]
  indicators$signal_MACD <- ifelse(indicators$MACD > indicators$Signal, "BUY", "SELL")
  
  bb_vals <- BBands(prices, n = 20)
  indicators$BB_lower  <- bb_vals[, "dn"]
  indicators$BB_middle <- bb_vals[, "mavg"]
  indicators$BB_upper  <- bb_vals[, "up"]
  indicators$signal_BB <- ifelse(indicators$Price < indicators$BB_lower, "BUY",
                                 ifelse(indicators$Price > indicators$BB_upper, "SELL", "HOLD"))
  
  return(indicators)
}

# -------------------------------
# Add Historical Indicators
# -------------------------------
historical_indicators <- calculate_indicators(data$Price)
data <- bind_cols(data, historical_indicators %>% select(-Price))

# -------------------------------
# Corrected BUY / SELL crossover signals (strict SMA20 crossovers)
# -------------------------------
data <- data %>%
  mutate(
    Signal = case_when(
      lag(Price) < lag(SMA20) & Price > SMA20 ~ "BUY",    # Strict upward crossover
      lag(Price) > lag(SMA20) & Price < SMA20 ~ "SELL",   # Strict downward crossover
      TRUE ~ NA_character_
    )
  )

plot_data <- data %>% filter(!is.na(Signal))
plot_data$Signal <- factor(plot_data$Signal, levels = c("BUY", "SELL"))

# -------------------------------
# Plot: Corrected BUY / SELL
# -------------------------------
signal_plot <- ggplot(data, aes(Date, Price)) +
  geom_line(size = 0.9, color = "black") +
  geom_line(aes(y = SMA20), color = "blue", linetype = "dashed") +
  geom_point(
    data = plot_data,
    aes(color = Signal),
    size = 3
  ) +
  scale_color_manual(
    values = c("BUY" = "green", "SELL" = "red"),
    labels = c("BUY (Upward Crossover)", "SELL (Downward Crossover)"),
    name = "Signals"
  ) +
  labs(
    title = "Corrected Bitcoin Trading Signals (SMA20 Crossovers)",
    x = "Date",
    y = "Price"
  ) +
  theme_minimal()

print(signal_plot)

# -------------------------------
# Forecast Next 30 Days
# -------------------------------
ts_price <- ts(data$Price, frequency = 7)
fit <- auto.arima(ts_price)

# Simulate future prices
set.seed(123)
simulated_prices <- simulate(fit, nsim = 30, future = TRUE, bootstrap = TRUE)

# Forecast for Confidence Intervals
fc <- forecast(fit, h = 30, level = c(80, 95))

next_month <- data.frame(
  Date = seq(max(data$Date) + 1, by = "day", length.out = 30),
  Price = as.numeric(simulated_prices),
  Lower_80 = fc$lower[,1],
  Upper_80 = fc$upper[,1],
  Lower_95 = fc$lower[,2],
  Upper_95 = fc$upper[,2]
)

# -------------------------------
# Calculate Indicators for Forecast
# -------------------------------
# Combine last historical points for rolling indicators
combined_close_sma <- c(tail(data$Price, 19), next_month$Price)
combined_close_rsi <- c(tail(data$Price, 13), next_month$Price)
combined_close_macd <- c(tail(data$Price, 35), next_month$Price)
combined_close_bb   <- c(tail(data$Price, 19), next_month$Price)

# Apply indicator function
forecast_indicators <- calculate_indicators(combined_close_sma)
next_month <- bind_cols(next_month, forecast_indicators %>% tail(30) %>% select(-Price))

# -------------------------------
# Plotting
# -------------------------------
# 1. Last Year BTC Price
last_year <- filter(data, Date >= max(Date) - 365)
p1 <- ggplot(last_year, aes(x = Date, y = Price)) +
  geom_line(color = "blue") +
  labs(title = "Bitcoin Price: Last Year",
       x = "Date", y = "Price",
       caption = "Blue line = Historical BTC price") +
  theme_minimal()

# 2. Next 30 Days Forecast with Confidence Intervals
p2 <- ggplot(next_month, aes(x = Date, y = Price)) +
  geom_line(color = "blue", size = 1) +
  geom_ribbon(aes(ymin = Lower_95, ymax = Upper_95), fill = "lightblue", alpha = 0.3) +
  geom_ribbon(aes(ymin = Lower_80, ymax = Upper_80), fill = "blue", alpha = 0.2) +
  labs(title = "Bitcoin Price Forecast: Next 30 Days",
       x = "Date", y = "Price",
       caption = "Blue line = Simulated forecast\nDark blue ribbon = 80% CI\nLight blue ribbon = 95% CI") +
  theme_minimal()

# 3. Last Month + Next 30 Days
last_month <- filter(data, Date >= max(Date) - 30)
p3 <- ggplot() +
  geom_line(data = last_month, aes(x = Date, y = Price, color = "Historical"), size = 1) +
  geom_line(data = next_month, aes(x = Date, y = Price, color = "Forecast"), size = 1) +
  geom_ribbon(data = next_month, aes(x = Date, ymin = Lower_95, ymax = Upper_95, fill = "95% CI"), alpha = 0.3) +
  geom_ribbon(data = next_month, aes(x = Date, ymin = Lower_80, ymax = Upper_80, fill = "80% CI"), alpha = 0.5) +
  scale_color_manual(name = "Line", values = c("Historical" = "black", "Forecast" = "blue")) +
  scale_fill_manual(name = "Confidence Interval", values = c("80% CI" = "blue", "95% CI" = "lightblue")) +
  labs(title = "Bitcoin Price: Last Month + Next 30 Days Forecast",
       x = "Date", y = "Price") +
  theme_minimal()

# -------------------------------
# Display Plots
# -------------------------------
p1
p2
p3

# -------------------------------
# Forecast Table: Next 30 Days
# -------------------------------
forecast_table <- next_month %>%
  select(Date, Price, Lower_80, Upper_80, Lower_95, Upper_95) %>%
  rename(
    Forecast_Price = Price,
    CI80_Lower = Lower_80,
    CI80_Upper = Upper_80,
    CI95_Lower = Lower_95,
    CI95_Upper = Upper_95
  )

# Round for readability
forecast_table <- forecast_table %>%
  mutate(across(Forecast_Price:CI95_Upper, ~ round(., 2)))

print(forecast_table)


# -------------------------------
# Combine Historical + Forecast
# -------------------------------
full_data <- bind_rows(
  data %>% select(Date, Price, SMA20),
  next_month %>% select(Date, Price, SMA20)
) %>% arrange(Date)

# -------------------------------
# Calculate BUY/SELL signals for full data (historical + forecast)
# -------------------------------
full_data <- full_data %>%
  mutate(
    Signal = case_when(
      lag(Price) < lag(SMA20) & Price > SMA20 ~ "BUY",
      lag(Price) > lag(SMA20) & Price < SMA20 ~ "SELL",
      TRUE ~ NA_character_
    )
  )

plot_data <- full_data %>% filter(!is.na(Signal))
plot_data$Signal <- factor(plot_data$Signal, levels = c("BUY", "SELL"))

# -------------------------------
# Plot: Historical + Forecast + BUY/SELL signals
# -------------------------------
signal_plot_full <- ggplot(full_data, aes(Date, Price)) +
  geom_line(size = 0.9, color = "black") +
  geom_line(aes(y = SMA20), color = "blue", linetype = "dashed") +
  geom_point(
    data = plot_data,
    aes(color = Signal),
    size = 3
  ) +
  geom_vline(xintercept = max(data$Date), linetype = "dotted", color = "grey", size = 1) + # line separating history vs forecast
  annotate("text", x = max(data$Date), y = max(full_data$Price), label = "Forecast Start", hjust = -0.1, color = "grey") +
  scale_color_manual(
    values = c("BUY" = "green", "SELL" = "red"),
    labels = c("BUY (Upward Crossover)", "SELL (Downward Crossover)"),
    name = "Signals"
  ) +
  labs(
    title = "Bitcoin Trading Signals (Historical + Forecasted Prices)",
    x = "Date",
    y = "Price"
  ) +
  theme_minimal(base_size = 13)

print(signal_plot_full)


# ============================================================
# ARIMA Residual Diagnostics
# ============================================================

# 1. Summary of model
summary(fit)

# 2. Plot residuals
checkresiduals(fit)

# 3. Ljung–Box Test (independence of residuals)
Box.test(fit$residuals, lag = 20, type = "Ljung-Box")

3# 4. ACF plot of residuals
acf(fit$residuals, main = "ACF of ARIMA Residuals")

# 5. Histogram + Density of residuals (normality check)
hist(fit$residuals, breaks = 25, main = "Histogram of Residuals", xlab = "Residuals", probability = TRUE)
lines(density(fit$residuals), lwd = 2)

# 6. Q-Q Plot (normality check)
qqnorm(fit$residuals)
qqline(fit$residuals, col = "red", lwd = 2)




