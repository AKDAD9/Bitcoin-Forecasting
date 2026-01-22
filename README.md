# Bitcoin Price Forecast & Technical Analysis
# Project Overview

This project presents a professional and modular R-based framework for analyzing and forecasting Bitcoin (BTC) prices using:

Technical Indicators (SMA, RSI, MACD, Bollinger Bands)

 Time Series Forecasting (ARIMA with confidence intervals)

 Rule-based BUY / SELL trading signals

 Visual analytics for historical data and future projections

The workflow is designed for financial analytics, academic research, and data science portfolios.

# Key Objectives

Analyze historical Bitcoin price movements

Generate technical trading signals using strict SMA crossovers

Forecast Bitcoin prices for the next 30 days

Evaluate forecast reliability using residual diagnostics

Combine historical + forecasted prices into a unified trading signal system

# Methodology
1️⃣ Data Preparation

Cleaned and ordered historical BTC price data

Converted dates and prices into time-series-compatible formats

2️⃣ Technical Indicators

Implemented using the TTR package:

SMA (20-day) – trend direction

RSI (14-day) – momentum & overbought/oversold detection

MACD (12,26,9) – momentum shifts

Bollinger Bands (20-day) – volatility-based signals

3️⃣ Trading Signal Logic

Strict crossover-based strategy:

🟢 BUY → Price crosses above SMA20

🔴 SELL → Price crosses below SMA20

This avoids false signals caused by noise or flat movements.

4️⃣ Time Series Forecasting

ARIMA model selected using auto.arima()

30-day forecast generated with:

80% Confidence Interval

95% Confidence Interval

Simulated future prices to allow indicator continuation

5️⃣ Model Diagnostics

Residual plots

ACF of residuals

Ljung–Box test

Normality checks (Histogram & Q-Q Plot)

# Visual Outputs
