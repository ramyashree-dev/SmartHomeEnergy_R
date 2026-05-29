# ============================================
# SMART HOME ENERGY MONITORING & BILL FORECASTING
# ============================================

# Load libraries
library(tidyverse)
library(lubridate)
library(ggplot2)

# ============================================
# LOAD DATA
# ============================================

data <- read.csv("C:/Users/seena/Downloads/preprocessed_dataset.csv")

# ============================================
# DATA PREPROCESSING
# ============================================

# Convert Unix timestamp to datetime
data$datetime <- as.POSIXct(
  data$Unix.Timestamp,
  origin = "1970-01-01",
  tz = "UTC"
)

# Rename energy column
data$energy_usage <- data$Energy.Consumption..kWh.

# Extract features
data$hour <- hour(data$datetime)
data$day <- day(data$datetime)
data$month <- month(data$datetime, label = TRUE)

# Remove missing values
data <- na.omit(data)

# ============================================
# GRAPH 1 - ENERGY USAGE OVER TIME
# ============================================

p1 <- ggplot(data, aes(x = datetime, y = energy_usage)) +
  geom_line(color = "blue") +
  labs(
    title = "Energy Consumption Over Time",
    x = "Date & Time",
    y = "Energy Usage (kWh)"
  ) +
  theme_minimal()

print(p1)

ggsave("graph1_energy_over_time.png", plot = p1, width = 8, height = 5)

# ============================================
# GRAPH 2 - HOURLY ENERGY CONSUMPTION
# ============================================

hourly_data <- data %>%
  group_by(hour) %>%
  summarise(avg_energy = mean(energy_usage))

p2 <- ggplot(hourly_data, aes(x = hour, y = avg_energy)) +
  geom_bar(stat = "identity", fill = "darkgreen") +
  labs(
    title = "Average Hourly Energy Consumption",
    x = "Hour of Day",
    y = "Average Energy Usage (kWh)"
  ) +
  theme_minimal()

print(p2)

ggsave("graph2_hourly_energy.png", plot = p2, width = 8, height = 5)

# ============================================
# GRAPH 3 - MONTHLY ENERGY CONSUMPTION
# ============================================

monthly_data <- data %>%
  group_by(month) %>%
  summarise(total_energy = sum(energy_usage))

p3 <- ggplot(monthly_data, aes(x = month, y = total_energy)) +
  geom_bar(stat = "identity", fill = "orange") +
  labs(
    title = "Monthly Energy Consumption",
    x = "Month",
    y = "Total Energy Usage (kWh)"
  ) +
  theme_minimal()

print(p3)

ggsave("graph3_monthly_energy.png", plot = p3, width = 8, height = 5)

# ============================================
# GRAPH 4 - DAILY ENERGY CONSUMPTION
# ============================================

daily_data <- data %>%
  group_by(day) %>%
  summarise(avg_energy = mean(energy_usage))

p4 <- ggplot(daily_data, aes(x = day, y = avg_energy)) +
  geom_line(color = "red", size = 1) +
  geom_point(color = "black") +
  labs(
    title = "Daily Average Energy Consumption",
    x = "Day",
    y = "Average Energy Usage (kWh)"
  ) +
  theme_minimal()

print(p4)

ggsave("graph4_daily_energy.png", plot = p4, width = 8, height = 5)

# ============================================
# GRAPH 5 - ENERGY USAGE DISTRIBUTION
# ============================================

p5 <- ggplot(data, aes(x = energy_usage)) +
  geom_histogram(
    bins = 30,
    fill = "purple",
    color = "white"
  ) +
  labs(
    title = "Distribution of Energy Usage",
    x = "Energy Usage (kWh)",
    y = "Frequency"
  ) +
  theme_minimal()

print(p5)

ggsave("graph5_energy_distribution.png", plot = p5, width = 8, height = 5)

# ============================================
# GRAPH 6 - BILL FORECASTING
# ============================================

# Assuming cost per kWh = 5
cost_per_kwh <- 5

data$bill_amount <- data$energy_usage * cost_per_kwh

bill_data <- data %>%
  group_by(month) %>%
  summarise(total_bill = sum(bill_amount))

p6 <- ggplot(bill_data, aes(x = month, y = total_bill)) +
  geom_bar(stat = "identity", fill = "darkred") +
  labs(
    title = "Monthly Electricity Bill Forecast",
    x = "Month",
    y = "Estimated Bill Amount"
  ) +
  theme_minimal()

print(p6)

ggsave("graph6_bill_forecast.png", plot = p6, width = 8, height = 5)

# ============================================
# END OF PROJECT
# ============================================