# ==========================================
# MATH1318 Assignment 3
# Data Cleaning and Preparation
# ==========================================
# ------------------------------
# Load Required Libraries
# ------------------------------
library(dplyr)
library(lubridate)
# ------------------------------
# Import Dataset
# ------------------------------
electricity_data <- read.csv("data/Daily_Electricity_Price_and_Demand_Data.csv")
# ------------------------------
# Inspect Dataset
# ------------------------------
str(electricity_data)
summary(electricity_data)
head(electricity_data)
# ------------------------------
# Display Column Names
# ------------------------------
colnames(electricity_data)
# ------------------------------
# Check Missing Values
# ------------------------------
colSums(is.na(electricity_data))
# ------------------------------
# Convert Date Column
# ------------------------------
electricity_data$date <- as.Date(
electricity_data$date
)
# ------------------------------
# Handle Missing Values
# ------------------------------
# Replace missing solar exposure values with median
electricity_data$solar_exposure[
is.na(electricity_data$solar_exposure)

] <- median(
electricity_data$solar_exposure,
na.rm = TRUE
)
# Replace missing rainfall values with median
electricity_data$rainfall[
is.na(electricity_data$rainfall)
] <- median(
electricity_data$rainfall,
na.rm = TRUE
)
# Verify missing values removed
colSums(is.na(electricity_data))
# ------------------------------
# Create Time Series Object
# ------------------------------
demand_ts <- ts(
electricity_data$demand,
frequency = 7
)
# ------------------------------
# Basic Time Series Information
# ------------------------------
start(demand_ts)
end(demand_ts)
frequency(demand_ts)
# ------------------------------
# Display First Few Observations
# ------------------------------
head(demand_ts)
