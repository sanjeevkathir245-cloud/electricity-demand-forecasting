# ==========================================
# Descriptive Analysis
# ==========================================
# ------------------------------
# Load Libraries
# ------------------------------
library(ggplot2)
library(forecast)
# -------------------------------

# Import Dataset
# ------------------------------
electricity_data <- read.csv(
"data/Daily_Electricity_Price_and_Demand_Data.csv"
)
# ------------------------------
# Convert Date Column
# ------------------------------
electricity_data$date <- as.Date(
electricity_data$date
)
# ------------------------------
# Handle Missing Values
# ------------------------------
electricity_data$solar_exposure[
is.na(electricity_data$solar_exposure)
] <- median(
electricity_data$solar_exposure,
na.rm = TRUE
)
electricity_data$rainfall[
is.na(electricity_data$rainfall)
] <- median(
electricity_data$rainfall,
na.rm = TRUE
)
# ------------------------------
# Create Time Series Object
# ------------------------------
demand_ts <- ts(
electricity_data$demand,
frequency = 7
)
# ------------------------------
# Time Series Plot
# ------------------------------
plot(
demand_ts,
main = "Daily Electricity Demand Over Time",
ylab = "Electricity Demand",
xlab = "Time",
col = "blue",
lwd = 2
)
# ------------------------------
# Histogram

# ------------------------------
hist(
electricity_data$demand,
main = "Histogram of Electricity Demand",
xlab = "Electricity Demand",
col = "lightblue",
border = "black"
)
# ------------------------------
# Boxplot
# ------------------------------
boxplot(
electricity_data$demand,
main = "Boxplot of Electricity Demand",
ylab = "Electricity Demand",
col = "orange"
)
# ------------------------------
# Seasonal Plot
# ------------------------------
ggseasonplot(
demand_ts,
year.labels = FALSE
) + theme(legend.position = "none") +
ggtitle("Weekly Seasonal Pattern of Electricity Demand")
# ------------------------------
# Subseries Plot
# ------------------------------
ggsubseriesplot(
demand_ts,
main = "Subseries Plot of Electricity Demand"
)
# ------------------------------
# Autocorrelation Function
# ------------------------------
acf(
demand_ts,
main = "ACF of Electricity Demand"
)
# ------------------------------
# Partial Autocorrelation Function
# ------------------------------
pacf(
demand_ts,
main = "PACF of Electricity Demand"
)
