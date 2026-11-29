# ==========================================
# MATH1318 Assignment 3
# 03 Stationarity Analysis
# Author: Sanjeev Kathir Akilan
# ==========================================
# This script checks whether daily electricity demand is stationary.
# It includes:
# 1. Original time series plot
# 2. Rolling mean and rolling standard deviation
# 3. Original ACF and PACF
# 4. ADF stationarity tests
# 5. KPSS confirmation tests
# 6. First differencing
# 7. Seasonal differencing with lag 7
# 8. First + seasonal differencing
# 9. Final recommended differencing orders for SARIMA modelling
# ------------------------------
# Load Required Libraries
# ------------------------------
required_packages <- c(
"dplyr",
"lubridate",
"ggplot2",
"forecast",
"tseries"
)
for (pkg in required_packages) {
if (!require(pkg, character.only = TRUE)) {
install.packages(pkg)
library(pkg, character.only = TRUE)
}
}
# ------------------------------
# Set Project Paths
# ------------------------------
# This script is saved inside the scripts folder.
# It is best to run it from the main project folder using the RStudio project file.
data_file_name <- "Daily_Electricity_Price_and_Demand_Data.csv"
if (file.exists(file.path("data", data_file_name))) {
project_root <- "."
} else if (file.exists(file.path("..", "data", data_file_name))) {
project_root <- ".."
} else {
stop("Dataset not found. Please check that the CSV file is inside the data folder.")
}
data_path <- file.path(project_root, "data", data_file_name)

outputs_path <- file.path(project_root, "outputs")
figures_path <- file.path(outputs_path, "figures")
tables_path <- file.path(outputs_path, "tables")
if (!dir.exists(outputs_path)) {
dir.create(outputs_path)
}
if (!dir.exists(figures_path)) {
dir.create(figures_path, recursive = TRUE)
}
if (!dir.exists(tables_path)) {
dir.create(tables_path, recursive = TRUE)
}
# ------------------------------
# Import Dataset
# ------------------------------
electricity_data <- read.csv(data_path)
# ------------------------------
# Data Preparation
# ------------------------------
electricity_data$date <- as.Date(electricity_data$date)
electricity_data <- electricity_data %>%
arrange(date)
# Handle missing values using the same method from earlier scripts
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
# Check demand variable
if (!"demand" %in% colnames(electricity_data)) {
stop("The column 'demand' was not found in the dataset.")
}
if (any(is.na(electricity_data$demand))) {
stop("The demand variable contains missing values. Please clean demand before stationarity analysis.")
}

# ------------------------------
# Create Time Series Object
# ------------------------------
# Daily data is used.
# frequency = 7 captures weekly seasonality in daily electricity demand.
demand_ts <- ts(
electricity_data$demand,
frequency = 7
)
cat("\n==========================================\n")
cat("Basic Time Series Information\n")
cat("==========================================\n")
print(start(demand_ts))
print(end(demand_ts))
print(frequency(demand_ts))
print(summary(demand_ts))
# ------------------------------
# Save Summary Statistics
# ------------------------------
summary_statistics <- data.frame(
Variable = "Electricity demand",
Observations = length(demand_ts),
Minimum = min(demand_ts),
First_Quartile = as.numeric(quantile(demand_ts, 0.25)),
Mean = mean(demand_ts),
Median = median(demand_ts),
Third_Quartile = as.numeric(quantile(demand_ts, 0.75)),
Maximum = max(demand_ts),
Standard_Deviation = sd(demand_ts)
)
write.csv(
summary_statistics,
file.path(tables_path, "03_stationarity_summary_statistics.csv"),
row.names = FALSE
)
# ------------------------------
# Original Demand Series Plot
# ------------------------------
p_original <- ggplot(
electricity_data,
aes(x = date, y = demand)
)+
geom_line(linewidth = 0.5) +
labs(
title = "Original Daily Electricity Demand Series",
x = "Date",
y = "Electricity Demand"
)+
theme_minimal()

ggsave(
filename = file.path(figures_path, "03_original_demand_series.png"),
plot = p_original,
width = 10,
height = 6,
dpi = 300
)
print(p_original)
# ------------------------------
# Rolling Mean and Rolling Standard Deviation
# ------------------------------
# Rolling statistics help visually check whether the mean and variance
# remain stable over time.
rolling_window <- 30
electricity_data$rolling_mean_30 <- as.numeric(
stats::filter(
electricity_data$demand,
rep(1 / rolling_window, rolling_window),
sides = 2
)
)
electricity_data$rolling_sd_30 <- as.numeric(
sqrt(
stats::filter(
(electricity_data$demand - electricity_data$rolling_mean_30)^2,
rep(1 / rolling_window, rolling_window),
sides = 2
)
)
)
p_rolling_mean <- ggplot(
electricity_data,
aes(x = date)
)+
geom_line(aes(y = demand), linewidth = 0.4, alpha = 0.6) +
geom_line(aes(y = rolling_mean_30), linewidth = 1) +
labs(
title = "Electricity Demand with 30-Day Rolling Mean",
x = "Date",
y = "Electricity Demand"
)+
theme_minimal()
ggsave(
filename = file.path(figures_path, "03_rolling_mean_check.png"),
plot = p_rolling_mean,
width = 10,
height = 6,
dpi = 300
)

print(p_rolling_mean)
p_rolling_sd <- ggplot(
electricity_data,
aes(x = date, y = rolling_sd_30)
)+
geom_line(linewidth = 0.6, na.rm = TRUE) +
labs(
title = "30-Day Rolling Standard Deviation of Electricity Demand",
x = "Date",
y = "Rolling Standard Deviation"
)+
theme_minimal()
ggsave(
filename = file.path(figures_path, "03_rolling_standard_deviation_check.png"),
plot = p_rolling_sd,
width = 10,
height = 6,
dpi = 300
)
print(p_rolling_sd)
# ------------------------------
# STL Decomposition
# ------------------------------
# STL decomposition is included to support the discussion of trend and seasonality.
png(
filename = file.path(figures_path, "03_stl_decomposition.png"),
width = 1000,
height = 700
)
plot(
stl(demand_ts, s.window = "periodic"),
main = "STL Decomposition of Electricity Demand"
)
dev.off()
# ------------------------------
# Original ACF and PACF
# ------------------------------
png(
filename = file.path(figures_path, "03_original_acf.png"),
width = 900,
height = 600
)
acf(
demand_ts,
lag.max = 56,

main = "ACF of Original Electricity Demand"
)
dev.off()
png(
filename = file.path(figures_path, "03_original_pacf.png"),
width = 900,
height = 600
)
pacf(
demand_ts,
lag.max = 56,
main = "PACF of Original Electricity Demand"
)
dev.off()
# ------------------------------
# ADF and KPSS Helper Functions
# ------------------------------
run_adf_test <- function(series, series_name) {
result <- adf.test(
na.omit(series),
alternative = "stationary"
)
data.frame(
Series = series_name,
Test = "ADF",
Null_Hypothesis = "Series is non-stationary",
Test_Statistic = as.numeric(result$statistic),
Lag_Order = as.numeric(result$parameter),
P_Value = result$p.value,
Decision_5_Percent = ifelse(
result$p.value < 0.05,
"Reject H0: evidence of stationarity",
"Fail to reject H0: evidence of non-stationarity"
)
)
}
run_kpss_test <- function(series, series_name) {
result <- kpss.test(
na.omit(series),
null = "Level"
)
data.frame(
Series = series_name,
Test = "KPSS",
Null_Hypothesis = "Series is stationary",
Test_Statistic = as.numeric(result$statistic),
Lag_Order = as.numeric(result$parameter),
P_Value = result$p.value,
Decision_5_Percent = ifelse(

result$p.value < 0.05,
"Reject H0: evidence of non-stationarity",
"Fail to reject H0: evidence of stationarity"
)
)
}
# ------------------------------
# Stationarity Tests on Original Series
# ------------------------------
adf_original <- run_adf_test(
demand_ts,
"Original demand"
)
kpss_original <- run_kpss_test(
demand_ts,
"Original demand"
)
cat("\n==========================================\n")
cat("ADF Test: Original Demand Series\n")
cat("==========================================\n")
print(adf_original)
cat("\n==========================================\n")
cat("KPSS Test: Original Demand Series\n")
cat("==========================================\n")
print(kpss_original)
# ------------------------------
# First Differencing
# ------------------------------
# First differencing is used to remove non-stationarity in the mean.
demand_diff1 <- diff(
demand_ts,
differences = 1
)
diff1_dates <- electricity_data$date[-1]
diff1_data <- data.frame(
date = diff1_dates,
demand_diff1 = as.numeric(demand_diff1)
)
p_diff1 <- ggplot(
diff1_data,
aes(x = date, y = demand_diff1)
)+
geom_line(linewidth = 0.5) +
geom_hline(yintercept = 0, linetype = "dashed") +
labs(
title = "First Differenced Electricity Demand Series",

x = "Date",
y = "First Differenced Demand"
)+
theme_minimal()
ggsave(
filename = file.path(figures_path, "03_first_differenced_series.png"),
plot = p_diff1,
width = 10,
height = 6,
dpi = 300
)
print(p_diff1)
adf_diff1 <- run_adf_test(
demand_diff1,
"First differenced demand"
)
kpss_diff1 <- run_kpss_test(
demand_diff1,
"First differenced demand"
)
cat("\n==========================================\n")
cat("ADF Test: First Differenced Demand Series\n")
cat("==========================================\n")
print(adf_diff1)
cat("\n==========================================\n")
cat("KPSS Test: First Differenced Demand Series\n")
cat("==========================================\n")
print(kpss_diff1)
png(
filename = file.path(figures_path, "03_first_differenced_acf.png"),
width = 900,
height = 600
)
acf(
na.omit(demand_diff1),
lag.max = 56,
main = "ACF of First Differenced Electricity Demand"
)
dev.off()
png(
filename = file.path(figures_path, "03_first_differenced_pacf.png"),
width = 900,
height = 600
)
pacf(
na.omit(demand_diff1),

lag.max = 56,
main = "PACF of First Differenced Electricity Demand"
)
dev.off()
# ------------------------------
# Seasonal Differencing
# ------------------------------
# Because the data is daily and frequency = 7,
# seasonal differencing with lag 7 checks for weekly seasonal dependence.
demand_seasonal_diff <- diff(
demand_ts,
lag = 7,
differences = 1
)
seasonal_diff_dates <- electricity_data$date[-c(1:7)]
seasonal_diff_data <- data.frame(
date = seasonal_diff_dates,
demand_seasonal_diff = as.numeric(demand_seasonal_diff)
)
p_seasonal_diff <- ggplot(
seasonal_diff_data,
aes(x = date, y = demand_seasonal_diff)
)+
geom_line(linewidth = 0.5) +
geom_hline(yintercept = 0, linetype = "dashed") +
labs(
title = "Seasonally Differenced Electricity Demand Series",
subtitle = "Seasonal differencing with lag 7",
x = "Date",
y = "Seasonally Differenced Demand"
)+
theme_minimal()
ggsave(
filename = file.path(figures_path, "03_seasonal_differenced_series.png"),
plot = p_seasonal_diff,
width = 10,
height = 6,
dpi = 300
)
print(p_seasonal_diff)
adf_seasonal_diff <- run_adf_test(
demand_seasonal_diff,
"Seasonally differenced demand"
)
kpss_seasonal_diff <- run_kpss_test(
demand_seasonal_diff,

"Seasonally differenced demand"
)
cat("\n==========================================\n")
cat("ADF Test: Seasonally Differenced Demand Series\n")
cat("==========================================\n")
print(adf_seasonal_diff)
cat("\n==========================================\n")
cat("KPSS Test: Seasonally Differenced Demand Series\n")
cat("==========================================\n")
print(kpss_seasonal_diff)
png(
filename = file.path(figures_path, "03_seasonal_differenced_acf.png"),
width = 900,
height = 600
)
acf(
na.omit(demand_seasonal_diff),
lag.max = 56,
main = "ACF of Seasonally Differenced Electricity Demand"
)
dev.off()
png(
filename = file.path(figures_path, "03_seasonal_differenced_pacf.png"),
width = 900,
height = 600
)
pacf(
na.omit(demand_seasonal_diff),
lag.max = 56,
main = "PACF of Seasonally Differenced Electricity Demand"
)
dev.off()
# ------------------------------
# First + Seasonal Differencing
# ------------------------------
# This transformation is useful if both trend/non-seasonal movement
# and weekly seasonal movement are present.
demand_diff1_seasonal <- diff(
demand_diff1,
lag = 7,
differences = 1
)
diff1_seasonal_dates <- electricity_data$date[-c(1:8)]
diff1_seasonal_data <- data.frame(

date = diff1_seasonal_dates,
demand_diff1_seasonal = as.numeric(demand_diff1_seasonal)
)
p_diff1_seasonal <- ggplot(
diff1_seasonal_data,
aes(x = date, y = demand_diff1_seasonal)
)+
geom_line(linewidth = 0.5) +
geom_hline(yintercept = 0, linetype = "dashed") +
labs(
title = "First and Seasonally Differenced Electricity Demand Series",
subtitle = "First differencing followed by seasonal differencing with lag 7",
x = "Date",
y = "First + Seasonally Differenced Demand"
)+
theme_minimal()
ggsave(
filename = file.path(figures_path, "03_first_and_seasonal_differenced_series.png"),
plot = p_diff1_seasonal,
width = 10,
height = 6,
dpi = 300
)
print(p_diff1_seasonal)
adf_diff1_seasonal <- run_adf_test(
demand_diff1_seasonal,
"First + seasonally differenced demand"
)
kpss_diff1_seasonal <- run_kpss_test(
demand_diff1_seasonal,
"First + seasonally differenced demand"
)
cat("\n==========================================\n")
cat("ADF Test: First + Seasonally Differenced Demand Series\n")
cat("==========================================\n")
print(adf_diff1_seasonal)
cat("\n==========================================\n")
cat("KPSS Test: First + Seasonally Differenced Demand Series\n")
cat("==========================================\n")
print(kpss_diff1_seasonal)
png(
filename = file.path(figures_path, "03_first_and_seasonal_differenced_acf.png"),
width = 900,
height = 600
)
acf(
na.omit(demand_diff1_seasonal),
lag.max = 56,
main = "ACF of First + Seasonally Differenced Electricity Demand"

)
dev.off()
png(
filename = file.path(figures_path, "03_first_and_seasonal_differenced_pacf.png"),
width = 900,
height = 600
)
pacf(
na.omit(demand_diff1_seasonal),
lag.max = 56,
main = "PACF of First + Seasonally Differenced Electricity Demand"
)
dev.off()
# ------------------------------
# Estimate Recommended Differencing Orders
# ------------------------------
# ndiffs estimates the non-seasonal differencing order d.
# nsdiffs estimates the seasonal differencing order D.
recommended_d_adf <- forecast::ndiffs(
demand_ts,
alpha = 0.05,
test = "adf"
)
recommended_d_kpss <- forecast::ndiffs(
demand_ts,
alpha = 0.05,
test = "kpss"
)
recommended_D <- forecast::nsdiffs(
demand_ts
)
recommended_d_final <- max(
recommended_d_adf,
recommended_d_kpss
)
recommended_differencing <- data.frame(
Component = c(
"Non-seasonal differencing",
"Seasonal differencing"
),
Symbol = c(
"d",
"D"
),
Recommended_Value = c(
recommended_d_final,

recommended_D
),
Method_Used = c(
"Based on ADF, KPSS, visual trend check, and differenced ACF/PACF",
"Based on weekly seasonality check using frequency = 7"
),
Interpretation = c(
"Used to stabilise the mean of the electricity demand series if required.",
"Used to account for weekly seasonal behaviour in daily electricity demand if required."
)
)
# ------------------------------
# Save All Test Results
# ------------------------------
stationarity_tests <- rbind(
adf_original,
kpss_original,
adf_diff1,
kpss_diff1,
adf_seasonal_diff,
kpss_seasonal_diff,
adf_diff1_seasonal,
kpss_diff1_seasonal
)
write.csv(
stationarity_tests,
file.path(tables_path, "03_stationarity_test_results.csv"),
row.names = FALSE
)
write.csv(
recommended_differencing,
file.path(tables_path, "03_recommended_differencing.csv"),
row.names = FALSE
)
cat("\n==========================================\n")
cat("Stationarity Test Results Summary\n")
cat("==========================================\n")
print(stationarity_tests)
cat("\n==========================================\n")
cat("Recommended SARIMA Differencing Orders\n")
cat("==========================================\n")
print(recommended_differencing)
# ------------------------------
# Create Report-Ready Interpretation File
# ------------------------------
interpretation_text <- c(
"Stationarity Analysis Interpretation",
"",
"The stationarity analysis was conducted on the daily electricity demand series.",
"The original series was first inspected using a time series plot, rolling mean, rolling standard deviation, ACF

and PACF plots.",
"The ADF test was applied with the null hypothesis that the series is non-stationary.",
"The KPSS test was also applied as a confirmation test, where the null hypothesis is that the series is
stationary.",
"First differencing was used to assess whether non-seasonal changes in the mean could be stabilised.",
"Seasonal differencing with lag 7 was used because the dataset contains daily observations and the time series
object was defined with frequency = 7.",
"The ACF and PACF plots of the differenced series were produced to support the following SARIMA model
specification stage.",
"",
paste("Recommended non-seasonal differencing order, d =", recommended_d_final),
paste("Recommended seasonal differencing order, D =", recommended_D),
"",
"These recommended values should be used as guidance for the model specification stage."
)
writeLines(
interpretation_text,
con = file.path(tables_path, "03_stationarity_interpretation.txt")
)
# ------------------------------
# Save Main R Objects for Later Scripts
# ------------------------------
saveRDS(
list(
demand_ts = demand_ts,
demand_diff1 = demand_diff1,
demand_seasonal_diff = demand_seasonal_diff,
demand_diff1_seasonal = demand_diff1_seasonal,
stationarity_tests = stationarity_tests,
recommended_differencing = recommended_differencing
),
file = file.path(outputs_path, "03_stationarity_objects.rds")
)
cat("\n==========================================\n")
cat("Stationarity Analysis Completed Successfully\n")
cat("==========================================\n")
cat("\nFiles saved in:\n")
cat(figures_path, "\n")
cat(tables_path, "\n")
cat("\nMain outputs created:\n")
cat("- 03_original_demand_series.png\n")
cat("- 03_rolling_mean_check.png\n")
cat("- 03_rolling_standard_deviation_check.png\n")
cat("- 03_stl_decomposition.png\n")
cat("- 03_original_acf.png\n")
cat("- 03_original_pacf.png\n")
cat("- 03_first_differenced_series.png\n")
cat("- 03_first_differenced_acf.png\n")
cat("- 03_first_differenced_pacf.png\n")
cat("- 03_seasonal_differenced_series.png\n")
cat("- 03_seasonal_differenced_acf.png\n")
cat("- 03_seasonal_differenced_pacf.png\n")
cat("- 03_first_and_seasonal_differenced_series.png\n")
cat("- 03_first_and_seasonal_differenced_acf.png\n")
cat("- 03_first_and_seasonal_differenced_pacf.png\n")

cat("- 03_stationarity_test_results.csv\n")
cat("- 03_recommended_differencing.csv\n")
cat("- 03_stationarity_interpretation.txt\n")
cat("- 03_stationarity_objects.rds\n")
# ------------------------------
# End of Script
# -------------------------------
