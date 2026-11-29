# ==========================================
# MATH1318 Assignment 3
# 07 Time Series Forecasting and Final Outputs
# ==========================================
required_packages <- c(

"dplyr",
"ggplot2",
"forecast"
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
project_root <- "."
outputs_path <- file.path(project_root, "outputs")
figures_path <- file.path(outputs_path, "figures")
tables_path <- file.path(outputs_path, "tables")
if (!dir.exists(figures_path)) {
dir.create(figures_path, recursive = TRUE)
}
if (!dir.exists(tables_path)) {
dir.create(tables_path, recursive = TRUE)
}
# ------------------------------
# Load Final Champion Model
# ------------------------------
fitted_champion_objects <- readRDS(
file.path(outputs_path, "05_fitted_champion_objects.rds")
)
champion_model <- fitted_champion_objects$champion_model
selected_model_name <- fitted_champion_objects$selected_model_name
cat("\n==========================================\n")
cat("Launching Automated Forecasting Pipeline\n")
cat("==========================================\n")
cat("\nSelected Forecasting Model:\n")
print(selected_model_name)
# ------------------------------
# Forecast Function
# ------------------------------
generate_and_export_forecasts <- function(
model_fit,
model_name,
h_horizon,
fig_dir,

tab_dir
){
cat(
sprintf(
"\nExecuting Forward Forecast Pipeline for Horizon: %d periods\n",
h_horizon
)
)
cat(paste(rep("=", 50), collapse = ""), "\n")
# ------------------------------
# Generate Forecast
# ------------------------------
fc_obj <- forecast::forecast(
model_fit,
h = h_horizon
)
# ------------------------------
# Forecast Table
# ------------------------------
fc_table <- data.frame(
Time_Horizon = seq_len(h_horizon),
Point_Forecast = as.numeric(fc_obj$mean),
Lower_80 = as.numeric(fc_obj$lower[, 1]),
Upper_80 = as.numeric(fc_obj$upper[, 1]),
Lower_95 = as.numeric(fc_obj$lower[, 2]),
Upper_95 = as.numeric(fc_obj$upper[, 2])
)
write.csv(
fc_table,
file.path(
tab_dir,
"07_table1_demand_point_forecasts.csv"
),
row.names = FALSE
)
print(fc_table)
# ------------------------------
# Forecast Plot
# ------------------------------
png(
filename = file.path(
fig_dir,
"07_figure1_electricity_demand_forecast.png"
),
width = 1200,
height = 700
)

plot(
fc_obj,
include = 90,
col = "black",
fcol = "blue",
flwd = 2,
main = paste(
"14-Day Electricity Demand Forecast\n",
model_name
),
xlab = "Time",
ylab = "Electricity Demand",
shaded = TRUE,
shadecols = c("lightblue", "lavender")
)
grid(
col = "lightgray",
lty = "dotted"
)
legend(
"topleft",
legend = c(
"Historical Demand",
"Forecast Mean",
"80% Prediction Interval",
"95% Prediction Interval"
),
col = c(
"black",
"blue",
"lightblue",
"lavender"
),
lty = c(1, 1, 1, 1),
lwd = c(2, 2, 6, 6),
bty = "n"
)
dev.off()
# ------------------------------
# Forecast Summary
# ------------------------------
mean_cycle_1 <- mean(
fc_table$Point_Forecast[1:7]
)
mean_cycle_2 <- mean(
fc_table$Point_Forecast[8:14]
)
writeup_text <- c(
"Out-of-Sample Forecasting Summary",

"=================================",
"",
paste(
"Final selected forecasting model:",
model_name
),
"",
"1. Forecasting Overview:",
sprintf(
"A 14-day out-of-sample electricity demand forecast was generated using the refined seasonal SARIMA
model."
),
sprintf(
"The average forecast for the first weekly cycle is %.2f units.",
mean_cycle_1
),
sprintf(
"The average forecast for the second weekly cycle is %.2f units.",
mean_cycle_2
),
"",
"2. Forecast Interpretation:",
"The forecasts preserve the weekly cyclical behaviour identified during descriptive and stationarity analysis.",
"The prediction intervals widen gradually over the forecast horizon, reflecting increasing uncertainty in future
electricity demand values.",
"",
"3. Final Model Conclusion:",
"The refined SARIMA(2,1,2)(0,1,1)[7] model was selected because it achieved:",
"- Lower AIC and RMSE",
"- Stronger residual white-noise behaviour",
"- Improved Ljung-Box diagnostics",
"- Better model parsimony",
"- Stable forecasting performance",
"",
"4. Future Improvements:",
"Future work may incorporate exogenous weather variables such as temperature, rainfall, and solar exposure
using ARIMAX models.",
"Additional volatility modelling using GARCH-type approaches may further improve variance forecasting."
)

writeLines(
writeup_text,
con = file.path(
tab_dir,
"07_text1_forecasting_final_report.txt"
)
)
return(fc_obj)
}
# ------------------------------
# Run Final Forecast
# ------------------------------
final_forecast_output <- generate_and_export_forecasts(
model_fit = champion_model,
model_name = selected_model_name,
h_horizon = 14,
fig_dir = figures_path,
tab_dir = tables_path
)
# ------------------------------
# Save Forecast Object
# ------------------------------
saveRDS(
list(
selected_model_name = selected_model_name,
forecast_object = final_forecast_output
),
file = file.path(
outputs_path,
"07_forecast_objects.rds"
)
)
cat("\n==========================================\n")
cat("Forecasting Pipeline Completed Successfully\n")
cat("==========================================\n")
