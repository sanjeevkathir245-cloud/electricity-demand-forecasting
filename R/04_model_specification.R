# ==========================================
# MATH1318 Assignment 3
# 04 SARIMA Model Specification and Identification
# ==========================================
required_packages <- c(
"dplyr",
"ggplot2",
"forecast",
"tseries",
"TSA",
"lmtest"
)
for (pkg in required_packages) {
if (!require(pkg, character.only = TRUE)) {
install.packages(pkg)
library(pkg, character.only = TRUE)
}
}
sort.score <- function(x, score = c("bic", "aic")) {
if (score == "aic") {
x[with(x, order(AIC)), ]
} else if (score == "bic") {
x[with(x, order(BIC)), ]
} else {
warning('score only accepts "aic" or "bic"')
}
}
project_root <- "."
outputs_path <- file.path(project_root, "outputs")
figures_path <- file.path(outputs_path, "figures")
tables_path <- file.path(outputs_path, "tables")
if (!dir.exists(figures_path)) dir.create(figures_path, recursive = TRUE)
if (!dir.exists(tables_path)) dir.create(tables_path, recursive = TRUE)
stationarity_objects <- readRDS(file.path(outputs_path, "03_stationarity_objects.rds"))
demand_ts <- stationarity_objects$demand_ts
recommended_differencing <- stationarity_objects$recommended_differencing
d_val <- recommended_differencing$Recommended_Value[1]

D_val <- recommended_differencing$Recommended_Value[2]
if (d_val == 1 && D_val == 1) {
stationary_series <- stationarity_objects$demand_diff1_seasonal
} else if (d_val == 1 && D_val == 0) {
stationary_series <- stationarity_objects$demand_diff1
} else if (d_val == 0 && D_val == 1) {
stationary_series <- stationarity_objects$demand_seasonal_diff
} else {
stationary_series <- stationarity_objects$demand_ts
}
png(
filename = file.path(figures_path, "04_stationary_acf_pacf.png"),
width = 1200,
height = 600
)
par(mfrow = c(1, 2))
acf(na.omit(stationary_series), lag.max = 56, main = "ACF of Stationary Electricity Demand")
pacf(na.omit(stationary_series), lag.max = 56, main = "PACF of Stationary Electricity Demand")
par(mfrow = c(1, 1))
dev.off()
cat("\n==========================================\n")
cat("Extended Autocorrelation Function (EACF)\n")
cat("==========================================\n")
sink(file.path(tables_path, "04_eacf_output.txt"))
eacf(na.omit(stationary_series), ar.max = 5, ma.max = 5)
sink()
eacf(na.omit(stationary_series), ar.max = 5, ma.max = 5)
png(
filename = file.path(figures_path, "04_bic_table_armasubsets.png"),
width = 800,
height = 600
)
options(warn = -1)
bic_res <- armasubsets(
y = na.omit(stationary_series),
nar = 7,
nma = 7,
y.name = "p",
ar.method = "ols"
)
plot(bic_res)
options(warn = 0)
dev.off()
cat("\n==========================================\n")
cat("Fitting Candidate Models Including Refined Seasonal Models\n")
cat("==========================================\n")
model_1 <- forecast::Arima(

demand_ts,
order = c(6, d_val, 1),
seasonal = list(order = c(0, D_val, 1), period = 7),
method = "ML"
)
model_2 <- forecast::Arima(
demand_ts,
order = c(6, d_val, 2),
seasonal = list(order = c(0, D_val, 1), period = 7),
method = "ML"
)
model_3 <- forecast::Arima(
demand_ts,
order = c(3, d_val, 3),
seasonal = list(order = c(0, D_val, 1), period = 7),
method = "ML"
)
model_4 <- forecast::Arima(
demand_ts,
order = c(1, d_val, 1),
seasonal = list(order = c(0, D_val, 1), period = 7),
method = "ML"
)
model_5 <- forecast::Arima(
demand_ts,
order = c(2, 1, 2),
seasonal = list(order = c(0, 1, 1), period = 7),
method = "ML"
)
model_6 <- forecast::Arima(
demand_ts,
order = c(2, 1, 1),
seasonal = list(order = c(0, 1, 1), period = 7),
method = "ML"
)
model_7 <- forecast::Arima(
demand_ts,
order = c(1, 1, 1),
seasonal = list(order = c(1, 0, 1), period = 7),
method = "ML"
)
cat("\n--- Model 1: SARIMA(6,1,1)(0,0,1)[7] ---\n")
print(coeftest(model_1))
cat("\n--- Model 2: SARIMA(6,1,2)(0,0,1)[7] ---\n")
print(coeftest(model_2))
cat("\n--- Model 3: SARIMA(3,1,3)(0,0,1)[7] ---\n")
print(coeftest(model_3))

cat("\n--- Model 4: SARIMA(1,1,1)(0,0,1)[7] ---\n")
print(coeftest(model_4))
cat("\n--- Model 5: SARIMA(2,1,2)(0,1,1)[7] ---\n")
print(coeftest(model_5))
cat("\n--- Model 6: SARIMA(2,1,1)(0,1,1)[7] ---\n")
print(coeftest(model_6))
cat("\n--- Model 7: SARIMA(1,1,1)(1,0,1)[7] ---\n")
print(coeftest(model_7))
model_comparison <- data.frame(
Model = c(
"SARIMA(6,1,1)(0,0,1)[7]",
"SARIMA(6,1,2)(0,0,1)[7]",
"SARIMA(3,1,3)(0,0,1)[7]",
"SARIMA(1,1,1)(0,0,1)[7]",
"SARIMA(2,1,2)(0,1,1)[7]",
"SARIMA(2,1,1)(0,1,1)[7]",
"SARIMA(1,1,1)(1,0,1)[7]"
),
AIC = c(
AIC(model_1), AIC(model_2), AIC(model_3), AIC(model_4),
AIC(model_5), AIC(model_6), AIC(model_7)
),
BIC = c(
BIC(model_1), BIC(model_2), BIC(model_3), BIC(model_4),
BIC(model_5), BIC(model_6), BIC(model_7)
)
)
best_aic <- sort.score(model_comparison, score = "aic")
best_bic <- sort.score(model_comparison, score = "bic")
write.csv(best_aic, file.path(tables_path, "04_model_comparison_AIC_sorted.csv"), row.names = FALSE)
write.csv(best_bic, file.path(tables_path, "04_model_comparison_BIC_sorted.csv"), row.names = FALSE)
cat("\n==========================================\n")
cat("Model Comparison Sorted by AIC\n")
cat("==========================================\n")
print(best_aic)
cat("\n==========================================\n")
cat("Model Comparison Sorted by BIC\n")
cat("==========================================\n")
print(best_bic)
saveRDS(
list(
model_1 = model_1,
model_2 = model_2,
model_3 = model_3,
model_4 = model_4,
model_5 = model_5,
model_6 = model_6,
model_7 = model_7,
comparison_table = best_aic

),
file = file.path(outputs_path, "04_candidate_models.rds")
)
winning_model_aic <- best_aic$Model[1]
winning_model_bic <- best_bic$Model[1]
justification_text <- c(
"SARIMA Model Specification and Justification",
"============================================",
"",
"The original model specification identified SARIMA(6,1,2)(0,0,1)[7] as the strongest model based on AIC
and BIC.",
"However, residual diagnostics showed strong remaining autocorrelation, so additional simpler seasonal
models with D = 1 were tested.",
"",
"Additional refined models tested:",
"1. SARIMA(2,1,2)(0,1,1)[7]",
"2. SARIMA(2,1,1)(0,1,1)[7]",
"3. SARIMA(1,1,1)(1,0,1)[7]",
"",
sprintf("Lowest AIC model from specification stage: %s", winning_model_aic),
sprintf("Lowest BIC model from specification stage: %s", winning_model_bic),
"",
"Final selection will be confirmed in the model fitting script using both accuracy and residual diagnostics."
)
writeLines(
justification_text,
con = file.path(tables_path, "04_model_justification_writeup.txt")
)
cat("\n==========================================\n")
cat("Model Specification Completed Successfully\n")
cat("==========================================\n")
