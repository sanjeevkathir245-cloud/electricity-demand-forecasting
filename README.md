# Electricity Demand Forecasting (Time Series, R)

Forecasting daily electricity demand with seasonal ARIMA (SARIMA) models in R.
Group project for **MATH1318 Time Series Analysis**, Master of Analytics, RMIT University (2026).

![Daily electricity demand](images/demand_series.png)

## Question
Can daily electricity demand be modelled with SARIMA methods well enough to produce useful short-term forecasts?

## Data
*Daily Electricity Price and Demand Data*: **2,106 daily observations from 2015 onwards**, with demand, price, temperature, rainfall, solar exposure, school-day and holiday fields. The model uses demand only (a univariate model). The raw data file is not included in this repo.

## What I did
1. **Cleaning:** converted dates, checked for missing values and filled missing rainfall and solar exposure with the median.
2. **Exploration:** time series, seasonal and rolling plots, plus ACF/PACF. These showed a strong **weekly (7-day) seasonal cycle** and changing volatility.
3. **Stationarity:** ADF and KPSS tests on the original, first-differenced and seasonally differenced series.
4. **Model selection:** compared 7 candidate SARIMA models on AIC, BIC, error measures and residual diagnostics (Ljung-Box, Shapiro-Wilk, Q-Q plots).
5. **Forecast:** produced a **14-day forecast** with 80% and 95% prediction intervals.

## Result
- Selected model: **SARIMA(2,1,2)(0,1,1)[7]**. It had the lowest AIC and BIC and in-sample **MAPE ≈ 4.2%** (RMSE ≈ 7,016). All of its parameters were significant at the 5% level.
- Information criteria alone were not enough. A competing model scored well on AIC but failed every residual autocorrelation test.

![14-day forecast](images/forecast_14_day.png)

## Limitations and next steps
- The residuals still show volatility clustering. GARCH-type models could capture this.
- Adding weather variables (temperature, rainfall, solar) through ARIMAX is the obvious next step.

## Repo contents
| File | Step |
|---|---|
| `R/01_data_cleaning.R` | Import, dates, missing values, ts object |
| `R/02_descriptive_analysis.R` | Plots and summary statistics |
| `R/03_stationarity.R` | ADF/KPSS tests and differencing |
| `R/04_model_specification.R` | ACF/PACF/EACF and candidate models |
| `R/05_model_fitting.R` | Estimation and model comparison |
| `R/06_diagnostics.R` | Residual diagnostics |
| `R/07_forecasting.R` | 14-day forecast and export |

Packages: `dplyr`, `lubridate`, `ggplot2`, `forecast`, `tseries`, `TSA`, `lmtest`.

## Team
Sanjeev Kathir Akilan, Hardik Ramparia, Aditi Dagdu and Chanduru Ananthakumar (RMIT University).
