# Forecasting Netflix Stock Prices with ARIMA, SARIMA and ETS (R)

Can classical time series models forecast Netflix's share price? This project compares three of them on 10 years of data.

Individual project, Applied Time Series Forecasting with R course (Master's in Business Analytics, Mediterranean School of Business, Tunis, April 2026).

**Full analysis with code and charts:** [`netflix_forecasting.md`](netflix_forecasting.md)

![Netflix monthly price](netflix_forecasting_files/figure-gfm/plot-monthly-1.png)

## The data

`nflx_2014_2023.csv` (from Kaggle): daily Netflix (NFLX) prices from January 2014 to December 2023. Only the **closing price** is used.

## Method

1. **Monthly averages:** 10 years of daily prices turned into **120 monthly points**.
2. **Log transformation** to make the big price swings more stable.
3. **Stationarity tests:** ADF p-value = 0.47 and KPSS p-value = 0.01, so the series is not stationary. After **first differencing**, ADF p-value = 0.01, so it becomes stationary.
4. **ACF and PACF** to see how much each month depends on the previous ones.
5. **Chronological split:** 96 months for training (2014–2021), 12 for validation (2022) and 12 for testing (2023).
6. **Three models:** ARIMA, SARIMA (ARIMA with seasonality) and ETS (exponential smoothing), with residual checks (Ljung-Box).

## Results (test set, 2023)

| Model | Selected form | RMSE | MAPE | Ljung-Box p-value |
|---|---|---|---|---|
| ARIMA | ARIMA(0,1,2) with drift | 0.615 | 10.27% | 0.93 |
| SARIMA | same as ARIMA (no seasonal part was useful) | 0.615 | 10.27% | 0.93 |
| ETS | exponential smoothing | **0.614** | **10.25%** | 0.68 |

Errors are measured on the log price.

![Forecasts vs actual](netflix_forecasting_files/figure-gfm/visual-comparison-1.png)

## What this shows

- **ETS has the lowest error, but only by a very small margin**: the three models give almost the same forecast.
- **No seasonality:** when seasonality was allowed, the automatic selection still chose a non-seasonal model. Netflix's price has no regular yearly pattern.
- **The main lesson:** all three models were trained on 2014–2021, when the price was rising strongly. They could not foresee the **2022 crash**, so they keep forecasting a rising price for 2023 and stay well above the real values. Models that only look at past prices cannot predict shocks like this. News, earnings or market data would be needed.

## Files

| File | Content |
|---|---|
| `netflix_forecasting.Rmd` | R Markdown source (code + text) |
| `netflix_forecasting.md` | Knitted report with all outputs and charts, readable on GitHub |
| `netflix_forecasting_files/` | Charts produced by the report |
| `nflx_2014_2023.csv` | The dataset |

## How to run it

```r
install.packages(c("forecast", "tseries", "ggplot2", "dplyr", "lubridate", "rmarkdown"))
rmarkdown::render("netflix_forecasting.Rmd")
```

## Tools

R · forecast · tseries · ggplot2 · dplyr · lubridate · R Markdown
