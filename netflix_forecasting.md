Forecasting Netflix Stock Prices with ARIMA, SARIMA and ETS
================
Abdelaziz Dhouib
2026-04-30

# Loading the Data

``` r
data <- read.csv("nflx_2014_2023.csv")
head(data)
```

    ##       date     open     high      low    close   volume    rsi_7   rsi_14
    ## 1 1/2/2014 52.40143 52.51143 51.54286 51.83143 12325600 34.72966 49.18358
    ## 2 1/3/2014 52.00000 52.49571 51.84286 51.87143 10817100 35.58789 49.45721
    ## 3 1/6/2014 51.89000 52.04429 50.47572 51.36714 15501500 29.82067 46.08790
    ## 4 1/7/2014 49.68428 49.69857 48.15286 48.50000 36167600 14.37186 32.52209
    ## 5 1/8/2014 48.10429 49.42571 48.07429 48.71286 20001100 18.04905 34.07355
    ## 6 1/9/2014 48.82429 49.14000 47.85714 48.15000 17007200 15.93761 31.97969
    ##        cci_7    cci_14   sma_50   ema_50  sma_100  ema_100       macd bollinger
    ## 1  -89.57320 -131.2886 50.11283 50.23516 46.38543 46.65070  0.7519294  52.60736
    ## 2  -65.82058 -103.0262 50.22877 50.29933 46.53757 46.75473  0.6242587  52.65614
    ## 3 -121.47256 -139.6406 50.31257 50.34120 46.68097 46.84662  0.4768898  52.66693
    ## 4 -206.76217 -238.0291 50.33623 50.26900 46.79196 46.87956  0.1272773  52.56021
    ## 5 -117.83671 -180.7668 50.37326 50.20797 46.91707 46.91607 -0.1311061  52.45536
    ## 6  -88.16875 -153.8399 50.43911 50.12726 47.02876 46.94065 -0.3769492  52.26929
    ##   TrueRange    atr_7   atr_14 next_day_close
    ## 1  1.052857 1.161182 1.247748       51.87143
    ## 2  0.664283 1.090197 1.206072       51.36714
    ## 3  1.568569 1.158535 1.231965       48.50000
    ## 4  3.214283 1.452214 1.373559       48.71286
    ## 5  1.351426 1.437815 1.371978       48.15000
    ## 6  1.282856 1.415678 1.365612       47.44857

``` r
data$date <- as.Date(data$date, format = "%m/%d/%Y")


df <- data[, c("date", "close")]
df <- df[order(df$date), ]

cat("Dataset dimensions:", dim(df), "\n")
```

    ## Dataset dimensions: 2516 2

``` r
cat("Date range:", as.character(min(df$date)), "to", as.character(max(df$date)), "\n")
```

    ## Date range: 2014-01-02 to 2023-12-29

``` r
head(df)
```

    ##         date    close
    ## 1 2014-01-02 51.83143
    ## 2 2014-01-03 51.87143
    ## 3 2014-01-06 51.36714
    ## 4 2014-01-07 48.50000
    ## 5 2014-01-08 48.71286
    ## 6 2014-01-09 48.15000

## Exploring the Structure

``` r
str(df)
```

    ## 'data.frame':    2516 obs. of  2 variables:
    ##  $ date : Date, format: "2014-01-02" "2014-01-03" ...
    ##  $ close: num  51.8 51.9 51.4 48.5 48.7 ...

``` r
summary(df$close)
```

    ##    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
    ##   44.89  110.06  288.23  274.49  384.56  691.69

``` r
cat("\nMissing values:", sum(is.na(df$close)), "\n")
```

    ## 
    ## Missing values: 0

## Plotting the Raw Time Series

``` r
ggplot(df, aes(x = date, y = close)) +
  geom_line(color = "#E50914", linewidth = 0.7) +
  labs(
    title = "Netflix (NFLX) Daily Closing Price (2014–2023)",
    x = "Date",
    y = "Close Price (USD)"
  ) +
  theme_minimal(base_size = 13)
```

![](netflix_forecasting_files/figure-gfm/plot-raw-1.png)<!-- -->

# Preprocessing & Stationarity Check

## Converting to Monthly Data

``` r
df$month <- floor_date(df$date, "month")
monthly <- df %>%
  group_by(month) %>%
  summarise(close = mean(close, na.rm = TRUE))

# Convert to time series object
ts_data <- ts(monthly$close,
              start = c(2014, 1),
              frequency = 12)

cat("Monthly time series created:", length(ts_data), "observations\n")
```

    ## Monthly time series created: 120 observations

## Plotting Monthly Series

``` r
autoplot(ts_data) +
  labs(
    title = "Netflix Monthly Average Closing Price (2014–2023)",
    x = "Year",
    y = "Price (USD)"
  ) +
  theme_minimal(base_size = 13)
```

![](netflix_forecasting_files/figure-gfm/plot-monthly-1.png)<!-- -->

## Log Transformation

``` r
ts_log <- log(ts_data)
autoplot(ts_log, colour = "#221F1F") +
  labs(
    title = "Log-Transformed Netflix Closing Price",
    x = "Year",
    y = "Log Price"
  ) +
  theme_minimal(base_size = 13)
```

![](netflix_forecasting_files/figure-gfm/log-transform-1.png)<!-- -->

## Stationarity Tests

``` r
# ADF test (Augmented Dickey-Fuller): H0 = the series is NOT stationary
adf_result <- adf.test(ts_log)
print(adf_result)
```

    ## 
    ##  Augmented Dickey-Fuller Test
    ## 
    ## data:  ts_log
    ## Dickey-Fuller = -2.2665, Lag order = 4, p-value = 0.4659
    ## alternative hypothesis: stationary

``` r
# KPSS test: H0 = the series IS stationary
kpss_result <- kpss.test(ts_log)
print(kpss_result)
```

    ## 
    ##  KPSS Test for Level Stationarity
    ## 
    ## data:  ts_log
    ## KPSS Level = 2.0126, Truncation lag parameter = 4, p-value = 0.01

**Interpretation:** if the ADF p-value is above 0.05 (and the KPSS
p-value below 0.05), the series is non-stationary, so we apply
differencing.

## First Differencing

``` r
ts_diff <- diff(ts_log)

autoplot(ts_diff) +
  labs(
    title = "First-Differenced Log Price",
    x = "Year",
    y = "Differenced Log Price"
  ) +
  theme_minimal(base_size = 13)
```

![](netflix_forecasting_files/figure-gfm/differencing-1.png)<!-- -->

``` r
# Re-test after differencing
adf.test(ts_diff)
```

    ## 
    ##  Augmented Dickey-Fuller Test
    ## 
    ## data:  ts_diff
    ## Dickey-Fuller = -4.3878, Lag order = 4, p-value = 0.01
    ## alternative hypothesis: stationary

## ACF and PACF Plots

``` r
par(mfrow = c(1, 2))
acf(ts_diff, main = "ACF of Differenced Log Series", lag.max = 36)
pacf(ts_diff, main = "PACF of Differenced Log Series", lag.max = 36)
```

![](netflix_forecasting_files/figure-gfm/acf-pacf-1.png)<!-- -->

``` r
par(mfrow = c(1, 1))
```

# Train / Validation / Test Split

``` r
# Split: 80% train, 10% validation, 10% test
n <- length(ts_log)
train_end   <- floor(n * 0.80)
val_end     <- floor(n * 0.90)

ts_train <- window(ts_log, end = time(ts_log)[train_end])
ts_val   <- window(ts_log, start = time(ts_log)[train_end + 1],
                            end   = time(ts_log)[val_end])
ts_test  <- window(ts_log, start = time(ts_log)[val_end + 1])

cat("Train size:", length(ts_train), "\n")
```

    ## Train size: 96

``` r
cat("Validation size:", length(ts_val), "\n")
```

    ## Validation size: 12

``` r
cat("Test size:", length(ts_test), "\n")
```

    ## Test size: 12

# Model Implementation

## ARIMA Model

``` r
# Auto ARIMA selects best (p,d,q) automatically
arima_model <- auto.arima(ts_train, seasonal = FALSE,
                           stepwise = FALSE, approximation = FALSE,
                           trace = TRUE)
```

    ## 
    ##  ARIMA(0,1,0)                               : -181.6297
    ##  ARIMA(0,1,0)            with drift         : -187.4658
    ##  ARIMA(0,1,1)                               : -186.457
    ##  ARIMA(0,1,1)            with drift         : -189.4011
    ##  ARIMA(0,1,2)                               : -185.2912
    ##  ARIMA(0,1,2)            with drift         : -189.7677
    ##  ARIMA(0,1,3)                               : -183.4027
    ##  ARIMA(0,1,3)            with drift         : -187.5436
    ##  ARIMA(0,1,4)                               : -183.2198
    ##  ARIMA(0,1,4)            with drift         : -185.7291
    ##  ARIMA(0,1,5)                               : -180.9451
    ##  ARIMA(0,1,5)            with drift         : -184.2101
    ##  ARIMA(1,1,0)                               : -184.5955
    ##  ARIMA(1,1,0)            with drift         : -187.8224
    ##  ARIMA(1,1,1)                               : -185.2988
    ##  ARIMA(1,1,1)            with drift         : -189.0221
    ##  ARIMA(1,1,2)                               : -183.175
    ##  ARIMA(1,1,2)            with drift         : -187.5407
    ##  ARIMA(1,1,3)                               : -181.9997
    ##  ARIMA(1,1,3)            with drift         : -186.2682
    ##  ARIMA(1,1,4)                               : -180.9446
    ##  ARIMA(1,1,4)            with drift         : -184.5155
    ##  ARIMA(2,1,0)                               : -183.9749
    ##  ARIMA(2,1,0)            with drift         : -189.1264
    ##  ARIMA(2,1,1)                               : -183.2395
    ##  ARIMA(2,1,1)            with drift         : -187.8344
    ##  ARIMA(2,1,2)                               : Inf
    ##  ARIMA(2,1,2)            with drift         : -184.8866
    ##  ARIMA(2,1,3)                               : Inf
    ##  ARIMA(2,1,3)            with drift         : Inf
    ##  ARIMA(3,1,0)                               : -185.039
    ##  ARIMA(3,1,0)            with drift         : -188.1717
    ##  ARIMA(3,1,1)                               : -182.9301
    ##  ARIMA(3,1,1)            with drift         : -185.8947
    ##  ARIMA(3,1,2)                               : -180.9551
    ##  ARIMA(3,1,2)            with drift         : -184.0319
    ##  ARIMA(4,1,0)                               : -182.9883
    ##  ARIMA(4,1,0)            with drift         : -185.8994
    ##  ARIMA(4,1,1)                               : Inf
    ##  ARIMA(4,1,1)            with drift         : Inf
    ##  ARIMA(5,1,0)                               : -180.823
    ##  ARIMA(5,1,0)            with drift         : -184.2765
    ## 
    ## 
    ## 
    ##  Best model: ARIMA(0,1,2)            with drift

``` r
summary(arima_model)
```

    ## Series: ts_train 
    ## ARIMA(0,1,2) with drift 
    ## 
    ## Coefficients:
    ##          ma1      ma2   drift
    ##       0.2167  -0.1554  0.0260
    ## s.e.  0.1022   0.0958  0.0093
    ## 
    ## sigma^2 = 0.007496:  log likelihood = 99.11
    ## AIC=-190.21   AICc=-189.77   BIC=-180
    ## 
    ## Training set error measures:
    ##                         ME       RMSE        MAE         MPE     MAPE      MASE
    ## Training set -6.018374e-05 0.08475412 0.06772584 -0.00746619 1.351666 0.1928111
    ##                      ACF1
    ## Training set -0.003173365

### ARIMA Residual Diagnostics

``` r
checkresiduals(arima_model)
```

![](netflix_forecasting_files/figure-gfm/arima-diag-1.png)<!-- -->

    ## 
    ##  Ljung-Box test
    ## 
    ## data:  Residuals from ARIMA(0,1,2) with drift
    ## Q* = 9.3339, df = 17, p-value = 0.9292
    ## 
    ## Model df: 2.   Total lags used: 19

### ARIMA Forecast

``` r
h <- length(ts_test)
arima_fc <- forecast(arima_model, h = h)

autoplot(arima_fc) +
  autolayer(ts_test, series = "Actual", color = "red") +
  labs(title = "ARIMA Forecast vs Actual (Test Set)",
       x = "Year", y = "Log Price") +
  theme_minimal(base_size = 13)
```

![](netflix_forecasting_files/figure-gfm/arima-forecast-1.png)<!-- -->

## SARIMA Model

``` r
# Auto ARIMA with seasonal component enabled
sarima_model <- auto.arima(ts_train, seasonal = TRUE,
                            stepwise = FALSE, approximation = FALSE,
                            trace = TRUE)
```

    ## 
    ##  ARIMA(0,1,0)                               : -181.6297
    ##  ARIMA(0,1,0)            with drift         : -187.4658
    ##  ARIMA(0,1,0)(0,0,1)[12]                    : -180.5484
    ##  ARIMA(0,1,0)(0,0,1)[12] with drift         : -185.3352
    ##  ARIMA(0,1,0)(0,0,2)[12]                    : -179.0812
    ##  ARIMA(0,1,0)(0,0,2)[12] with drift         : -185.3493
    ##  ARIMA(0,1,0)(1,0,0)[12]                    : -180.3629
    ##  ARIMA(0,1,0)(1,0,0)[12] with drift         : -185.3343
    ##  ARIMA(0,1,0)(1,0,1)[12]                    : -178.8466
    ##  ARIMA(0,1,0)(1,0,1)[12] with drift         : Inf
    ##  ARIMA(0,1,0)(1,0,2)[12]                    : -176.9142
    ##  ARIMA(0,1,0)(1,0,2)[12] with drift         : -183.1249
    ##  ARIMA(0,1,0)(2,0,0)[12]                    : -179.1905
    ##  ARIMA(0,1,0)(2,0,0)[12] with drift         : -185.9747
    ##  ARIMA(0,1,0)(2,0,1)[12]                    : -177.0902
    ##  ARIMA(0,1,0)(2,0,1)[12] with drift         : -183.7522
    ##  ARIMA(0,1,0)(2,0,2)[12]                    : Inf
    ##  ARIMA(0,1,0)(2,0,2)[12] with drift         : Inf
    ##  ARIMA(0,1,1)                               : -186.457
    ##  ARIMA(0,1,1)            with drift         : -189.4011
    ##  ARIMA(0,1,1)(0,0,1)[12]                    : -185.0922
    ##  ARIMA(0,1,1)(0,0,1)[12] with drift         : -187.2789
    ##  ARIMA(0,1,1)(0,0,2)[12]                    : -183.6498
    ##  ARIMA(0,1,1)(0,0,2)[12] with drift         : -186.8917
    ##  ARIMA(0,1,1)(1,0,0)[12]                    : -184.9449
    ##  ARIMA(0,1,1)(1,0,0)[12] with drift         : -187.2617
    ##  ARIMA(0,1,1)(1,0,1)[12]                    : -183.1914
    ##  ARIMA(0,1,1)(1,0,1)[12] with drift         : -185.3906
    ##  ARIMA(0,1,1)(1,0,2)[12]                    : -181.4561
    ##  ARIMA(0,1,1)(1,0,2)[12] with drift         : -184.6635
    ##  ARIMA(0,1,1)(2,0,0)[12]                    : -183.9888
    ##  ARIMA(0,1,1)(2,0,0)[12] with drift         : -187.3819
    ##  ARIMA(0,1,1)(2,0,1)[12]                    : -181.7769
    ##  ARIMA(0,1,1)(2,0,1)[12] with drift         : -185.2303
    ##  ARIMA(0,1,1)(2,0,2)[12]                    : Inf
    ##  ARIMA(0,1,1)(2,0,2)[12] with drift         : Inf
    ##  ARIMA(0,1,2)                               : -185.2912
    ##  ARIMA(0,1,2)            with drift         : -189.7677
    ##  ARIMA(0,1,2)(0,0,1)[12]                    : -184.3387
    ##  ARIMA(0,1,2)(0,0,1)[12] with drift         : -187.6662
    ##  ARIMA(0,1,2)(0,0,2)[12]                    : -182.9896
    ##  ARIMA(0,1,2)(0,0,2)[12] with drift         : -188.1297
    ##  ARIMA(0,1,2)(1,0,0)[12]                    : -184.0778
    ##  ARIMA(0,1,2)(1,0,0)[12] with drift         : -187.6226
    ##  ARIMA(0,1,2)(1,0,1)[12]                    : -182.5198
    ##  ARIMA(0,1,2)(1,0,1)[12] with drift         : Inf
    ##  ARIMA(0,1,2)(1,0,2)[12]                    : -180.7462
    ##  ARIMA(0,1,2)(1,0,2)[12] with drift         : -185.8762
    ##  ARIMA(0,1,2)(2,0,0)[12]                    : -183.3549
    ##  ARIMA(0,1,2)(2,0,0)[12] with drift         : -188.5825
    ##  ARIMA(0,1,2)(2,0,1)[12]                    : -181.0849
    ##  ARIMA(0,1,2)(2,0,1)[12] with drift         : -186.4757
    ##  ARIMA(0,1,3)                               : -183.4027
    ##  ARIMA(0,1,3)            with drift         : -187.5436
    ##  ARIMA(0,1,3)(0,0,1)[12]                    : -182.5054
    ##  ARIMA(0,1,3)(0,0,1)[12] with drift         : -185.3859
    ##  ARIMA(0,1,3)(0,0,2)[12]                    : -181.5149
    ##  ARIMA(0,1,3)(0,0,2)[12] with drift         : -185.8731
    ##  ARIMA(0,1,3)(1,0,0)[12]                    : -182.168
    ##  ARIMA(0,1,3)(1,0,0)[12] with drift         : -185.3431
    ##  ARIMA(0,1,3)(1,0,1)[12]                    : -180.7531
    ##  ARIMA(0,1,3)(1,0,1)[12] with drift         : Inf
    ##  ARIMA(0,1,3)(2,0,0)[12]                    : -182.2214
    ##  ARIMA(0,1,3)(2,0,0)[12] with drift         : -186.4804
    ##  ARIMA(0,1,4)                               : -183.2198
    ##  ARIMA(0,1,4)            with drift         : -185.7291
    ##  ARIMA(0,1,4)(0,0,1)[12]                    : -182.124
    ##  ARIMA(0,1,4)(0,0,1)[12] with drift         : -183.609
    ##  ARIMA(0,1,4)(1,0,0)[12]                    : -181.7785
    ##  ARIMA(0,1,4)(1,0,0)[12] with drift         : -183.5325
    ##  ARIMA(0,1,5)                               : -180.9451
    ##  ARIMA(0,1,5)            with drift         : -184.2101
    ##  ARIMA(1,1,0)                               : -184.5955
    ##  ARIMA(1,1,0)            with drift         : -187.8224
    ##  ARIMA(1,1,0)(0,0,1)[12]                    : -183.0786
    ##  ARIMA(1,1,0)(0,0,1)[12] with drift         : -185.6634
    ##  ARIMA(1,1,0)(0,0,2)[12]                    : -181.6073
    ##  ARIMA(1,1,0)(0,0,2)[12] with drift         : -185.3108
    ##  ARIMA(1,1,0)(1,0,0)[12]                    : -182.9584
    ##  ARIMA(1,1,0)(1,0,0)[12] with drift         : -185.6568
    ##  ARIMA(1,1,0)(1,0,1)[12]                    : -181.179
    ##  ARIMA(1,1,0)(1,0,1)[12] with drift         : -183.7713
    ##  ARIMA(1,1,0)(1,0,2)[12]                    : -179.3852
    ##  ARIMA(1,1,0)(1,0,2)[12] with drift         : -183.0384
    ##  ARIMA(1,1,0)(2,0,0)[12]                    : -181.9161
    ##  ARIMA(1,1,0)(2,0,0)[12] with drift         : -185.8772
    ##  ARIMA(1,1,0)(2,0,1)[12]                    : -179.6864
    ##  ARIMA(1,1,0)(2,0,1)[12] with drift         : -183.6457
    ##  ARIMA(1,1,0)(2,0,2)[12]                    : Inf
    ##  ARIMA(1,1,0)(2,0,2)[12] with drift         : Inf
    ##  ARIMA(1,1,1)                               : -185.2988
    ##  ARIMA(1,1,1)            with drift         : -189.0221
    ##  ARIMA(1,1,1)(0,0,1)[12]                    : -184.3181
    ##  ARIMA(1,1,1)(0,0,1)[12] with drift         : -186.9434
    ##  ARIMA(1,1,1)(0,0,2)[12]                    : -183.0766
    ##  ARIMA(1,1,1)(0,0,2)[12] with drift         : -187.2264
    ##  ARIMA(1,1,1)(1,0,0)[12]                    : -184.0486
    ##  ARIMA(1,1,1)(1,0,0)[12] with drift         : -186.8919
    ##  ARIMA(1,1,1)(1,0,1)[12]                    : -182.5095
    ##  ARIMA(1,1,1)(1,0,1)[12] with drift         : -185.2495
    ##  ARIMA(1,1,1)(1,0,2)[12]                    : -180.8465
    ##  ARIMA(1,1,1)(1,0,2)[12] with drift         : -184.9958
    ##  ARIMA(1,1,1)(2,0,0)[12]                    : -183.5409
    ##  ARIMA(1,1,1)(2,0,0)[12] with drift         : -187.8772
    ##  ARIMA(1,1,1)(2,0,1)[12]                    : -181.2752
    ##  ARIMA(1,1,1)(2,0,1)[12] with drift         : -185.7581
    ##  ARIMA(1,1,2)                               : -183.175
    ##  ARIMA(1,1,2)            with drift         : -187.5407
    ##  ARIMA(1,1,2)(0,0,1)[12]                    : -182.2119
    ##  ARIMA(1,1,2)(0,0,1)[12] with drift         : -185.3859
    ##  ARIMA(1,1,2)(0,0,2)[12]                    : -180.9033
    ##  ARIMA(1,1,2)(0,0,2)[12] with drift         : -185.8314
    ##  ARIMA(1,1,2)(1,0,0)[12]                    : -181.9296
    ##  ARIMA(1,1,2)(1,0,0)[12] with drift         : Inf
    ##  ARIMA(1,1,2)(1,0,1)[12]                    : -180.3714
    ##  ARIMA(1,1,2)(1,0,1)[12] with drift         : Inf
    ##  ARIMA(1,1,2)(2,0,0)[12]                    : -181.337
    ##  ARIMA(1,1,2)(2,0,0)[12] with drift         : -186.3454
    ##  ARIMA(1,1,3)                               : -181.9997
    ##  ARIMA(1,1,3)            with drift         : -186.2682
    ##  ARIMA(1,1,3)(0,0,1)[12]                    : -181.0112
    ##  ARIMA(1,1,3)(0,0,1)[12] with drift         : -183.9731
    ##  ARIMA(1,1,3)(1,0,0)[12]                    : -180.1454
    ##  ARIMA(1,1,3)(1,0,0)[12] with drift         : -183.9606
    ##  ARIMA(1,1,4)                               : -180.9446
    ##  ARIMA(1,1,4)            with drift         : -184.5155
    ##  ARIMA(2,1,0)                               : -183.9749
    ##  ARIMA(2,1,0)            with drift         : -189.1264
    ##  ARIMA(2,1,0)(0,0,1)[12]                    : -182.7288
    ##  ARIMA(2,1,0)(0,0,1)[12] with drift         : -186.9295
    ##  ARIMA(2,1,0)(0,0,2)[12]                    : -181.022
    ##  ARIMA(2,1,0)(0,0,2)[12] with drift         : -186.7701
    ##  ARIMA(2,1,0)(1,0,0)[12]                    : -182.5767
    ##  ARIMA(2,1,0)(1,0,0)[12] with drift         : -186.9199
    ##  ARIMA(2,1,0)(1,0,1)[12]                    : -180.7742
    ##  ARIMA(2,1,0)(1,0,1)[12] with drift         : Inf
    ##  ARIMA(2,1,0)(1,0,2)[12]                    : -178.7463
    ##  ARIMA(2,1,0)(1,0,2)[12] with drift         : -184.4538
    ##  ARIMA(2,1,0)(2,0,0)[12]                    : -181.2019
    ##  ARIMA(2,1,0)(2,0,0)[12] with drift         : -187.0666
    ##  ARIMA(2,1,0)(2,0,1)[12]                    : -178.9216
    ##  ARIMA(2,1,0)(2,0,1)[12] with drift         : -184.8497
    ##  ARIMA(2,1,1)                               : -183.2395
    ##  ARIMA(2,1,1)            with drift         : -187.8344
    ##  ARIMA(2,1,1)(0,0,1)[12]                    : -182.3297
    ##  ARIMA(2,1,1)(0,0,1)[12] with drift         : -185.6887
    ##  ARIMA(2,1,1)(0,0,2)[12]                    : -181.013
    ##  ARIMA(2,1,1)(0,0,2)[12] with drift         : -186.243
    ##  ARIMA(2,1,1)(1,0,0)[12]                    : -182.0388
    ##  ARIMA(2,1,1)(1,0,0)[12] with drift         : -185.6425
    ##  ARIMA(2,1,1)(1,0,1)[12]                    : -180.5101
    ##  ARIMA(2,1,1)(1,0,1)[12] with drift         : Inf
    ##  ARIMA(2,1,1)(2,0,0)[12]                    : -181.4162
    ##  ARIMA(2,1,1)(2,0,0)[12] with drift         : -186.7129
    ##  ARIMA(2,1,2)                               : Inf
    ##  ARIMA(2,1,2)            with drift         : -184.8866
    ##  ARIMA(2,1,2)(0,0,1)[12]                    : Inf
    ##  ARIMA(2,1,2)(0,0,1)[12] with drift         : -183.1887
    ##  ARIMA(2,1,2)(1,0,0)[12]                    : Inf
    ##  ARIMA(2,1,2)(1,0,0)[12] with drift         : Inf
    ##  ARIMA(2,1,3)                               : Inf
    ##  ARIMA(2,1,3)            with drift         : Inf
    ##  ARIMA(3,1,0)                               : -185.039
    ##  ARIMA(3,1,0)            with drift         : -188.1717
    ##  ARIMA(3,1,0)(0,0,1)[12]                    : -184.1493
    ##  ARIMA(3,1,0)(0,0,1)[12] with drift         : -186.0905
    ##  ARIMA(3,1,0)(0,0,2)[12]                    : -183.6248
    ##  ARIMA(3,1,0)(0,0,2)[12] with drift         : -186.7539
    ##  ARIMA(3,1,0)(1,0,0)[12]                    : -183.7687
    ##  ARIMA(3,1,0)(1,0,0)[12] with drift         : -186.0193
    ##  ARIMA(3,1,0)(1,0,1)[12]                    : -182.5794
    ##  ARIMA(3,1,0)(1,0,1)[12] with drift         : -184.6657
    ##  ARIMA(3,1,0)(2,0,0)[12]                    : -184.4038
    ##  ARIMA(3,1,0)(2,0,0)[12] with drift         : -187.3281
    ##  ARIMA(3,1,1)                               : -182.9301
    ##  ARIMA(3,1,1)            with drift         : -185.8947
    ##  ARIMA(3,1,1)(0,0,1)[12]                    : -181.9153
    ##  ARIMA(3,1,1)(0,0,1)[12] with drift         : -183.7626
    ##  ARIMA(3,1,1)(1,0,0)[12]                    : -181.555
    ##  ARIMA(3,1,1)(1,0,0)[12] with drift         : -183.6905
    ##  ARIMA(3,1,2)                               : -180.9551
    ##  ARIMA(3,1,2)            with drift         : -184.0319
    ##  ARIMA(4,1,0)                               : -182.9883
    ##  ARIMA(4,1,0)            with drift         : -185.8994
    ##  ARIMA(4,1,0)(0,0,1)[12]                    : -181.932
    ##  ARIMA(4,1,0)(0,0,1)[12] with drift         : -183.7684
    ##  ARIMA(4,1,0)(1,0,0)[12]                    : -181.5834
    ##  ARIMA(4,1,0)(1,0,0)[12] with drift         : -183.6956
    ##  ARIMA(4,1,1)                               : Inf
    ##  ARIMA(4,1,1)            with drift         : Inf
    ##  ARIMA(5,1,0)                               : -180.823
    ##  ARIMA(5,1,0)            with drift         : -184.2765
    ## 
    ## 
    ## 
    ##  Best model: ARIMA(0,1,2)            with drift

``` r
summary(sarima_model)
```

    ## Series: ts_train 
    ## ARIMA(0,1,2) with drift 
    ## 
    ## Coefficients:
    ##          ma1      ma2   drift
    ##       0.2167  -0.1554  0.0260
    ## s.e.  0.1022   0.0958  0.0093
    ## 
    ## sigma^2 = 0.007496:  log likelihood = 99.11
    ## AIC=-190.21   AICc=-189.77   BIC=-180
    ## 
    ## Training set error measures:
    ##                         ME       RMSE        MAE         MPE     MAPE      MASE
    ## Training set -6.018374e-05 0.08475412 0.06772584 -0.00746619 1.351666 0.1928111
    ##                      ACF1
    ## Training set -0.003173365

### SARIMA Residual Diagnostics

``` r
checkresiduals(sarima_model)
```

![](netflix_forecasting_files/figure-gfm/sarima-diag-1.png)<!-- -->

    ## 
    ##  Ljung-Box test
    ## 
    ## data:  Residuals from ARIMA(0,1,2) with drift
    ## Q* = 9.3339, df = 17, p-value = 0.9292
    ## 
    ## Model df: 2.   Total lags used: 19

### SARIMA Forecast

``` r
sarima_fc <- forecast(sarima_model, h = h)

autoplot(sarima_fc) +
  autolayer(ts_test, series = "Actual", color = "red") +
  labs(title = "SARIMA Forecast vs Actual (Test Set)",
       x = "Year", y = "Log Price") +
  theme_minimal(base_size = 13)
```

![](netflix_forecasting_files/figure-gfm/sarima-forecast-1.png)<!-- -->
\## ETS Model (Exponential Smoothing)

``` r
ets_model <- ets(ts_train)
summary(ets_model)
```

    ## ETS(A,A,N) 
    ## 
    ## Call:
    ##  ets(y = ts_train) 
    ## 
    ##   Smoothing parameters:
    ##     alpha = 0.9999 
    ##     beta  = 1e-04 
    ## 
    ##   Initial states:
    ##     l = 4.0602 
    ##     b = 0.024 
    ## 
    ##   sigma:  0.091
    ## 
    ##        AIC       AICc        BIC 
    ## -16.074052 -15.407386  -3.252311 
    ## 
    ## Training set error measures:
    ##                        ME       RMSE        MAE          MPE     MAPE      MASE
    ## Training set 0.0004660261 0.08910174 0.06977963 -0.008939761 1.400775 0.1986581
    ##                  ACF1
    ## Training set 0.122567

### ETS Residual Diagnostics

``` r
checkresiduals(ets_model)
```

![](netflix_forecasting_files/figure-gfm/ets-diag-1.png)<!-- -->

    ## 
    ##  Ljung-Box test
    ## 
    ## data:  Residuals from ETS(A,A,N)
    ## Q* = 15.612, df = 19, p-value = 0.683
    ## 
    ## Model df: 0.   Total lags used: 19

### ETS Forecast

``` r
ets_fc <- forecast(ets_model, h = h)

autoplot(ets_fc) +
  autolayer(ts_test, series = "Actual", color = "red") +
  labs(title = "ETS Forecast vs Actual (Test Set)",
       x = "Year", y = "Log Price") +
  theme_minimal(base_size = 13)
```

![](netflix_forecasting_files/figure-gfm/ets-forecast-1.png)<!-- --> \#
Model Evaluation & Comparison

``` r
# Extract point forecasts
arima_pred  <- as.numeric(arima_fc$mean)
sarima_pred <- as.numeric(sarima_fc$mean)
ets_pred    <- as.numeric(ets_fc$mean)
actual      <- as.numeric(ts_test)

# Function to compute metrics
calc_metrics <- function(actual, predicted, model_name, aic_val, bic_val) {
  rmse_val <- sqrt(mean((actual - predicted)^2))
  mape_val <- mean(abs((actual - predicted) / actual)) * 100
  data.frame(Model = model_name,
             RMSE  = round(rmse_val, 4),
             MAPE  = round(mape_val, 4),
             AIC   = round(aic_val, 2),
             BIC   = round(bic_val, 2))
}

results <- rbind(
  calc_metrics(actual, arima_pred,  "ARIMA",  AIC(arima_model),  BIC(arima_model)),
  calc_metrics(actual, sarima_pred, "SARIMA", AIC(sarima_model), BIC(sarima_model)),
  calc_metrics(actual, ets_pred,    "ETS",    AIC(ets_model),    BIC(ets_model))
)

print(results)
```

    ##    Model   RMSE    MAPE     AIC     BIC
    ## 1  ARIMA 0.6153 10.2748 -190.21 -180.00
    ## 2 SARIMA 0.6153 10.2748 -190.21 -180.00
    ## 3    ETS 0.6138 10.2471  -16.07   -3.25

## Visual Comparison

``` r
# Convert test set to data frame for plotting
test_df <- data.frame(
  time   = time(ts_test),
  Actual = actual,
  ARIMA  = arima_pred,
  SARIMA = sarima_pred,
  ETS    = ets_pred
)

ggplot(test_df, aes(x = time)) +
  geom_line(aes(y = Actual, color = "Actual"),  linewidth = 1.1) +
  geom_line(aes(y = ARIMA,  color = "ARIMA"),   linewidth = 0.8, linetype = "dashed") +
  geom_line(aes(y = SARIMA, color = "SARIMA"),  linewidth = 0.8, linetype = "dotdash") +
  geom_line(aes(y = ETS,    color = "ETS"),     linewidth = 0.8, linetype = "dotted") +
  scale_color_manual(values = c("Actual" = "black", "ARIMA" = "#E50914",
                                 "SARIMA" = "#0080FF", "ETS" = "#00A550")) +
  labs(title = "Model Forecasts vs Actual Values (Test Set)",
       x = "Year", y = "Log Price", color = "Model") +
  theme_minimal(base_size = 13)
```

![](netflix_forecasting_files/figure-gfm/visual-comparison-1.png)<!-- -->

# References

- Hyndman, R.J., & Athanasopoulos, G. (2021). *Forecasting: Principles
  and Practice*, 3rd ed. OTexts.
- Netflix (NFLX) historical stock data, Kaggle.
- R Core Team (2024). *R: A language and environment for statistical
  computing*.
