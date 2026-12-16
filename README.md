# Colombian Power Market Forecasting

This study analyzes daily electricity demand in Colombia and treats spot-price volatility as a separate question. The retained materials link exploratory diagnostics with a time-series forecast for system demand.

## Data and evaluation

The source combines daily demand in GWh, spot prices in COP/kWh, temperature, reservoir levels, and solar generation. The demand forecasts use the last 30 observations as a chronological holdout.

## Method

The exploration examines stationarity, differencing, autocorrelation, and cross-correlation. The R study compares ARIMA and weekly SARIMA for demand. The R study also includes an exploratory SSA–SARIMA extension. GARCH and GJR-GARCH are explored on log returns of spot prices, where residual diagnostics motivate caution about the volatility specification.

## Historical results

Historical measurements and figures are withheld from this release.

## Interpretation

Time-ordered validation separates later observations from the estimation window. The archived Python notebook performs exploratory diagnostics. The R script covers univariate forecasting and spot-price volatility.

## Repository contents

- [Demand, price, and exogenous-series diagnostics](notebooks/market-eda.ipynb)
- [R analysis for demand forecasts and spot-price volatility](src/power-market-forecast.R)

## Technical environment and access

Python dependencies were identified from the archived code and documented in [requirements.txt](requirements.txt). Historical package versions and runtime compatibility were not verified. The R study loads astsa, forecast, Rssa, TSA, tseries, and zoo. Its volatility section calls functions from rugarch and FinTS without explicitly loading those packages in the archived script.

Input datasets are excluded. The experiments were not rerun during preparation. Reproduction would require access to the original inputs and environment.

Collaborative academic work by Daniela Martinez, Willross Hortua, Camilo Umaña, and Daniel Rodríguez. The archive includes methodology in Python and R. Data-provider attribution could not be confirmed for the compiled electricity and weather series. Historical series, numerical results, and figures are omitted.

