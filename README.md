# Colombian Power Market Forecasting

This study analyzes daily electricity demand in Colombia and treats spot-price volatility as a separate question. The retained materials link exploratory diagnostics with a time-series forecast for system demand.

## Data and Evaluation

The source combines daily demand in GWh, spot prices in COP/kWh, temperature, reservoir levels, and solar generation. The demand forecasts use the last 30 observations as a chronological holdout.

## Method

The exploration examines stationarity, differencing, autocorrelation, and cross-correlation. The R study compares ARIMA and weekly SARIMA for demand. The R study also includes an exploratory SSA–SARIMA extension. GARCH and GJR-GARCH are explored on log returns of spot prices, where residual diagnostics motivate caution about the volatility specification.

## Interpretation

Weekly seasonality is relevant to demand planning. Volatility modeling addresses a separate question about the dispersion of price returns. Evidence for a demand forecasting specification cannot establish that its volatility assumptions are appropriate for spot prices.

## Repository Structure

- [Demand, price, and exogenous-series diagnostics](notebooks/market-eda.ipynb)
- [R analysis for demand forecasts and spot-price volatility](src/power-market-forecast.R)

## Reproducibility and Data Availability

Python dependencies were identified from the archived code and documented in [requirements.txt](requirements.txt). Historical package versions and runtime compatibility were not verified. The R study loads astsa, forecast, Rssa, TSA, tseries, and zoo. Its volatility section calls functions from rugarch and FinTS without explicitly loading those packages in the archived script.

Input datasets are excluded. The experiments were not rerun during preparation. Reproduction would require access to the original inputs and environment.

## Attribution

Collaborative academic work by Daniela Martinez, Willross Hortua, Camilo Umaña, and Daniel Rodríguez. The archive includes methodology in Python and R. Data-provider attribution could not be confirmed for the compiled electricity and weather series. Historical series, numerical results, and figures are omitted.
