# Natural Gas Price Forecasting: Univariate and Multivariate Models

University project, MSc in Computational Finance, University of Padua (March–May 2026).

Weekly one-step-ahead forecasting of US natural gas futures prices (`NG=F` / NGc1), moving from univariate time-series models to a multivariate VAR that adds European gas, heating oil and the US dollar.

## What it does

The script runs seven consecutive weekly forecasting rounds (20 March – 1 May 2026). Each week it re-estimates the models on data up to the previous week and produces a one-step-ahead price forecast with a 95% confidence interval:

| Forecast for | Forecast | Actual close | Error |
|---|---|---|---|
| 20 Mar 2026 | 3.156 | 3.095 | +1.97% |
| 27 Mar 2026 | 2.996 | 3.025 | −0.96% |
| 6 Apr 2026 | 2.801 | 2.811 | −0.36% |
| 10 Apr 2026 | 2.673 | 2.648 | +0.94% |
| 17 Apr 2026 | 2.644 | 2.674 | −1.12% |
| 24 Apr 2026 | 2.599 | 2.523 | +3.01% |
| 1 May 2026 | 2.737 | 2.789 | −1.86% |

Mean absolute error across the seven forecasts: **1.46%**. All seven forecasts are within about 3% of the realised close.

## Method

**Univariate (Weeks 1–5).** AR, MA and ARMA models on log returns of NGc1, selected on AIC/BIC and residual diagnostics (stationarity, autocorrelation, heteroskedasticity, normality). Conditional volatility is then modelled with ARCH/GARCH; the final specification is **ARMA(1,1)-GARCH(1,1) with Student-t errors**, chosen on information criteria. Model selection uses a 30-observation rolling backtest (RMSE).

**Multivariate (Weeks 6–7).** A 4-variable VAR on log returns of:

- US natural gas futures (NGc1)
- European natural gas futures, TTF (TFMBMc1)
- Heating oil futures (HOc1)
- US Dollar Index (DXY)

with Granger-causality tests, impulse response functions and forecast error variance decomposition. The VAR is refined with `MTS::refVAR` (10% threshold) and compared against the univariate ARMA model on the same 30-observation rolling backtest (RMSE); the refined VAR beats the univariate ARMA.

## Files

- `NaturalGas_Forecast.R` — the full analysis (1,446 lines), organised in weekly blocks. Weeks 1–5 are univariate and download NGc1 directly from Yahoo Finance; Weeks 6–7 are multivariate and read the Excel snapshots in `data/`.
- `EnergyDrink_Report.pdf` — the full written report (PDF). Note: the file still carries its original filename; its content is the natural-gas analysis described here.
- `data/` — Excel snapshots of the four series used by the multivariate section. Both snapshots are used: the 23 April 2026 files (`*_23042026.xlsx`) feed the Week 6 VAR, and the 1 May 2026 files (`*_01052026.xlsx`) feed the Week 7 VAR, which re-runs the same analysis on updated data.

## Requirements

R, with the following packages (all imported in the script):

`quantmod`, `tseries`, `forecast`, `fBasics`, `rugarch`, `FinTS`, `MTS`, `lmtest`, `readxl`, `xts`, `zoo`, `vars`

## How to run

1. Install the packages above in R.
2. Open `NaturalGas_Forecast.R` in RStudio (or run it with `Rscript`) from the repository root, so that `data/` resolves correctly.
3. The univariate weeks download NGc1 from Yahoo Finance and need an internet connection; the multivariate weeks read the Excel files in `data/`.

The script is written as a sequence of weekly blocks, each clearing the workspace (`rm(list = ls())`) and re-running the analysis on data up to that week. It produces diagnostic plots and prints model comparisons, backtest RMSEs, forecasts and confidence intervals to the console.
