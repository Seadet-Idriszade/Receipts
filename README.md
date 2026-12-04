# Retail Sales Analytics Dashboard

An R Shiny dashboard for exploring retail transaction data (about 10 million rows): sales trends, categories, stores, regions, anomalies and forecasts.

**Live app:** https://seadetidriszade.shinyapps.io/satis-analitikasi/

## Overview

The project has two parts:

1. **Pipeline (`build.R`)** cleans the raw data, runs the heavier calculations (anomaly detection, clustering, forecasting, hypothesis tests) and saves the results to `output/app_data.rds`.
2. **Dashboard (`app.R`)** reads that file and displays the results. It starts in a few seconds because nothing heavy is recalculated.

The pre-built `output/app_data.rds` is included in the repository, so the dashboard can be run without rebuilding anything.

## Features

| Area | Method |
|---|---|
| Daily anomalies | Robust Mahalanobis distance (MCD) |
| Store anomalies | Isolation Forest |
| Store segmentation | k-means, number of clusters chosen by silhouette score |
| Amount patterns | First-digit distribution compared across stores (chi-square, FDR-adjusted) |
| Price outliers | Robust z-score within each product |
| Forecasting | 11 candidate models compared with rolling-origin backtesting, scored by MASE |
| Hypothesis tests | Automated tests with Benjamini-Hochberg FDR correction and Cliff's delta effect size |

## Getting started

### Requirements

- R 4.x
- RStudio (optional)

Install the required packages once:

```r
install.packages(c("shiny", "bslib", "plotly", "DT", "data.table",
                   "forecast", "mgcv", "MASS", "leaflet"))
```

### Run the dashboard

Clone the repository, open the project folder in R and run:

```r
shiny::runApp()
```

### Rebuild the results (optional)

This step needs the raw data file `fp_final.csv.gz` (about 310 MB), which is **not** included in the repository because of GitHub's file size limit. Place it in the project root and run:

```bash
Rscript build.R
```

The build takes roughly 15-25 minutes and overwrites `output/app_data.rds`.

## Project structure

```
.
├── app.R                   Shiny app (UI and server)
├── build.R                 Pipeline entry point
├── R/
│   ├── 00_config.R         Constants, palette, formatting helpers
│   ├── 01_prepare.R        Raw data to cleaned analytical tables
│   ├── 02_anomaly.R        Anomaly detection
│   ├── 03_forecast.R       Forecasting and backtesting
│   ├── 04_insights.R       Hypothesis tests and findings
│   ├── ui_helpers.R        Chart and card components
│   └── _disable_autoload.R Stops Shiny from auto-sourcing the R/ folder
├── www/styles.css          Dashboard styling
├── output/
│   └── app_data.rds        Pre-computed results used by the app
├── TEHLIL.md               Full written analysis
└── fp_final.csv.gz         Raw data (not in the repository)
```

## Methodology notes

- **Forecasting.** Some days in the data are unreliable, so the series has gaps. ARIMA and ETS need an evenly spaced complete series, so regression-based models (log-linear, GAM) are included alongside them, and the best one is chosen by backtesting.
- **Error metric.** MASE is used instead of MAPE. MAPE becomes unstable for small values, while MASE is scale-free and a value below 1 means the model beats a seasonal naive forecast.
- **Significance.** With 10 million rows almost any difference gives p < 0.05, so each test is also filtered by effect size, and all p-values are FDR-adjusted.
- **Digit analysis.** Retail prices are set deliberately (for example 2.99), so the theoretical Benford distribution does not apply. Each store is compared with the overall profile of all stores instead.

## Data limitations

- The period covered is short, so monthly or yearly seasonality cannot be analysed.
- About 94% of the profit column is empty.
- Most revenue is assigned to the region "Digər" (other).
- `rec_id` is unique for every row, so receipt or basket analysis is not possible.
- Some "stores" are aggregate labels (such as `MAGAZA` and `APTEK`) rather than single locations.
- All tests show association, not causation.

## Further reading

`TEHLIL.md` contains the full analysis and findings (in Azerbaijani).
