# Financial Dashboard

Aryan Jain — Binghamton University Capstone

An interactive R dashboard for stock portfolio performance, risk analysis, and one-year forecasts using Historical Block Bootstrap, Monte Carlo, and Bayesian methods.

## Run

Install R, RStudio, and [Quarto](https://quarto.org/docs/get-started/). Open `finance_dashboard_final.qmd` in RStudio and set the working directory to this project folder. In the R console, run once:

```r
install.packages(c("quarto", "shiny", "ggplot2", "quantmod", "scales", "zoo"))
```

Then run:

```r
quarto::quarto_serve("finance_dashboard_final.qmd")
```

Enter `AAPL, JPM`, set both weights to 50%, and click **Analyze & Forecast**.

## Data

Historical prices are sourced from Yahoo Finance. Cached RDS files in `data/raw/` provide example stock data. The dashboard attempts to refresh older caches online and falls back to cached data if the download fails. Generated output folders are created automatically. Confirm data redistribution rights before publishing the cached files.
