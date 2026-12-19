# Trading Activity and Liquidity in Kalshi's Biotech Prediction Markets

**Author:** Noah Varghese (njv5322)  
**Data access date:** December 19, 2026  
**Research question:** Across Kalshi's biotech events in 2026, are events with more trading activity associated with narrower quoted bid-ask spreads?

## Repository files

- `Final_Project_Report.qmd`: Quarto report with the full analysis code embedded in its R chunks.
- `Final_Project_Report.pdf`: Rendered report.
- `Final_Project_Code.R`: Equivalent standalone R analysis, diagnostics, and plot functions.
- `data/kalshi_biotech_series.json`: Original series-list response.
- `data/kalshi_market_responses.json`: Raw contract-list response objects and their request URLs.
- `data/kalshi_daily_candlesticks.json.gz`: Raw daily-candle response objects and their request URLs, losslessly gzip-compressed to reduce repository size; the R code reads it directly.

## Reproduce the project

1. Install R (tested with R 4.5.0), [Quarto](https://quarto.org/docs/get-started/) (tested with 1.8.27), and a PDF-capable TeX distribution. With Quarto, you can use `quarto install tinytex` in a terminal.
2. Install the required R packages once:

   ```r
   install.packages(c("jsonlite", "knitr", "rmarkdown"))
   ```

3. Open a terminal in the folder containing `Final_Project_Report.qmd` and the `data/` directory. Run:

   ```bash
   Rscript Final_Project_Code.R
   quarto render Final_Project_Report.qmd --to pdf
   ```

The R script prints inspection, cleaning, regression and sensitivity results. When run with Rscript, it generates `Analysis_Figures.pdf`; when sourced in RStudio, it displays the three plots in the Plots pane. The Quarto file reproduces the complete report and has actual R code chunks, not static screenshots. All required inputs are included in the repo; no API credentials or new downloads are needed.

### Running in RStudio

Download/extract **all** project files together, not only the R script. Open `Final_Project_Code.R` inside the `Final_Project` folder and click **Source**. The script automatically locates the accompanying data folder even if RStudio starts in a different working directory. If you move the data elsewhere, set its location first using `Sys.setenv(KALSHI_DATA_DIR = "/actual/path/to/data")`. The script installs jsonlite from CRAN if it is missing. To render the report, follow the Quarto setup above.

## Data provenance

Publisher: KalshiEX LLC. Public API base: https://external-api.kalshi.com/trade-api/v2  
Data accessed December 19, 2026. The requested candlestick period is March 24 through December 18, 2026 (UTC). Raw endpoint responses include the original field values, including the separate live and historical field conventions.

| Dataset | Documentation | Unit of observation | Key fields |
|---|---|---|---|
| Biotech series list | https://docs.kalshi.com/api-reference/market/get-series-list | One series template | Series ticker (text); title; category; tags |
| Market contract metadata (live and archived) | https://docs.kalshi.com/api-reference/market/get-markets and https://docs.kalshi.com/api-reference/historical/get-historical-markets | One binary contract record | Market ticker, event ticker, series ticker (request context); open and close times (UTC); status and market type |
| Daily market candlesticks (live and archived) | https://docs.kalshi.com/api-reference/market/batch-get-market-candlesticks and https://docs.kalshi.com/api-reference/historical/get-historical-market-candlesticks | One 1,440-minute market period | Market ticker, period-end Unix timestamp (seconds UTC), closing YES bid and ask (US dollars per contract), volume (contracts, including fractions) |

The series response was downloaded from https://external-api.kalshi.com/trade-api/v2/series?tags=Biotech. The other raw files (including the gzip-compressed candlestick snapshot) are JSON arrays whose wrappers retain the actual full API URLs and unmodified parsed response objects, including empty results. A single test series was deliberately excluded from market queries. The data can be analyzed offline as a frozen snapshot; API responses obtained after the access date could change.

The report is a descriptive academic analysis, not a trading or clinical recommendation.
