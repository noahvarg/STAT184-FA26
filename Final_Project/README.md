# Liquidity, Mean Reversion, and Execution Risk in Kalshi Biotech Markets

**Noah Varghese | njv5322** · December 19, 2026

Research question: Do liquidity and short-horizon price-reversal patterns in Kalshi biotech event contracts provide evidence that a fee-aware liquidity-provision or overreaction-fade strategy could work?

## Run in RStudio

1. Download the **whole** Final_Project folder, including `data/`. Do not download only the R file. Open `Final_Project_Code.R` in RStudio and click **Source**. The script locates its data relative to its saved file, the current RStudio editor or working directory; alternatively set `Sys.setenv(KALSHI_DATA_DIR="/actual/path/to/data")`. It installs missing packages from CRAN (internet needed once).
2. The packages are `dplyr`, `tidyr`, `purrr`, `httr2`, `jsonlite`, `data.table`, `ggplot2`, and `tibble`. The script prints inspection, joins, regression models, liquidity diagnostics, real replay metrics and deterministic execution tests; RStudio shows the plots. Analysis uses the included frozen data and makes **no API requests**.
3. Render the PDF with [Quarto](https://quarto.org/docs/get-started/) and a LaTeX installation (`quarto install tinytex` if needed). Install `knitr` and `rmarkdown` for rendering. Open `Final_Project_Report.qmd` and click **Render**, or run these from the folder:

   ```bash
   Rscript Final_Project_Code.R
   quarto render Final_Project_Report.qmd --to pdf
   ```

## Data provenance

All observations come from KalshiEX LLC's public [Trade API](https://docs.kalshi.com/), accessed December 19, 2026; base URL: https://external-api.kalshi.com/trade-api/v2. Each wrapper retains the request URL and underlying response (gzip is lossless).

| File | Source and row |
|---|---|
| data/kalshi_biotech_series.json | Biotech series list, current catalog; one series, ticker/title/tag |
| data/kalshi_market_responses.json | Live + archive market metadata; one binary contract, ticker/event/open/close/status |
| data/kalshi_daily_candlesticks.json.gz | Live + archive daily candles; one ticker-period, USD YES bid/ask, count volume; Mar 24–Dec 18 2026 |
| data/kalshi_public_trades.json.gz | Live + archive trades for 12 retrospective volume-selected events, one executed trade with time, price, count, aggressor; valid prints Mar 25–Dec 18 2026 |
| data/kalshi_orderbook_snapshots.json.gz | Three top-3 REST snapshots per eight active tickers, Dec 19 15:12:08–15:12:43 UTC; receipt times |
| data/trade_sample.json | Exact selected tickers and selection rule, not an independent dataset |
| data/catalyst_calendar_template.csv | **Empty input schema**, not research data. Fill only with contemporaneously verified public schedules. |

The sources, observation units, exclusions and counts are explained in the report. The book and trade collection were independently fetched: the tiny snapshot window has no matched intervening trades, and the frozen research period does not contain a verified point-in-time catalyst calendar. **No genuine strategy fills are asserted.** A deterministic, clearly synthetic fixture tests execution logic; it is not used in statistical inference.

## Reusable modules

```r
options(kalshi.functions_only = TRUE)
source("Final_Project_Code.R")
# Read-only public API; these require network access.
markets <- fetch_kalshi_markets(series_tickers = "KXANITOCABTAGENE")
book <- fetch_orderbook("KXANITOCABTAGENE-27-Y")
tape <- fetch_trades("KXANITOCABTAGENE-27-Y",
                    as.numeric(Sys.time() - 3600), as.numeric(Sys.time()))
# For an ongoing research-only book recording:
# collect_orderbooks(markets$ticker[markets$status == "active"],
#                    repetitions = 60, interval_seconds = 30)
```

Use saved snapshots and trade tape, joined by ticker to event ticker, and a vetted catalyst calendar with event_ticker, known_at, coverage_until, catalyst_time (UTC ISO strings), source_url. A missing catalyst_time means an explicitly reviewed no-catalyst period only when coverage_until extends beyond the next 48 hours. Unverified or missing events are blocked. Save multiple rows sharing the review timestamp for multiple scheduled catalysts. No actual event date may be retrospectively treated as a known schedule.

```r
# books must have parsed schema from parse_orderbook() / fetch_orderbook(),
# plus event_ticker; tape follows trade_row() schema.
# calendar <- read_catalyst_calendar("data/catalyst_calendar.csv")
# replay <- run_replay(books, tape, calendar, strategy="maker",
#                      bankroll=10000, event_cap=.02, total_cap=.10)
# print(replay$metrics); print(replay$plot)
```

`run_replay(..., strategy="fade")` isolates the fade strategy. With both, fade has priority when both rules fire. The engine simulates OCO cancellation with no latency, assumes strict trade-through plus known aggressor direction as necessary but not sufficient evidence of a fill, limits fill quantity to 25% of a print, and marks open risk conservatively at observed bid less fees/slippage (zero if stale). Taker exits use full displayed top-level depth; there is no assumed hidden liquidity. Optional `settlements` tibble columns ticker, time (known settlement timestamp UTC), result ("yes"/"no") trigger zero-or-one payouts. No settlement is imputed. Optional `fee_schedule` tibble columns ticker, taker_mult, maker_mult apply verified per-ticker multipliers; default normal maker = 0 and taker multiplier = 1. Default whole-cent fees per fill are conservative; set rounding=.0001 for July 2026 centicent position-cost convention, check official [fees](https://kalshi.com/fee-schedule). Gross PnL is execution-price PnL before fees (slippage already reflected); drag is total fees / positive gross closed PnL, otherwise N/A. Sharpe is annualized from daily marked returns, not individual fill returns. No orders are transmitted.

Further work: collect much longer contemporaneous books/trades and public catalyst definitions, validate out-of-sample by event and time, model latency and queue priority, verify fee rules and tick size, and stress test adverse selection. Research only.
