# Final Project: Liquidity in Kalshi's biotech prediction markets
# Noah Varghese | njv5322
# Run with Rscript Final_Project_Code.R, or open and source in RStudio.
# Required package: jsonlite. Quarto's report also uses knitr.
# All inputs are the saved public API responses in data/.

# ---- import ----
# Install the one analysis package if it is not already available.
if (!requireNamespace("jsonlite", quietly = TRUE)) {
  install.packages("jsonlite", repos = "https://cloud.r-project.org")
}
library(jsonlite)

# Find the data folder even if RStudio starts in another working directory.
# This supports Rscript, source(), Quarto, and a project opened in RStudio.
script_dirs <- character()
for (frame in sys.frames()) {
  if (is.character(frame$ofile) && length(frame$ofile) == 1 &&
      file.exists(frame$ofile)) {
    script_dirs <- c(script_dirs, dirname(normalizePath(frame$ofile)))
  }
}
file_arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
if (length(file_arg) && file.exists(sub("^--file=", "", file_arg[1]))) {
  script_dirs <- c(script_dirs, dirname(normalizePath(
    sub("^--file=", "", file_arg[1]))))
}
if (interactive() && requireNamespace("rstudioapi", quietly = TRUE) &&
    rstudioapi::isAvailable()) {
  editor_path <- tryCatch(rstudioapi::getSourceEditorContext()$path,
                          error = function(e) "")
  if (length(editor_path) == 1 && nzchar(editor_path) && file.exists(editor_path)) {
    script_dirs <- c(script_dirs, dirname(normalizePath(editor_path)))
  }
}
roots <- unique(c(rev(script_dirs), getwd()))
data_candidates <- unique(c(Sys.getenv("KALSHI_DATA_DIR", unset = ""),
                            file.path(roots, "data"),
                            file.path(roots, "Final_Project", "data")))
has_data <- function(d) {
  nzchar(d) &&
    all(file.exists(file.path(d, c("kalshi_biotech_series.json",
                                   "kalshi_market_responses.json")))) &&
    any(file.exists(file.path(d, c("kalshi_daily_candlesticks.json.gz",
                                   "kalshi_daily_candlesticks.json"))))
}
matches <- data_candidates[vapply(data_candidates, has_data, logical(1))]
if (length(matches) == 0) {
  stop(paste0("Project data files not found. Download and extract the full ",
              "Final_Project folder, including its data directory. ",
              "Then source Final_Project_Code.R from that folder, or set ",
              "Sys.setenv(KALSHI_DATA_DIR = \"/path/to/data\")."),
       call. = FALSE)
}
data_dir <- normalizePath(matches[1])
candles_path <- file.path(data_dir, "kalshi_daily_candlesticks.json.gz")
if (!file.exists(candles_path)) {
  candles_path <- file.path(data_dir, "kalshi_daily_candlesticks.json")
}

# API responses contain nested lists. Use helpers to handle nulls and
# the different field names in the live and historical candle endpoints.
get_field <- function(x, key, alternative = NULL) {
  value <- x[[key]]
  if (is.null(value) && !is.null(alternative)) value <- x[[alternative]]
  if (is.null(value) || length(value) == 0) return(NA)
  value
}
as_num <- function(x) as.numeric(x)
as_chr <- function(x) as.character(x)
parse_time <- function(x) {
  as.POSIXct(x, format = "%Y-%m-%dT%H:%M:%OS", tz = "UTC")
}
row_bind <- function(rows) do.call(rbind, rows)

series_raw <- fromJSON(file.path(data_dir, "kalshi_biotech_series.json"),
                       simplifyVector = FALSE)$series
markets_raw <- fromJSON(file.path(data_dir, "kalshi_market_responses.json"),
                        simplifyVector = FALSE)
candles_raw <- fromJSON(if (endsWith(candles_path, ".gz")) gzfile(candles_path) else candles_path,
                        simplifyVector = FALSE)

series <- row_bind(lapply(series_raw, function(s) {
  data.frame(series_ticker = s$ticker,
             series_title = s$title,
             category = s$category,
             biotech_tag = "Biotech" %in% unlist(s$tags))
}))

market_rows <- list()
for (query in markets_raw) {
  for (page in query$pages) {
    for (m in page$response$markets) {
      market_rows[[length(market_rows) + 1]] <- data.frame(
        ticker = m$ticker,
        event_ticker = m$event_ticker,
        series_ticker = query$series_ticker,
        market_title = m$title,
        market_type = m$market_type,
        status = m$status,
        open_time = parse_time(m$open_time),
        close_time = parse_time(m$close_time),
        source_endpoint = query$endpoint
      )
    }
  }
}
markets <- row_bind(market_rows)

candle_rows <- list()
for (query in candles_raw) {
  if (is.null(query$response)) stop("Missing candlestick API response")
  # Batch live response lists multiple markets; each archived response
  # contains one ticker. Normalize the two response formats.
  market_list <- query$response$markets
  if (is.null(market_list)) {
    market_list <- list(list(market_ticker = query$response$ticker,
                             candlesticks = query$response$candlesticks))
  }
  for (market in market_list) {
    for (candle in market$candlesticks) {
      candle_rows[[length(candle_rows) + 1]] <- data.frame(
        ticker = market$market_ticker,
        end_ts = as_num(candle$end_period_ts),
        volume = as_num(get_field(candle, "volume_fp", "volume")),
        bid = as_num(get_field(candle$yes_bid, "close_dollars", "close")),
        ask = as_num(get_field(candle$yes_ask, "close_dollars", "close"))
      )
    }
  }
}
candles <- row_bind(candle_rows)
candles$period_end <- as.POSIXct(candles$end_ts, origin = "1970-01-01",
                               tz = "UTC")

# Inspect dimensions, variable types, missing values, keys and categories.
print(dim(series))
print(dim(markets))
print(dim(candles))
str(series)
str(markets)
str(candles)
print(colSums(is.na(series)))
print(colSums(is.na(markets)))
print(colSums(is.na(candles)))
print(table(series$category, useNA = "ifany"))
print(table(markets$market_type, markets$status, useNA = "ifany"))
print(summary(candles[c("volume", "bid", "ask")]))

# ---- clean ----
# Remove the test series if present. Two series have no returned contracts.
stopifnot(!anyDuplicated(series$series_ticker))
eligible_series <- subset(series, biotech_tag &
                            toupper(trimws(series_title)) != "TEST")
stopifnot(nrow(eligible_series) == length(unique(
  vapply(markets_raw, function(x) x$series_ticker, character(1)))))
stopifnot(all(markets$series_ticker %in% eligible_series$series_ticker))

# One market may be present on both the live and archive endpoints.
# Verify duplicate key fields agree, then prefer the archive copy.
duplicate_market_count <- sum(duplicated(markets$ticker))
duplicate_market_rows <- markets[duplicated(markets$ticker) |
                                   duplicated(markets$ticker, fromLast = TRUE), ]
if (nrow(duplicate_market_rows) > 0) {
  for (ticker in unique(duplicate_market_rows$ticker)) {
    d <- duplicate_market_rows[duplicate_market_rows$ticker == ticker, ]
    stopifnot(length(unique(d$event_ticker)) == 1,
              length(unique(d$series_ticker)) == 1,
              length(unique(d$open_time)) == 1,
              length(unique(d$close_time)) == 1,
              length(unique(d$market_type)) == 1,
              length(unique(d$status)) == 1)
  }
}
markets_clean <- markets[order(markets$source_endpoint), ]
markets_clean <- markets_clean[!duplicated(markets_clean$ticker), ]
stopifnot(all(markets_clean$market_type == "binary"),
          all(markets_clean$status %in% c("active", "finalized")),
          all(markets_clean$close_time > markets_clean$open_time))

# Join market metadata to series metadata on series ticker (many-to-one).
market_series <- merge(markets_clean, eligible_series,
                       by = "series_ticker", all.x = TRUE)
stopifnot(nrow(market_series) == nrow(markets_clean),
          !anyNA(market_series$series_title))

# Join daily candle observations to contracts on unique market ticker.
# A candle is one contract-period; each contract can have many candles.
duplicate_candle_count <- sum(duplicated(candles[c("ticker", "end_ts")]))
stopifnot(duplicate_candle_count == 0)
joined <- merge(candles, market_series, by = "ticker", all.x = TRUE)
stopifnot(nrow(joined) == nrow(candles), !anyNA(joined$event_ticker))

# Limit to the requested observation window and exclude partial open/close
# days: require at least 24 hours since opening and quote before close.
start <- as.POSIXct("2026-03-24 00:00:00", tz = "UTC")
end <- as.POSIXct("2026-12-19 00:00:00", tz = "UTC")
in_window <- joined$period_end >= start & joined$period_end < end
full_day <- joined$period_end >= joined$open_time + 86400 &
            joined$period_end < joined$close_time
active <- joined[in_window & full_day, ]

# Inspect missing values and impossible measurements, then require strict
# interior bid and ask quotes. A boundary (0 or 1 dollar) may represent an
# absent side of the book; do not treat it as a measured two-sided spread.
missing_measurements <- sum(!complete.cases(active[c("bid", "ask", "volume")]))
impossible <- with(active, !is.finite(bid) | !is.finite(ask) |
                      !is.finite(volume) | volume < 0 |
                      bid < 0 | ask > 1 | ask < bid)
impossible_count <- sum(impossible, na.rm = TRUE)
boundary <- with(active, bid <= 0 | ask >= 1)
boundary_count <- sum(boundary & !impossible, na.rm = TRUE)
keep <- complete.cases(active[c("bid", "ask", "volume")]) &
        !impossible & !boundary
valid <- active[keep, ]
valid$spread_cents <- round(100 * (valid$ask - valid$bid), 4)
zero_volume_days <- sum(valid$volume == 0)
stopifnot(nrow(valid) > 0, all(valid$spread_cents >= 0))

# Aggregate by event so related contracts do not count as independent
# observations. Each event is weighted equally in the regression.
event_stats <- row_bind(lapply(split(valid, valid$event_ticker), function(d) {
  data.frame(
    event_ticker = d$event_ticker[1],
    series_title = d$series_title[1],
    contracts = length(unique(d$ticker)),
    contract_days = nrow(d),
    avg_volume = mean(d$volume),
    median_spread = median(d$spread_cents)
  )
}))
rownames(event_stats) <- NULL
event_stats$log_volume <- log2(1 + event_stats$avg_volume)
stopifnot(!anyDuplicated(event_stats$event_ticker),
          sum(event_stats$contract_days) == nrow(valid))

record_counts <- data.frame(
  Stage = c("Series returned", "Biotech series queried (excluding test)",
            "Market records returned", "Unique binary contracts",
            "Daily candlesticks returned", "Joined candle observations",
            "Within window, after 24h and before market close",
            "Valid two-sided quote days", "Events in final model"),
  Records = c(nrow(series), nrow(eligible_series), nrow(markets),
              nrow(markets_clean), nrow(candles), nrow(joined), nrow(active),
              nrow(valid), nrow(event_stats))
)
print(record_counts)
print(summary(event_stats[c("contracts", "contract_days",
                            "avg_volume", "median_spread")]))

# ---- model ----
# Outcome: event median closing bid-ask spread (US cents).
# Predictor: log2(1 + mean contract volume per usable contract-day).
# The log transformation reduces the skew of trading activity.
model <- lm(median_spread ~ log_volume, data = event_stats)
model_summary <- summary(model)
slope <- unname(coef(model)["log_volume"])
slope_ci <- confint(model)["log_volume", ]
p_value <- model_summary$coefficients["log_volume", "Pr(>|t|)"]
r_squared <- model_summary$r.squared
spearman <- cor(event_stats$avg_volume, event_stats$median_spread,
                method = "spearman")

# Sensitivity: find the most influential event using Cook's distance.
# Keep it in the main regression; report what happens if it is left out.
cooks <- cooks.distance(model)
influential <- which.max(cooks)
sensitivity_model <- lm(median_spread ~ log_volume,
                        data = event_stats[-influential, ])
sensitivity_slope <- unname(coef(sensitivity_model)["log_volume"])
sensitivity_ci <- confint(sensitivity_model)["log_volume", ]

print(model_summary)
print(confint(model))
print(spearman)
print(event_stats[influential, ])
print(summary(sensitivity_model))
print(sensitivity_ci)

# ---- plotting ----
# Base R plotting functions: same figures in the report and standalone code.
blue <- "#1F6681"
ink <- "#153B4A"
gray <- "#64748B"
highlight <- "#B85C38"

plot_distributions <- function() {
  old <- par(mfrow = c(1, 2), mar = c(4.2, 4.0, 2.3, 0.8),
             mgp = c(2.45, 0.68, 0), las = 1)
  on.exit(par(old))
  hist(event_stats$avg_volume, breaks = 9, col = blue, border = "white",
       main = "Trading activity", xlab = "Mean volume per contract-day",
       ylab = "Number of events", cex.main = 1.05)
  hist(event_stats$median_spread, breaks = seq(0, 15, by = 1),
       col = blue, border = "white", main = "Quoted spread",
       xlab = "Median spread (US cents)", ylab = "Number of events",
       cex.main = 1.05)
}
plot_relationship <- function() {
  old <- par(mar = c(4.5, 4.4, 1.2, 1), mgp = c(2.6, 0.7, 0), las = 1)
  on.exit(par(old))
  plot(median_spread ~ log_volume, data = event_stats,
       xlab = "log2(1 + mean contract-day volume)", ylab = "Median spread (US cents)",
       pch = 19, cex = 1.05, col = adjustcolor(blue, alpha.f = 0.83),
       ylim = c(0, max(event_stats$median_spread) + 1.5))
  grid(col = "#DCE3E6")
  x <- seq(min(event_stats$log_volume), max(event_stats$log_volume), length.out = 100)
  pred <- predict(model, newdata = data.frame(log_volume = x), interval = "confidence")
  polygon(c(x, rev(x)), c(pred[, "lwr"], rev(pred[, "upr"])),
          col = adjustcolor(blue, alpha.f = 0.16), border = NA)
  lines(x, pred[, "fit"], col = ink, lwd = 2)
  points(event_stats$log_volume, event_stats$median_spread,
         pch = 19, col = blue, cex = 0.90)
  points(event_stats$log_volume[influential], event_stats$median_spread[influential],
         col = highlight, pch = 19, cex = 1.2)
  legend("bottomleft", c("OLS fit", "95% confidence band", "Most influential event"),
         col = c(ink, adjustcolor(blue, alpha.f = 0.25), highlight),
         lty = c(1, NA, NA), pch = c(NA, 15, 19),
         lwd = c(2, NA, NA), bty = "n", cex = 0.75)
}
plot_diagnostics <- function() {
  old <- par(mfrow = c(1, 2), mar = c(4.2, 4.1, 2.2, 0.9),
             mgp = c(2.5, 0.65, 0), las = 1)
  on.exit(par(old))
  plot(fitted(model), residuals(model),
       xlab = "Fitted spread (cents)", ylab = "Residual (cents)",
       main = "Residuals vs. fitted", pch = 19, col = blue, cex.main = 1)
  abline(h = 0, lty = 2, col = gray)
  points(fitted(model)[influential], residuals(model)[influential],
         pch = 19, col = highlight)
  qqnorm(rstandard(model), pch = 19, col = blue,
         main = "Normal Q-Q", xlab = "Theoretical quantiles",
         ylab = "Standardized residuals", cex.main = 1)
  qqline(rstandard(model), col = gray, lty = 2)
}

# When this script runs directly, write the three plots to a single file.
# Quarto calls the same functions in separate figures.
if (interactive()) {
  plot_distributions()
  plot_relationship()
  plot_diagnostics()
} else if (sys.nframe() == 0) {
  pdf("Analysis_Figures.pdf", width = 8, height = 4.4)
  plot_distributions()
  plot_relationship()
  plot_diagnostics()
  dev.off()
}
