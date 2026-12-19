# Kalshi biotech microstructure | Noah Varghese (njv5322)
# Assumptions: $0-$1 binary payouts; UTC seconds; fixed-point prices and sizes.
# Orderbook NO bids imply YES asks; snapshots are receive-time observations.
# Trades have YES price, contracts, aggressor side and a unique trade ID.
# Catalyst calendar is point-in-time, with explicit verified coverage.
# This script is read-only/paper research; it never sends orders.

packages <- c("dplyr", "tidyr", "purrr", "httr2", "jsonlite", "data.table",
              "ggplot2", "tibble")
missing_packages <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_packages)) {
  install.packages(missing_packages, repos = "https://cloud.r-project.org")
}
stopifnot(all(vapply(packages, requireNamespace, logical(1), quietly = TRUE)))
suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(purrr); library(ggplot2)
})
# Avoid attaching data.table (it masks some dplyr verbs).
field <- function(x, key, alternate = NULL, default = NA) {
  z <- x[[key]]
  if (is.null(z) && !is.null(alternate)) z <- x[[alternate]]
  if (is.null(z) || length(z) == 0) default else z
}
num <- function(x) suppressWarnings(as.numeric(x))
chr <- function(x) as.character(x)
utc <- function(x) as.POSIXct(x, format = "%Y-%m-%dT%H:%M:%OS", tz = "UTC")
epoch <- function(x) as.POSIXct(x, origin = "1970-01-01", tz = "UTC")
read_json <- function(path) {
  if (!file.exists(path)) stop("Missing input: ", path, call. = FALSE)
  con <- if (endsWith(path, ".gz")) gzfile(path, "rb") else file(path, "rb")
  on.exit(close(con))
  jsonlite::fromJSON(con, simplifyVector = FALSE)
}
find_project <- function() {
  dirs <- c(Sys.getenv("KALSHI_DATA_DIR"), getwd(), file.path(getwd(), "Final_Project"))
  for (f in sys.frames()) {
    if (is.character(f$ofile) && length(f$ofile) == 1L && file.exists(f$ofile))
      dirs <- c(dirname(normalizePath(f$ofile)), dirs)
  }
  arg <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
  if (length(arg) && file.exists(arg[1])) dirs <- c(dirname(normalizePath(arg[1])), dirs)
  if (interactive() && requireNamespace("rstudioapi", quietly = TRUE) &&
      rstudioapi::isAvailable()) {
    p <- tryCatch(rstudioapi::getSourceEditorContext()$path, error = function(e) "")
    if (length(p) && nzchar(p) && file.exists(p)) dirs <- c(dirname(p), dirs)
  }
  dirs <- unique(c(dirs, file.path(dirs[nzchar(dirs)], "data")))
  hits <- dirs[nzchar(dirs) & file.exists(file.path(dirs, "kalshi_biotech_series.json"))]
  if (!length(hits)) stop("Download the entire Final_Project folder, including data/. ",
    "Alternatively set Sys.setenv(KALSHI_DATA_DIR='/path/to/data').", call. = FALSE)
  normalizePath(hits[1])
}

# 1. PUBLIC REST INGESTION ---------------------------------------------------
api_base <- "https://external-api.kalshi.com/trade-api/v2"
kalshi_get <- function(path, query = list(), base = api_base) {
  req <- httr2::request(paste0(base, path)) |>
    httr2::req_timeout(30) |>
    httr2::req_retry(max_tries = 3)
  ca <- Sys.getenv("CURL_CA_BUNDLE",unset=Sys.getenv("REQUESTS_CA_BUNDLE"))
  if(nzchar(ca)&&file.exists(ca)) req <- httr2::req_options(req,cainfo=ca)
  if (length(query)) req <- do.call(httr2::req_url_query, c(list(req), query))
  res <- httr2::req_perform(req)
  jsonlite::fromJSON(httr2::resp_body_string(res), simplifyVector = FALSE)
}
paginate <- function(path, key, query = list(), max_pages = 100L) {
  cursor <- ""; rows <- list()
  for (i in seq_len(max_pages)) {
    q <- c(query, list(limit = 1000))
    if (nzchar(cursor)) q$cursor <- cursor
    x <- kalshi_get(path, q)
    rows <- c(rows, x[[key]])
    next_cursor <- field(x, "cursor", default = "")
    if (!nzchar(next_cursor)) return(rows)
    if (identical(next_cursor, cursor)) stop("Repeated API cursor: ", path)
    cursor <- next_cursor
  }
  stop("Pagination limit exceeded: ", path, "; narrow the query.")
}
market_row <- function(m, series_ticker, endpoint) {
  tibble(ticker = chr(field(m,"ticker")), event_ticker = chr(field(m,"event_ticker")),
    series_ticker = series_ticker, title = chr(field(m,"title")),
    market_type = chr(field(m,"market_type")), status = chr(field(m,"status")),
    open_time = utc(field(m,"open_time")), close_time = utc(field(m,"close_time")),
    result = chr(field(m,"result")), source_endpoint = endpoint)
}
fetch_kalshi_markets <- function(status = c("open", "settled"), series_tickers=NULL) {
  stopifnot(all(status %in% c("open", "settled")))
  s <- kalshi_get("/series", list(tags = "Biotech"))$series
  s <- keep(s, ~ "Biotech" %in% unlist(.x$tags) && toupper(.x$title) != "TEST")
  if(!is.null(series_tickers)) s <- keep(s,~.x$ticker %in% series_tickers)
  map_dfr(s, function(x) {
    live <- map_dfr(status, function(st) {
      map_dfr(paginate("/markets", "markets", list(series_ticker=x$ticker,status=st)),
              market_row, series_ticker=x$ticker, endpoint="/markets")
    })
    historical <- if ("settled" %in% status)
      map_dfr(paginate("/historical/markets","markets",list(series_ticker=x$ticker)),
              market_row, series_ticker=x$ticker, endpoint="/historical/markets") else tibble()
    bind_rows(live,historical)
  }) |> distinct(ticker,.keep_all=TRUE)
}
parse_levels <- function(x, side) {
  if (is.null(x) || !length(x)) return(tibble(side=character(),price=double(),qty=double()))
  # simplifyVector=FALSE returns a list of two-element arrays.
  if (is.matrix(x) || is.data.frame(x)) x <- split(as.data.frame(x), seq_len(nrow(x)))
  map_dfr(x, ~ tibble(side=side, price=num(.x[[1]]), qty=num(.x[[2]]))) |>
    filter(is.finite(price), between(price,0,1), is.finite(qty), qty>0) |>
    group_by(side,price) |> summarise(qty=sum(qty),.groups="drop") |>
    arrange(desc(price)) |> slice_head(n=3)
}
parse_orderbook <- function(response, ticker, observed_at=Sys.time()) {
  x <- response$orderbook_fp
  if (is.null(x)) x <- response$orderbook
  if (is.null(x)) stop("Missing orderbook arrays for ",ticker)
  y <- parse_levels(x$yes_dollars,"YES"); n <- parse_levels(x$no_dollars,"NO")
  best <- function(d) if(nrow(d)) d$price[1] else NA_real_
  size <- function(d) if(nrow(d)) d$qty[1] else 0
  bid <- best(y); ask <- 1-best(n); bq <- sum(y$qty); aq <- sum(n$qty)
  tibble(ticker=ticker, time=as.POSIXct(observed_at,tz="UTC"),
    bid=bid, ask=ask, no_bid=best(n), no_ask=1-bid,
    spread=ifelse(is.finite(bid+ask) && ask>=bid,ask-bid,NA_real_),
    mid=ifelse(is.finite(bid+ask) && ask>=bid,(ask+bid)/2,NA_real_),
    bid_qty=bq, ask_qty=aq, best_bid_qty=size(y),best_ask_qty=size(n),
    bid_depth_usd=sum(y$price*y$qty), ask_depth_usd=sum((1-n$price)*n$qty),
    no_bid_depth_usd=sum(n$price*n$qty), depth_contracts=bq+aq,
    depth_usd=sum(y$price*y$qty)+sum((1-n$price)*n$qty),
    imbalance=ifelse(bq+aq>0,(bq-aq)/(bq+aq),NA_real_))
}
fetch_orderbook <- function(ticker) {
  x <- kalshi_get(paste0("/markets/", utils::URLencode(ticker,reserved=TRUE),"/orderbook"),
                  list(depth=3))
  parse_orderbook(x,ticker,Sys.time())
}
trade_row <- function(x) tibble(
  ticker=chr(field(x,"ticker")),trade_id=chr(field(x,"trade_id")),
  time=utc(field(x,"created_time")),price=num(field(x,"yes_price_dollars")),
  qty=num(field(x,"count_fp","count")),
  taker=tolower(chr(field(x,"taker_outcome_side","taker_side"))),
  block=isTRUE(field(x,"is_block_trade",default=FALSE)))
fetch_trades <- function(ticker,min_ts,max_ts) {
  q <- list(ticker=ticker,min_ts=as.integer(min_ts),max_ts=as.integer(max_ts))
  map_dfr(c("/markets/trades","/historical/trades"),function(ep)
    map_dfr(paginate(ep,"trades",q),trade_row)) |>
    distinct(trade_id,.keep_all=TRUE) |> arrange(time)
}
# Prospective collection only; save at receipt time. No historical depth is inferred.
collect_orderbooks <- function(tickers, repetitions=10L, interval_seconds=30,
                               path="new_orderbooks.csv") {
  for(i in seq_len(repetitions)) {
    rows <- map_dfr(tickers,fetch_orderbook)
    data.table::fwrite(rows,path,append=file.exists(path))
    if(i<repetitions) Sys.sleep(interval_seconds)
  }
  invisible(path)
}

# 2. MICROSTRUCTURE DIAGNOSTICS & POINT-IN-TIME CALENDAR ---------------------
prior_median <- function(x,n=20L,min_obs=5L) {
  vapply(seq_along(x),function(i){
    a <- x[seq.int(max(1L,i-n),max(1L,i-1L))]
    if(i==1L || sum(is.finite(a))<min_obs) NA_real_ else median(a,na.rm=TRUE)
  },numeric(1))
}
# Calendar columns: event_ticker, known_at, coverage_until, catalyst_time.
# One row per public scheduled catalyst; NA catalyst_time = reviewed no catalyst.
# Unknown coverage is NEVER interpreted as no catalyst.
calendar_safe <- function(event,time,calendar,hours=48) {
  cutoff <- time+hours*3600
  a <- calendar |> filter(event_ticker==event,known_at<=time,coverage_until>=cutoff)
  if(!nrow(a)) return(FALSE)
  # Use only latest reviewed calendar snapshot, never future revisions.
  a <- a[a$known_at==max(a$known_at),]
  !any(!is.na(a$catalyst_time) & a$catalyst_time>=time & a$catalyst_time<=cutoff)
}
microstructure <- function(books,trades,calendar,window=20L,max_gap=120) {
  if(!nrow(books)) return(books)
  books <- books |> arrange(ticker,time) |> group_by(ticker) |>
    mutate(prior_spread=prior_median(spread,window),
           prior_bid=prior_median(bid_qty,window),prior_ask=prior_median(ask_qty,window),
           dt=as.numeric(difftime(lead(time),time,units="secs")),
           weight=if_else(!is.na(dt)&dt>0&dt<=max_gap&is.finite(spread),dt,0),
           wide=is.finite(prior_spread)&spread>2*prior_spread,
           depleted=(is.finite(prior_bid)&prior_bid>0&bid_qty<.25*prior_bid) |
                    (is.finite(prior_ask)&prior_ask>0&ask_qty<.25*prior_ask),
           toxic=(!is.finite(spread)|spread<=0|bid_qty<=0|ask_qty<=0|
                    (coalesce(wide,FALSE)&abs(imbalance)>.6)|coalesce(depleted,FALSE))) |>
    ungroup()
  # Trade activity uses strictly earlier prints. YES-equivalent notional is
  # sum(price*qty), not payout notional; Amihud uses mid change per dollar.
  by_ticker <- split(trades,trades$ticker)
  features <- map_dfr(seq_len(nrow(books)),function(i){
    b <- books[i,]; t <- by_ticker[[b$ticker]]
    if(is.null(t)) t <- trades[0,]
    recent <- t[t$time>b$time-3600 & t$time<b$time,]
    old <- t[t$time>b$time-7200 & t$time<=b$time-3600,]
    # Batch equal timestamps with volume-weighted price (no invented order).
    p <- recent |> group_by(time) |> summarise(p=weighted.mean(price,qty),.groups="drop") |> arrange(time)
    prev <- if(i>1L && books$ticker[i-1L]==b$ticker &&
       as.numeric(difftime(b$time,books$time[i-1L],units="secs"))<=max_gap) books[i-1L,] else NULL
    interval <- if(!is.null(prev)) t[t$time>prev$time & t$time<b$time,] else t[0,]
    dollars <- sum(interval$price*interval$qty)
    tibble(hour_qty=sum(recent$qty),prior_hour_qty=sum(old$qty),
      spike=if(nrow(p)>=2) tail(p$p,1)-p$p[1] else NA_real_,
      amihud=if(!is.null(prev)&&dollars>0) abs(b$mid-prev$mid)/dollars else NA_real_,
      safe=calendar_safe(b$event_ticker,b$time,calendar))
  })
  bind_cols(books,features) |> mutate(toxic=coalesce(toxic,TRUE)|!safe)
}
tw_spread <- function(x) x |> group_by(ticker) |>
  summarise(observed_seconds=sum(weight),
    tw_spread=if(sum(weight)>0) sum(spread[weight>0]*weight[weight>0])/sum(weight) else NA_real_,
    mean_imbalance=if(any(is.finite(imbalance))) mean(imbalance,na.rm=TRUE) else NA_real_,
    mean_amihud=if(any(is.finite(amihud))) mean(amihud,na.rm=TRUE) else NA_real_,
    .groups="drop")

# 3. CANDIDATE SIGNALS (all thresholds fixed before replay) -------------------
generate_signals <- function(x,neutral=.20,low_volume=20) {
  x |> mutate(
    maker_signal=coalesce(!toxic & safe & wide & abs(imbalance)<=neutral,FALSE),
    fade_signal=case_when(!toxic & safe & abs(spike)>.10 & hour_qty>0 &
      hour_qty<=low_volume & prior_hour_qty>0 & hour_qty<.5*prior_hour_qty ~
      if_else(spike>0,"NO","YES"),TRUE~""),
    signal=case_when(fade_signal!=""~"fade",maker_signal~"maker",TRUE~""))
}
# Standard maker multiplier 0; series exceptions must be supplied explicitly.
# Round fees upward to full cents by default. July 2026 schedule specifies
# centicent (0.0001); its published table also shows whole-cent amounts. Use
# conservative whole-cent default as requested; centicent sensitivity available.
kalshi_fee <- function(q,p,liquidity=c("taker","maker"),taker_mult=1,maker_mult=0,
                       rounding=.01) {
  liquidity <- match.arg(liquidity)
  stopifnot(all(is.finite(q)&q>=0),all(is.finite(p)&p>=0&p<=1),
            rounding>0,taker_mult>=0,maker_mult>=0)
  rate <- if(liquidity=="taker") .07*taker_mult else .0175*maker_mult
  if(rate==0) return(rep(0,length(q*p)))
  raw <- rate*q*p*(1-p)
  if(rounding==.01) ceiling(raw/rounding-1e-9)*rounding else
    pmax(0,ceiling((q*p+raw)/rounding-1e-9)*rounding-q*p)
}

# 4. EVENT-DRIVEN PAPER BACKTEST ---------------------------------------------
# Long YES/NO only, no leverage, one pending/held contract per event.
# Passive entry at best bid (YES or NO); OCO-like cancel sibling on fill.
# Trade must be strictly later, non-block, correct aggressor and through price.
# Participation max 25% of printed contracts; no touch fills or quote-only fills.
# Passive profit target is opposite quote at signal time. Exit on toxicity/timeout
# at subsequent observable best bid less slippage, only with sufficient depth.
# Unclosed positions use conservative bid marks (zero if stale/missing); no
# invented resolution payout. Calendar unknown => no entries. Fees per fill.
backtest <- function(signals,trades,bankroll=10000,event_cap=.02,total_cap=.10,
                     slippage=.01,ttl=300,hold_seconds=14400,participation=.25,
                     maker_mult=0,taker_mult=1,rounding=.01,max_gap=120,settlements=NULL,fee_schedule=NULL) {
  stopifnot(bankroll>0,event_cap>0,event_cap<=.02,total_cap>=event_cap,
            total_cap<=1,slippage>=0,participation>0,participation<=1)
  # Optional per-ticker point-in-time fee multipliers; caller verifies schedule.
  if(!is.null(fee_schedule)) stopifnot(!anyDuplicated(fee_schedule$ticker))
  fee <- function(q,p,type,ticker=NULL) {
    tm <- taker_mult; mm <- maker_mult
    if(!is.null(ticker)&&!is.null(fee_schedule)) {
      a <- fee_schedule[fee_schedule$ticker==ticker,,drop=FALSE]
      if(nrow(a)) {tm <- a$taker_mult[1]; mm <- a$maker_mult[1]}
    }
    kalshi_fee(q,p,type,tm,mm,rounding)
  }
  cash <- bankroll; orders <- list(); positions <- list(); last <- list()
  fills <- list(); closed <- list(); equity <- list()
  ledger <- function(time,ticker,side,action,q,p,type,f,strategy) {
    fills[[length(fills)+1L]] <<- tibble(time=time,ticker=ticker,side=side,
      action=action,qty=q,price=p,liquidity=type,fee=f,strategy=strategy)
  }
  marked <- function(time) {
    if(!length(positions)) return(0)
    sum(vapply(positions,function(p) {
      b <- last[[p$ticker]]
      if(is.null(b)||as.numeric(difftime(time,b$time,units="secs"))>max_gap) return(0)
      v <- if(p$side=="YES") b$bid else b$no_bid
      if(!is.finite(v)) return(0)
      p$qty*max(0,v-slippage)-fee(p$qty,max(0,v-slippage),"taker",p$ticker)
    },numeric(1)))
  }
  exposure <- function() sum(vapply(positions,function(p)p$cost,numeric(1)))+
    sum(vapply(orders,function(o)o$reserve,numeric(1)))
  close_pos <- function(event,p,time,price,type) {
    f <- if(type=="settlement") 0 else fee(p$qty,price,type,p$ticker)
    cash <<- cash+p$qty*price-f
    ledger(time,p$ticker,p$side,"SELL",p$qty,price,type,f,p$strategy)
    gross <- p$qty*(price-p$price)
    closed[[length(closed)+1L]] <<- tibble(time=time,event_ticker=event,ticker=p$ticker,
      strategy=p$strategy,gross_pnl=gross,fees=p$fee+f,net_pnl=gross-p$fee-f)
    positions[[event]] <<- NULL
  }
  # Trades first at equal timestamps: quote received at same time cannot cause fill.
  if(is.null(settlements)) settlements <- tibble(ticker=character(), time=epoch(numeric()),
    result=character())
  stopifnot(all(settlements$result %in% c("yes","no")),!anyDuplicated(settlements$ticker))
  trades <- trades |> filter(!block,is.finite(price),price>=0,price<=1,qty>0,
                            taker %in% c("yes","no"),!is.na(time)) |> arrange(time,trade_id)
  if(nrow(signals)) {
    trades <- trades |> filter(ticker %in% signals$ticker,
      time>=min(signals$time),time<=max(signals$time))
  } else trades <- trades[0,]
  timeline <- bind_rows(tibble(time=signals$time,kind=1L,index=seq_len(nrow(signals))),
                        tibble(time=trades$time,kind=0L,index=seq_len(nrow(trades))),
                        tibble(time=settlements$time,kind=-1L,index=seq_len(nrow(settlements)))) |>
    arrange(time,kind,index)
  for(i in seq_len(nrow(timeline))) {
    z <- timeline[i,]; now <- z$time
    for(e in names(orders)) if(now>orders[[e]]$expires) orders[[e]] <- NULL
    if(z$kind==-1L) {
      st <- settlements[z$index,]
      for(e in names(orders)) if(orders[[e]]$ticker==st$ticker) orders[[e]] <- NULL
      for(e in names(positions)) {
        p <- positions[[e]]
        if(p$ticker==st$ticker) close_pos(e,p,now,as.numeric(tolower(p$side)==st$result),"settlement")
      }
    } else if(z$kind==0L) {
      t <- trades[z$index,]
      for(e in names(positions)) {
        p <- positions[[e]]
        if(p$ticker!=t$ticker || now<=p$opened) next
        # An aggressive YES buy through our YES sell, or NO buy through NO sell.
        px <- if(p$side=="YES") t$price else 1-t$price
        if(t$taker==tolower(p$side) && px>p$target+1e-9 &&
           floor(t$qty*participation)>=p$qty) close_pos(e,p,now,p$target,"maker")
      }
      for(e in names(orders)) {
        o <- orders[[e]]
        if(o$ticker!=t$ticker || now<=o$opened) next
        latest <- last[[o$ticker]]
        if(is.null(latest) || as.numeric(difftime(now,latest$time,units="secs"))>max_gap) next
        for(j in seq_len(nrow(o$legs))) {
          l <- o$legs[j,]; px <- if(l$side=="YES") t$price else 1-t$price
          opposite <- if(l$side=="YES") "no" else "yes"
          if(t$taker!=opposite || px>=l$price-1e-9) next
          q <- min(l$qty,floor(t$qty*participation))
          if(q<=0) next
          f <- fee(q,l$price,"maker",o$ticker); cost <- q*l$price+f
          eq_now <- max(0,cash+marked(now))
          if(cost>cash || cost>event_cap*eq_now ||
             exposure()-o$reserve+cost>total_cap*eq_now) next
          cash <- cash-cost
          positions[[e]] <- list(ticker=o$ticker,side=l$side,qty=q,price=l$price,
            fee=f,cost=cost,target=l$target,opened=now,strategy=o$strategy)
          ledger(now,o$ticker,l$side,"BUY",q,l$price,"maker",f,o$strategy)
          orders[[e]] <- NULL
          break
        }
      }
    } else {
      b <- signals[z$index,]; e <- b$event_ticker; last[[b$ticker]] <- b
      if(!is.null(orders[[e]]) && (b$toxic || !b$safe)) orders[[e]] <- NULL
      p <- positions[[e]]
      if(!is.null(p) && p$ticker==b$ticker && now>p$opened &&
         (b$toxic || as.numeric(difftime(now,p$opened,units="secs"))>=hold_seconds)) {
        bp <- if(p$side=="YES") b$bid else b$no_bid
        depth <- if(p$side=="YES") b$best_bid_qty else b$best_ask_qty
        # Full exit only; cannot assume size beyond displayed top level.
        if(is.finite(bp)&&bp>slippage&&depth>=p$qty)
          close_pos(e,p,now,bp-slippage,"taker")
      }
      resolved <- any(settlements$ticker==b$ticker & settlements$time<=now)
      if(!resolved && b$signal!="" && !b$toxic && b$safe && is.null(positions[[e]]) && is.null(orders[[e]])) {
        eq <- max(0,cash+marked(now))
        limit <- min(event_cap*eq,total_cap*eq-exposure(),cash-
          sum(vapply(orders,function(o)o$reserve,numeric(1))))
        sides <- if(b$signal=="fade") b$fade_signal else c("YES","NO")
        legs <- map_dfr(sides,function(s) {
          price <- if(s=="YES") b$bid else b$no_bid
          target <- if(s=="YES") b$ask else b$no_ask
          depth <- if(s=="YES") b$best_bid_qty else b$best_ask_qty
          if(!is.finite(price+target)||price<=0||target>=1||target<=price||limit<=0)
            return(tibble())
          q <- max(0,min(floor(limit/price),floor(depth*participation)))
          while(q>0 && q*price+fee(q,price,"maker",b$ticker)>limit) q <- q-1
          tibble(side=s,price=price,target=target,qty=q,
                 reserve=q*price+fee(q,price,"maker",b$ticker))
        })
        if(nrow(legs)) {
          legs <- filter(legs,qty>0)
          if(nrow(legs)) orders[[e]] <- list(ticker=b$ticker,opened=now,
            expires=now+ttl,legs=legs,reserve=max(legs$reserve),strategy=b$signal)
        }
      }
    }
    equity[[length(equity)+1L]] <- tibble(time=now,equity=cash+marked(now),cash=cash)
    stopifnot(cash>=-1e-7)
  }
  eq <- bind_rows(tibble(time=if(nrow(timeline)) min(timeline$time)-1 else epoch(0),
                         equity=bankroll,cash=bankroll),bind_rows(equity))
  f <- bind_rows(fills); c <- bind_rows(closed)
  daily <- eq |> mutate(day=as.Date(time,tz="UTC")) |> group_by(day) |>
    summarise(equity=last(equity),.groups="drop") |>
    complete(day=seq(min(day),max(day),by="day")) |> fill(equity) |>
    mutate(ret=equity/lag(equity)-1)
  returns <- daily$ret[is.finite(daily$ret)]
  gross <- if(nrow(c)) sum(c$gross_pnl) else 0
  fees <- if(nrow(f)) sum(f$fee) else 0
  metrics <- tibble(initial=bankroll,ending=tail(eq$equity,1),
    fills=nrow(f),closed_trades=nrow(c),open_positions=length(positions),
    sharpe=if(length(returns)>=2&&sd(returns)>0) sqrt(365)*mean(returns)/sd(returns) else NA_real_,
    max_drawdown=max(1-eq$equity/cummax(eq$equity)),
    win_rate=if(nrow(c)) mean(c$net_pnl>0) else NA_real_,
    gross_closed_pnl=gross,total_fees=fees,
    fee_drag=if(gross>0) fees/gross else NA_real_)
  list(metrics=metrics,equity=eq,fills=f,closed=c,
       plot=ggplot(eq,aes(time,equity))+geom_step(color="#226b83",linewidth=.7)+
         scale_x_datetime(date_labels="%H:%M:%S")+
         labs(x="Time (UTC)",y="Equity (USD)")+theme_minimal(base_size=11))
}

# 5. FROZEN REAL DATA: JOIN, INSPECT, CLEAN, MODEL -----------------------------
load_research_data <- function(data_dir=find_project()) {
  series_raw <- read_json(file.path(data_dir,"kalshi_biotech_series.json"))$series
  series <- map_dfr(series_raw,~tibble(series_ticker=.x$ticker,series_title=.x$title,
    category=.x$category,biotech="Biotech" %in% unlist(.x$tags)))
  mr <- read_json(file.path(data_dir,"kalshi_market_responses.json"))
  markets <- map_dfr(mr,function(q) map_dfr(q$pages,function(p)
    map_dfr(p$response$markets,market_row,series_ticker=q$series_ticker,endpoint=q$endpoint)))
  cr <- read_json(file.path(data_dir,"kalshi_daily_candlesticks.json.gz"))
  candles <- map_dfr(cr,function(q){
    m <- q$response$markets
    if(is.null(m)) m <- list(list(market_ticker=q$response$ticker,candlesticks=q$response$candlesticks))
    map_dfr(m,function(m) map_dfr(m$candlesticks,~tibble(ticker=m$market_ticker,
      time=epoch(num(.x$end_period_ts)),volume=num(field(.x,"volume_fp","volume")),
      bid=num(field(.x$yes_bid,"close_dollars","close")),
      ask=num(field(.x$yes_ask,"close_dollars","close")))))
  })
  tr <- read_json(file.path(data_dir,"kalshi_public_trades.json.gz"))
  trades_raw <- map_dfr(tr,function(q) map_dfr(q$pages,function(p)
    map_dfr(p$response$trades,trade_row)))
  br <- read_json(file.path(data_dir,"kalshi_orderbook_snapshots.json.gz"))
  books_raw <- map_dfr(br,function(x) {
    if(is.null(x$response$orderbook_fp)&&is.null(x$response$orderbook)) return(tibble())
    parse_orderbook(x$response,x$ticker,utc(x$observed_at))
  })
  list(series=series,markets=markets,candles=candles,trades=trades_raw,books=books_raw,
       trade_requests=tr,book_requests=br)
}
prepare_research <- function(raw) {
  # Assert relationship keys to avoid silent many-to-many joins.
  s <- raw$series |> filter(biotech,toupper(series_title)!="TEST")
  stopifnot(!anyDuplicated(s$series_ticker))
  dup <- raw$markets |> group_by(ticker) |>
    summarise(events=n_distinct(event_ticker),series=n_distinct(series_ticker),.groups="drop")
  stopifnot(all(dup$events==1),all(dup$series==1))
  m <- raw$markets |> arrange(source_endpoint) |> distinct(ticker,.keep_all=TRUE) |>
    filter(market_type=="binary",!is.na(open_time),!is.na(close_time),close_time>open_time) |>
    inner_join(s,by="series_ticker")
  stopifnot(!anyDuplicated(m$ticker))
  stopifnot(!anyDuplicated(raw$candles[c("ticker","time")]))
  j <- raw$candles |> inner_join(m,by="ticker")
  active <- j |> filter(time>=utc("2026-03-24T00:00:00"),time<utc("2026-12-19T00:00:00"),
                        time>=open_time+86400,time<close_time)
  valid <- active |> filter(is.finite(bid),is.finite(ask),is.finite(volume),
    bid>0,ask<1,ask>=bid,volume>=0) |> mutate(spread=ask-bid,mid=(ask+bid)/2)
  t <- raw$trades |> distinct(trade_id,.keep_all=TRUE) |>
    filter(!is.na(trade_id),!is.na(time),is.finite(price),between(price,0,1),
           is.finite(qty),qty>0,!block,taker %in% c("yes","no")) |>
    inner_join(select(m,ticker,event_ticker,open_time,close_time),by="ticker") |>
    filter(time>=open_time,time<close_time,time>=utc("2026-03-24T00:00:00"),
           time<utc("2026-12-19T00:00:00")) |> arrange(ticker,time,trade_id)
  b <- raw$books |> distinct(ticker,time,.keep_all=TRUE) |>
    inner_join(select(m,ticker,event_ticker),by="ticker") |> arrange(ticker,time)
  counts <- tibble(stage=c("Series returned","Eligible series","Market records","Unique matched contracts",
    "Candles returned","Candles joined","Full active-period candles","Valid two-sided candles",
    "Trade records returned","Unique valid matched non-block trades","Book responses parsed","Matched book snapshots"),
    records=c(nrow(raw$series),nrow(s),nrow(raw$markets),nrow(m),nrow(raw$candles),nrow(j),
      nrow(active),nrow(valid),nrow(raw$trades),nrow(t),nrow(raw$books),nrow(b)))
  list(markets=m,valid=valid,trades=t,books=b,counts=counts)
}
# Event-level regression (each event equally weighted).
fit_liquidity <- function(valid) {
  events <- valid |> group_by(event_ticker) |> summarise(
    avg_volume=mean(volume),median_spread=100*median(spread),
    n=n(),contracts=n_distinct(ticker),.groups="drop") |>
    mutate(log_volume=log2(1+avg_volume))
  list(events=events,model=lm(median_spread~log_volume,data=events))
}
# Real intrahour trade-price reversal test, NOT a fill backtest.
# Use unique timestamps aggregated into VWAPs, non-overlapping triples to
# reduce reused observations, require both adjacent gaps <= 60 min.
fit_reversal <- function(trades) {
  prints <- trades |> group_by(ticker,event_ticker,time) |>
    summarise(price=weighted.mean(price,qty),qty=sum(qty),.groups="drop") |>
    arrange(ticker,time) |> group_by(ticker) |>
    mutate(i=row_number(),prev=lag(price),next_price=lead(price),
      prev_gap=as.numeric(difftime(time,lag(time),units="secs")),
      next_gap=as.numeric(difftime(lead(time),time,units="secs")),
      change=price-prev,next_change=next_price-price,
      sharp=abs(change)>.10,low=qty<=20,
      amihud_print=if_else(price*qty>0,abs(change)/(price*qty),NA_real_)) |> ungroup() |>
    filter(i%%3==2,prev_gap>0,prev_gap<3600,next_gap>0,next_gap<=3600,
      is.finite(change),is.finite(next_change))
  # Equal event weights: estimate a slope within each event, then summarize
  # independent event slopes. Selection by full-period volume is exploratory.
  slopes <- prints |> group_by(event_ticker) |> filter(n()>=5,sd(change)>0) |>
    summarise(slope=unname(coef(lm(next_change~change))[2]),triples=n(),.groups="drop")
  tt <- if(nrow(slopes)>1 && sd(slopes$slope)>0) t.test(slopes$slope) else NULL
  spikes <- prints |> filter(sharp,low) |> mutate(fade_move=-sign(change)*next_change)
  list(prints=prints,slopes=slopes,test=tt,spikes=spikes)
}
# Typed empty calendar deliberately blocks the real strategy until a public,
# time-stamped schedule is collected. Do not substitute actual outcome dates.
empty_calendar <- function() tibble(event_ticker=character(),known_at=epoch(numeric()),
  coverage_until=epoch(numeric()),catalyst_time=epoch(numeric()))
read_catalyst_calendar <- function(path) {
  if(!file.exists(path)) stop("Calendar not found: ",path)
  x <- data.table::fread(path,colClasses="character",na.strings=c("","NA"))
  stopifnot(all(c("event_ticker","known_at","coverage_until","catalyst_time","source_url") %in% names(x)))
  x <- as_tibble(x) |> mutate(across(c(known_at,coverage_until,catalyst_time),utc))
  stopifnot(all(!is.na(x$known_at)&!is.na(x$coverage_until)&x$coverage_until>=x$known_at),
            all(!is.na(x$source_url)&nzchar(x$source_url)))
  x
}
# User-supplied synchronized snapshots and trades must use the parsed schema.
# Run each strategy separately via strategy="maker" or "fade"; no live orders.
run_replay <- function(books,trades,calendar, strategy=c("both","maker","fade"),...) {
  strategy <- match.arg(strategy)
  x <- generate_signals(microstructure(books,trades,calendar))
  if(strategy=="maker") x <- mutate(x,signal=if_else(maker_signal,"maker",""))
  if(strategy=="fade") x <- mutate(x,signal=if_else(fade_signal!="","fade",""))
  backtest(x,trades,...)
}
# Deterministic execution tests: generated toy book / tape, NEVER empirical data.
run_self_tests <- function() {
  t0 <- utc("2026-01-01T12:00:00")
  raw <- list(orderbook_fp=list(yes_dollars=list(c(".40","20"),c(".45","40"),c(".30","12")),
                              no_dollars=list(c(".40","50"),c(".45","10"))))
  b <- parse_orderbook(raw,"TEST",t0)
  stopifnot(abs(b$bid-.45)<1e-9,abs(b$ask-.55)<1e-9,b$bid_qty==72,b$ask_qty==60,
    abs(kalshi_fee(100,.5,"taker")-1.75)<1e-9,kalshi_fee(1,.5,"maker")==0,
    abs(kalshi_fee(1,.5,"taker")-.02)<1e-9,
    abs(kalshi_fee(100,.5,"maker",maker_mult=1)-.44)<1e-9)
  s <- bind_rows(b,b,b) |> mutate(time=t0+c(0,60,120),event_ticker="EVENT",
    safe=TRUE,toxic=FALSE,signal=c("maker","",""),fade_signal="")
  tr <- tibble(ticker="TEST",trade_id=c("touch","through","exit"),time=t0+c(10,20,80),
    price=c(.45,.44,.56),qty=100,taker=c("no","no","yes"),block=FALSE)
  result <- backtest(s,tr,bankroll=1000)
  stopifnot(nrow(result$fills)==2,result$fills$time[1]==t0+20,
            result$metrics$closed_trades==1,result$metrics$ending>1000,
            result$fills$qty[1]*result$fills$price[1]<=20)
  blocked <- backtest(mutate(s,safe=FALSE,toxic=TRUE),tr,bankroll=1000)
  stopifnot(blocked$metrics$fills==0)
  # Same tape without the profit-target print; a toxic quote forces a taker
  # exit at bid minus one cent, or the settlement event pays exactly $0/$1.
  forced <- backtest(mutate(s,toxic=c(FALSE,FALSE,TRUE)),tr[1:2,],bankroll=1000)
  stopifnot(nrow(forced$fills)==2,forced$fills$liquidity[2]=="taker",
            abs(forced$fills$price[2]-.44)<1e-9,forced$metrics$total_fees>0)
  settled <- backtest(s,tr[1:2,],bankroll=1000,
    settlements=tibble(ticker="TEST",time=t0+180,result="no"))
  stopifnot(nrow(settled$fills)==2,settled$fills$liquidity[2]=="settlement",
    settled$fills$price[2]==0,settled$metrics$ending>=980)
  # Fade signal: NO after upward spike, YES after downward spike, never near catalyst.
  f <- tibble(toxic=c(FALSE,FALSE,TRUE),safe=c(TRUE,TRUE,FALSE),wide=FALSE,
    imbalance=0,spike=c(.15,-.15,.15),hour_qty=5,prior_hour_qty=30)
  stopifnot(identical(generate_signals(f)$fade_signal,c("NO","YES","")))
  # A reviewed catalyst within 48 hours blocks entry.
  cal <- tibble(event_ticker="EVENT",known_at=t0-1,coverage_until=t0+72*3600,
                catalyst_time=t0+3600)
  stopifnot(!calendar_safe("EVENT",t0,cal),!calendar_safe("UNKNOWN",t0,cal))
  result
}

run_project <- function(data_dir=find_project(),verbose=TRUE) {
  raw <- load_research_data(data_dir)
  d <- prepare_research(raw)
  liq <- fit_liquidity(d$valid); rev <- fit_reversal(d$trades)
  micro <- microstructure(d$books,d$trades,empty_calendar())
  signals <- generate_signals(micro)
  paper <- backtest(signals,d$trades)
  toy <- run_self_tests()
  if(verbose) {
    walk(raw[c("series","markets","candles","trades","books")],function(x){
      print(dim(x));str(x);print(colSums(is.na(x)))
    })
    print(table(raw$markets$status,useNA="ifany"));print(table(raw$markets$market_type,useNA="ifany"))
    print(d$counts,n=Inf)
    cat("Duplicate market keys:",sum(duplicated(raw$markets$ticker)),
        "; duplicate trade IDs:",sum(duplicated(raw$trades$trade_id)),"\n")
    print(summary(raw$candles[c("bid","ask","volume")]))
    print(summary(liq$model));print(rev$slopes,n=Inf)
    print(rev$test);print(tw_spread(micro),n=Inf);print(paper$metrics,width=Inf)
    cat("Trade-price Amihud proxy (absolute change / YES-dollar notional):\n")
    print(summary(rev$prints$amihud_print))
    cat("Execution tests passed. Synthetic example (not empirical):\n")
    print(toy$metrics,width=Inf)
  }
  list(raw=raw,data=d,liquidity=liq,reversal=rev,micro=micro,signals=signals,
       paper=paper,toy=toy)
}
plot_liquidity <- function(a) ggplot(a$liquidity$events,aes(log_volume,median_spread))+
  geom_point(color="#226b83",size=2)+geom_smooth(method="lm",formula=y~x,se=TRUE,color="#183e50")+
  labs(x="log2(1 + mean daily contracts)",y="Median spread (cents)")+
  theme_minimal(base_size=11)
plot_reversal <- function(a) ggplot(a$reversal$prints,aes(100*change,100*next_change))+
  geom_hline(yintercept=0,color="grey65")+geom_vline(xintercept=0,color="grey65")+
  geom_point(alpha=.45,color="#226b83")+geom_smooth(method="lm",formula=y~x,se=FALSE,color="#b45438")+
  labs(x="Prior trade-price change (cents)",y="Next change (cents)")+
  theme_minimal(base_size=11)
plot_liquidity_diagnostics <- function(a) {
  model <- a$liquidity$model
  tibble(fitted=fitted(model), residual=resid(model),cook=cooks.distance(model)) |>
    ggplot(aes(fitted,residual,size=cook))+geom_hline(yintercept=0,linetype=2,color="grey60")+
    geom_point(color="#226b83",alpha=.75)+labs(x="Fitted spread (cents)",
      y="Residual (cents)",size="Cook's D")+theme_minimal(base_size=11)
}
plot_books <- function(a) {
  a$micro |> group_by(ticker) |> summarise(spread=100*median(spread,na.rm=TRUE),
    imbalance=median(imbalance,na.rm=TRUE),.groups="drop") |>
    ggplot(aes(spread,reorder(ticker,spread),color=imbalance))+
    geom_point(size=3)+scale_color_gradient2(low="#b45438",mid="grey65",high="#226b83",limits=c(-1,1))+
    labs(x="Median snapshot spread (cents)",y=NULL,color="Imbalance")+
    theme_minimal(base_size=10)
}
# Source from RStudio or run Rscript. Quarto sets option to avoid duplicate run.
if(!isTRUE(getOption("kalshi.functions_only"))) {
  analysis <- run_project()
  if(interactive()) {
    print(plot_liquidity(analysis));print(plot_reversal(analysis));print(plot_books(analysis))
    print(analysis$paper$plot);print(analysis$toy$plot+labs(title="Toy execution test (synthetic)"))
  }
}
