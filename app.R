# ==============================================================================
#  BDA400 - Data Science Tools and Techniques
#  Assignment 6: Technical Analysis using R - Visualization Phase
#  Student : Keyur Amin
#  File    : app.R
#
#  Interactive portfolio dashboard built with R Shiny. It:
#    * fetches historical prices from Yahoo Finance (or an uploaded CSV),
#    * draws Line / Candlestick / Area / OHLC-bar charts with ggplot2,
#    * overlays Moving Averages, Bollinger Bands, Volume, RSI and MACD,
#      each of which can be switched on and off,
#    * applies configurable trading rules (MA crossover, RSI, MACD, combined)
#      and annotates the bars with BUY / SELL / HOLD signals,
#    * back-tests the active rule and summarises the whole portfolio.
#
#  How to run:  open this file in RStudio and click "Run App",
#               or run  shiny::runApp("path/to/this/folder")
# ==============================================================================


# ==============================================================================
# STEP 1: DATA COLLECTION AND SETUP
# ==============================================================================

# ---- 1a. Install and load the necessary packages -----------------------------
# The assignment's packages are shiny, ggplot2 and quantmod. patchwork is used
# to stack the price chart and the indicator panels on one shared date axis.
# Any missing package is installed automatically the first time the app runs:
#   install.packages("shiny")
#   install.packages("ggplot2")
#   install.packages("quantmod")
#   install.packages("patchwork")
required_pkgs <- c("shiny", "ggplot2", "quantmod", "patchwork")
missing_pkgs  <- required_pkgs[!vapply(required_pkgs, requireNamespace,
                                       logical(1), quietly = TRUE)]
if (length(missing_pkgs) > 0) install.packages(missing_pkgs)

library(shiny)
library(ggplot2)
library(quantmod)   # also loads xts, zoo and TTR (indicator functions)
library(patchwork)

# Small helper: use b when a is NULL
`%||%` <- function(a, b) if (is.null(a)) b else a

# ---- 1b. Choose a data source and default parameters --------------------------
# Data source: Yahoo Finance (via quantmod::getSymbols). A CSV upload is offered
# as a second source in case Yahoo is unreachable or a symbol is not listed.
stock_symbol      <- "AAPL"                       # default stock to chart
default_portfolio <- "AAPL, MSFT, GOOGL, AMZN"    # default portfolio
end_date          <- Sys.Date()                   # default end date (today)
start_date        <- end_date - 365               # default start date (1 year)

# Indicators need history *before* the first visible bar (e.g. a 50-period
# moving average needs 50 earlier bars). We therefore download extra history
# ("warm-up") and only display the date range the user selected.
warmup_days <- 5 * 365

strategies <- c("MA Crossover", "RSI Reversal", "MACD Crossover",
                "MA Crossover + RSI Filter")
periods_per_year <- c(Daily = 252, Weekly = 52, Monthly = 12)

# ---- 1c. Fetch historical stock data ------------------------------------------
# Same call as in the assignment, wrapped in error handling and one retry:
#   stock_data <- getSymbols(stock_symbol, src = "yahoo", from = start_date,
#                            to = end_date, auto.assign = FALSE)
fetch_yahoo <- function(symbol, from, to, attempts = 2) {
  for (i in seq_len(attempts)) {
    x <- tryCatch(
      suppressWarnings(getSymbols(symbol, src = "yahoo",
                                  from = from, to = to + 1,   # 'to' is exclusive
                                  auto.assign = FALSE, warnings = FALSE)),
      error = function(e) {
        message("Yahoo fetch failed for ", symbol, ": ", conditionMessage(e))
        NULL
      })
    if (!is.null(x) && NROW(x) > 0) return(x)
    Sys.sleep(1)                                  # brief pause before retrying
  }
  NULL
}

# Standardise any OHLCV object to the columns Open, High, Low, Close, Volume
# and handle missing / inconsistent data.
clean_ohlcv <- function(x, use_adjusted = TRUE) {
  if (is.null(x) || NROW(x) == 0) return(NULL)
  tryCatch({
    # Adjust Open/High/Low/Close for splits and dividends if requested
    if (use_adjusted && has.Ad(x)) {
      x <- tryCatch(adjustOHLC(x, use.Adjusted = TRUE), error = function(e) x)
    }
    vol <- if (has.Vo(x)) Vo(x) else xts(rep(0, NROW(x)), index(x))
    out <- cbind(Op(x), Hi(x), Lo(x), Cl(x), vol)
    colnames(out) <- c("Open", "High", "Low", "Close", "Volume")

    out <- out[!duplicated(index(out)), ]          # remove duplicate dates
    out <- na.locf(out, na.rm = FALSE)             # carry last value forward

    m   <- coredata(out)
    idx <- as.Date(index(out))
    keep <- !is.na(m[, "Close"])                   # drop rows with no close
    m <- m[keep, , drop = FALSE]
    idx <- idx[keep]
    for (col in c("Open", "High", "Low")) {        # fill gaps with the close
      bad <- is.na(m[, col])
      m[bad, col] <- m[bad, "Close"]
    }
    m[is.na(m[, "Volume"]), "Volume"] <- 0
    # Make sure High/Low really are the highest/lowest prices of the bar
    m[, "High"] <- pmax(m[, "High"], m[, "Open"], m[, "Close"])
    m[, "Low"]  <- pmin(m[, "Low"],  m[, "Open"], m[, "Close"])

    if (nrow(m) == 0) return(NULL)
    xts(m, order.by = idx)
  }, error = function(e) NULL)
}

# Second data source: a CSV file with Date, Open, High, Low, Close, Volume.
# Column names are matched loosely ("Adj Close", "close", "Price" ...).
read_csv_prices <- function(path) {
  raw <- read.csv(path, stringsAsFactors = FALSE, check.names = FALSE)
  nm  <- tolower(gsub("[^A-Za-z]", "", names(raw)))

  date_col <- match(c("date", "timestamp", "time"), nm)
  date_col <- date_col[!is.na(date_col)][1]
  if (is.na(date_col)) stop("The CSV needs a 'Date' column.")
  dates <- as.Date(raw[[date_col]],
                   tryFormats = c("%Y-%m-%d", "%m/%d/%Y", "%d/%m/%Y", "%Y/%m/%d"))

  pick <- function(keys) {                         # first matching column
    for (k in keys) {
      i <- match(k, nm)
      if (!is.na(i)) return(suppressWarnings(as.numeric(gsub(",", "", raw[[i]]))))
    }
    rep(NA_real_, nrow(raw))
  }
  close <- pick(c("close", "adjclose", "price", "last"))
  if (all(is.na(close))) stop("The CSV needs a 'Close' column.")

  m <- cbind(Open = pick("open"), High = pick("high"), Low = pick("low"),
             Close = close, Volume = pick(c("volume", "vol")))
  ok <- !is.na(dates)
  x  <- xts(m[ok, , drop = FALSE], order.by = dates[ok])
  clean_ohlcv(x, use_adjusted = FALSE)
}

parse_symbols <- function(txt) {
  s <- toupper(trimws(unlist(strsplit(txt %||% "", "[,;[:space:]]+"))))
  unique(s[nzchar(s)])
}

parse_weights <- function(txt, k) {
  v <- suppressWarnings(as.numeric(unlist(strsplit(txt %||% "", "[,;[:space:]]+"))))
  v <- v[!is.na(v)]
  if (length(v) == k && all(v >= 0) && sum(v) > 0) v / sum(v) else rep(1 / k, k)
}


# ==============================================================================
# STEP 2 (helpers): TIME FRAME CONVERSION
# ==============================================================================
# Daily data is aggregated into weekly or monthly OHLC bars with xts::to.period
to_timeframe <- function(x, tf) {
  out <- switch(tf,
                Daily   = x,
                Weekly  = to.period(x, period = "weeks",  name = NULL),
                Monthly = to.period(x, period = "months", name = NULL))
  out <- xts(coredata(out), order.by = as.Date(index(out)))
  colnames(out) <- c("Open", "High", "Low", "Close", "Volume")[seq_len(ncol(out))]
  out
}


# ==============================================================================
# STEP 3 (helpers): TECHNICAL INDICATORS
# ==============================================================================
# Indicators are calculated on the full history (including warm-up) so that
# their values are correct from the very first bar shown on the chart.
compute_indicators <- function(x, prm) {
  df <- data.frame(Date = as.Date(index(x)), coredata(x), row.names = NULL)
  n  <- nrow(df)
  na_vec <- rep(NA_real_, n)

  # Run an indicator only when there are enough bars, otherwise return NULL
  safe <- function(min_len, f) {
    if (n > min_len) tryCatch(f(), error = function(e) NULL) else NULL
  }
  ma_fun <- if (identical(prm$ma_type, "EMA")) TTR::EMA else TTR::SMA

  # Moving averages (short and long)
  df$MA_S <- safe(prm$ma_short, function() as.numeric(ma_fun(df$Close, n = prm$ma_short))) %||% na_vec
  df$MA_L <- safe(prm$ma_long,  function() as.numeric(ma_fun(df$Close, n = prm$ma_long)))  %||% na_vec

  # Bollinger Bands
  bb <- safe(prm$bb_n, function()
    TTR::BBands(as.matrix(df[, c("High", "Low", "Close")]), n = prm$bb_n, sd = prm$bb_sd))
  df$BB_dn   <- if (is.null(bb)) na_vec else as.numeric(bb[, "dn"])
  df$BB_mavg <- if (is.null(bb)) na_vec else as.numeric(bb[, "mavg"])
  df$BB_up   <- if (is.null(bb)) na_vec else as.numeric(bb[, "up"])

  # Relative Strength Index
  df$RSI <- safe(prm$rsi_n, function() as.numeric(TTR::RSI(df$Close, n = prm$rsi_n))) %||% na_vec

  # MACD (in price units) with signal line and histogram
  mc <- safe(prm$macd_slow + prm$macd_sig, function()
    TTR::MACD(df$Close, nFast = prm$macd_fast, nSlow = prm$macd_slow,
              nSig = prm$macd_sig, maType = "EMA", percent = FALSE))
  df$MACD      <- if (is.null(mc)) na_vec else as.numeric(mc[, "macd"])
  df$MACD_sig  <- if (is.null(mc)) na_vec else as.numeric(mc[, "signal"])
  df$MACD_hist <- df$MACD - df$MACD_sig

  # Bar direction (for candle colours) and trend state of the moving averages
  df$Direction <- ifelse(df$Close >= df$Open, "Up", "Down")
  df$Trend <- ifelse(df$MA_S > df$MA_L, "Bullish",
                     ifelse(df$MA_S < df$MA_L, "Bearish", NA))

  generate_signals(df, prm)
}


# ==============================================================================
# STEP 4 (helpers): TRADING RULES
# ==============================================================================
lag1 <- function(v) c(NA, v[-length(v)])

# TRUE on the bar where series a crosses above / below series b
crosses_above <- function(a, b) {
  if (length(b) == 1) b <- rep(b, length(a))
  out <- a > b & lag1(a) <= lag1(b)
  out[is.na(out)] <- FALSE
  out
}
crosses_below <- function(a, b) {
  if (length(b) == 1) b <- rep(b, length(a))
  out <- a < b & lag1(a) >= lag1(b)
  out[is.na(out)] <- FALSE
  out
}

# Trading rules. A signal is generated on the bar where the event happens:
#  * MA Crossover   : BUY when the short MA crosses above the long MA (golden
#                     cross), SELL when it crosses below (death cross).
#  * RSI Reversal   : BUY when RSI climbs back above the oversold level,
#                     SELL when RSI falls back below the overbought level.
#  * MACD Crossover : BUY when MACD crosses above its signal line, SELL below.
#  * MA + RSI Filter: BUY on a golden cross only if RSI is not overbought;
#                     SELL on a death cross or when RSI leaves overbought.
#  Every other bar is a HOLD. (The column "Trend" keeps the simpler state rule
#  from the assignment handout: short MA above long MA = bullish.)
generate_signals <- function(df, prm) {
  ma_buy   <- crosses_above(df$MA_S, df$MA_L)
  ma_sell  <- crosses_below(df$MA_S, df$MA_L)
  rsi_buy  <- crosses_above(df$RSI, prm$rsi_os)
  rsi_sell <- crosses_below(df$RSI, prm$rsi_ob)

  rules <- switch(prm$strategy,
    "MA Crossover"   = list(buy = ma_buy, sell = ma_sell),
    "RSI Reversal"   = list(buy = rsi_buy, sell = rsi_sell),
    "MACD Crossover" = list(buy  = crosses_above(df$MACD, df$MACD_sig),
                            sell = crosses_below(df$MACD, df$MACD_sig)),
    "MA Crossover + RSI Filter" = list(
      buy  = ma_buy & !is.na(df$RSI) & df$RSI < prm$rsi_ob,
      sell = ma_sell | rsi_sell)
  )
  df$Signal <- ifelse(rules$buy & !rules$sell, "Buy",
                      ifelse(rules$sell & !rules$buy, "Sell", "Hold"))
  df
}

# Simple long-only back-test: enter at the close of a BUY bar, exit at the
# close of a SELL bar. Returns the equity curve, trade list and summary.
run_backtest <- function(d) {
  n <- nrow(d)
  pos <- numeric(n)
  state <- 0
  entry_px <- NA_real_
  entry_dt <- d$Date[1]
  trades <- list()
  for (i in seq_len(n)) {
    if (d$Signal[i] == "Buy" && state == 0) {
      state <- 1; entry_px <- d$Close[i]; entry_dt <- d$Date[i]
    } else if (d$Signal[i] == "Sell" && state == 1) {
      state <- 0
      trades[[length(trades) + 1]] <- data.frame(
        Entry = entry_dt, EntryPrice = entry_px,
        Exit = d$Date[i], ExitPrice = d$Close[i], Status = "Closed")
    }
    pos[i] <- state
  }
  if (state == 1) {                                # trade still open at the end
    trades[[length(trades) + 1]] <- data.frame(
      Entry = entry_dt, EntryPrice = entry_px,
      Exit = d$Date[n], ExitPrice = d$Close[n], Status = "Open")
  }

  ret   <- c(0, diff(d$Close) / head(d$Close, -1))
  strat <- c(0, head(pos, -1) * ret[-1])           # yesterday's position x today's return
  curve <- data.frame(Date = d$Date,
                      Strategy = cumprod(1 + strat),
                      BuyHold  = d$Close / d$Close[1])

  tr <- if (length(trades)) do.call(rbind, trades) else NULL
  if (!is.null(tr)) tr$Return <- tr$ExitPrice / tr$EntryPrice - 1
  closed <- if (is.null(tr)) NULL else tr[tr$Status == "Closed", ]

  summary <- data.frame(
    Metric = c("Strategy return", "Buy & hold return", "Number of trades",
               "Win rate (closed trades)", "Time in market",
               "Strategy max drawdown"),
    Value = c(
      sprintf("%+.2f%%", 100 * (tail(curve$Strategy, 1) - 1)),
      sprintf("%+.2f%%", 100 * (tail(curve$BuyHold, 1) - 1)),
      as.character(if (is.null(tr)) 0 else nrow(tr)),
      if (is.null(closed) || nrow(closed) == 0) "n/a"
      else sprintf("%.0f%%", 100 * mean(closed$Return > 0)),
      sprintf("%.0f%%", 100 * mean(pos)),
      sprintf("%.2f%%", 100 * min(curve$Strategy / cummax(curve$Strategy) - 1))
    ))
  list(curve = curve, trades = tr, summary = summary)
}


# ==============================================================================
# STEP 2 + 3 + 4 (helpers): BUILDING THE CHART
# ==============================================================================
col_up   <- "#26a69a"
col_down <- "#ef5350"
col_buy  <- "#1e8449"
col_sell <- "#c0392b"

theme_dash <- theme_minimal(base_size = 12) +
  theme(legend.position = "top",
        legend.justification = "left",
        panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold", size = 15),
        plot.subtitle = element_text(colour = "grey35"))

fmt_short <- function(v) {
  a <- abs(v)
  ifelse(is.na(v), "",
  ifelse(a >= 1e9, sprintf("%.1fB", v / 1e9),
  ifelse(a >= 1e6, sprintf("%.1fM", v / 1e6),
  ifelse(a >= 1e3, sprintf("%.0fK", v / 1e3), sprintf("%.0f", v)))))
}

build_chart <- function(d, prm, chart_type, indicators, tf,
                        show_signals, show_hold, symbol) {
  indicators <- indicators %||% character(0)
  bar_width <- c(Daily = 0.7, Weekly = 4.5, Monthly = 20)[[tf]]
  # Shared date axis for every panel (small padding on each side)
  x_scale <- scale_x_date(expand = expansion(mult = 0.02))

  rng <- diff(range(c(d$Low, d$High), na.rm = TRUE))
  if (!is.finite(rng) || rng == 0) rng <- max(d$Close, na.rm = TRUE) * 0.05
  off <- 0.035 * rng                                # spacing for annotations
  col_vals <- c()                                   # legend colours in use

  # ---- Price panel: chart type chosen by the user -----------------------------
  p <- ggplot(d, aes(x = Date))

  # Bollinger band shading goes first so it sits behind the price
  if ("Bollinger Bands" %in% indicators) {
    p <- p + geom_ribbon(aes(ymin = BB_dn, ymax = BB_up),
                         fill = "#95a5a6", alpha = 0.15, na.rm = TRUE)
  }

  if (chart_type == "Line") {
    p <- p + geom_line(aes(y = Close, colour = "Close"), linewidth = 0.8)
    col_vals["Close"] <- "#1f3b57"
  } else if (chart_type == "Area") {
    area_floor <- min(d$Low, na.rm = TRUE) - off
    p <- p + geom_ribbon(aes(ymin = area_floor, ymax = Close),
                         fill = "#4a90c2", alpha = 0.25) +
             geom_line(aes(y = Close, colour = "Close"), linewidth = 0.8)
    col_vals["Close"] <- "#1f3b57"
  } else if (chart_type == "Candlestick") {
    p <- p + geom_segment(aes(xend = Date, y = Low, yend = High),
                          colour = "grey40", linewidth = 0.3) +
             geom_rect(aes(xmin = Date - bar_width / 2, xmax = Date + bar_width / 2,
                           ymin = pmin(Open, Close), ymax = pmax(Open, Close),
                           fill = Direction), colour = NA) +
             scale_fill_manual(values = c(Up = col_up, Down = col_down), guide = "none")
  } else {                                          # OHLC bars
    bar_cols <- ifelse(d$Direction == "Up", col_up, col_down)
    p <- p + geom_segment(aes(xend = Date, y = Low, yend = High),
                          colour = bar_cols, linewidth = 0.5) +
             geom_segment(aes(x = Date - bar_width / 2, xend = Date, y = Open, yend = Open),
                          colour = bar_cols, linewidth = 0.5) +
             geom_segment(aes(x = Date, xend = Date + bar_width / 2, y = Close, yend = Close),
                          colour = bar_cols, linewidth = 0.5)
  }

  # ---- STEP 3: overlay indicators as additional layers ------------------------
  if ("Moving Averages" %in% indicators) {
    lab_s <- paste0(prm$ma_type, " ", prm$ma_short)
    lab_l <- paste0(prm$ma_type, " ", prm$ma_long)
    p <- p + geom_line(aes(y = MA_S, colour = lab_s), linewidth = 0.7, na.rm = TRUE) +
             geom_line(aes(y = MA_L, colour = lab_l), linewidth = 0.7, na.rm = TRUE)
    col_vals[lab_s] <- "#f39c12"
    col_vals[lab_l] <- "#8e44ad"
  }
  if ("Bollinger Bands" %in% indicators) {
    lab_bb <- sprintf("Bollinger (%g, %g)", prm$bb_n, prm$bb_sd)
    p <- p + geom_line(aes(y = BB_up, colour = lab_bb), linetype = "dashed",
                       linewidth = 0.4, na.rm = TRUE) +
             geom_line(aes(y = BB_dn, colour = lab_bb), linetype = "dashed",
                       linewidth = 0.4, na.rm = TRUE)
    col_vals[lab_bb] <- "#7f8c8d"
  }

  # ---- STEP 4: annotate the bars with the trading signals ---------------------
  n_buy  <- sum(d$Signal == "Buy")
  n_sell <- sum(d$Signal == "Sell")
  if (isTRUE(show_hold)) {
    holds <- d[d$Signal == "Hold", ]
    if (nrow(holds)) {
      p <- p + geom_text(data = holds, aes(x = Date, y = Close), label = "H",
                         vjust = 1.8, size = 2.2, colour = "#5d6d7e")
    }
  }
  if (isTRUE(show_signals)) {
    buys  <- d[d$Signal == "Buy", ]
    sells <- d[d$Signal == "Sell", ]
    if (nrow(buys)) {
      p <- p + geom_point(data = buys, aes(x = Date, y = Low - off), shape = 24,
                          size = 3.2, fill = col_buy, colour = "white") +
               geom_text(data = buys, aes(x = Date, y = Low - 2.3 * off), label = "BUY",
                         colour = col_buy, size = 3, fontface = "bold")
    }
    if (nrow(sells)) {
      p <- p + geom_point(data = sells, aes(x = Date, y = High + off), shape = 25,
                          size = 3.2, fill = col_sell, colour = "white") +
               geom_text(data = sells, aes(x = Date, y = High + 2.3 * off), label = "SELL",
                         colour = col_sell, size = 3, fontface = "bold")
    }
  }

  if (length(col_vals)) p <- p + scale_colour_manual(values = col_vals, name = NULL)
  p <- p + x_scale +
    expand_limits(y = c(min(d$Low, na.rm = TRUE) - 3 * off,
                        max(d$High, na.rm = TRUE) + 3 * off)) +
    labs(title = sprintf("%s  |  %s %s chart", symbol, tf, chart_type),
         subtitle = sprintf("Rule: %s   |   %d BUY and %d SELL signals in range",
                            prm$strategy, n_buy, n_sell),
         x = NULL, y = "Price") +
    theme_dash

  plots <- list(p)

  # ---- Lower panels (each can be switched on/off) -----------------------------
  if ("Volume" %in% indicators) {
    plots[[length(plots) + 1]] <- ggplot(d, aes(x = Date, y = Volume, fill = Direction)) +
      geom_col(width = bar_width) +
      scale_fill_manual(values = c(Up = col_up, Down = col_down), guide = "none") +
      scale_y_continuous(labels = fmt_short) +
      x_scale + labs(x = NULL, y = "Volume") + theme_dash
  }
  if ("RSI" %in% indicators) {
    plots[[length(plots) + 1]] <- ggplot(d, aes(x = Date, y = RSI)) +
      annotate("rect", xmin = min(d$Date), xmax = max(d$Date), ymin = prm$rsi_ob, ymax = 100,
               fill = col_sell, alpha = 0.07) +
      annotate("rect", xmin = min(d$Date), xmax = max(d$Date), ymin = 0, ymax = prm$rsi_os,
               fill = col_buy, alpha = 0.07) +
      geom_hline(yintercept = c(prm$rsi_os, prm$rsi_ob), linetype = "dashed",
                 colour = c(col_buy, col_sell), linewidth = 0.4) +
      geom_hline(yintercept = 50, linetype = "dotted", colour = "grey60") +
      geom_line(colour = "#6c3483", linewidth = 0.7, na.rm = TRUE) +
      scale_y_continuous(limits = c(0, 100), breaks = c(prm$rsi_os, 50, prm$rsi_ob)) +
      x_scale + labs(x = NULL, y = sprintf("RSI (%g)", prm$rsi_n)) + theme_dash
  }
  if ("MACD" %in% indicators) {
    plots[[length(plots) + 1]] <- ggplot(d, aes(x = Date)) +
      geom_hline(yintercept = 0, colour = "grey60") +
      geom_col(aes(y = MACD_hist, fill = MACD_hist >= 0), width = bar_width, na.rm = TRUE) +
      scale_fill_manual(values = c(`TRUE` = col_up, `FALSE` = col_down), guide = "none") +
      geom_line(aes(y = MACD, colour = "MACD"), linewidth = 0.7, na.rm = TRUE) +
      geom_line(aes(y = MACD_sig, colour = "Signal"), linewidth = 0.7, na.rm = TRUE) +
      scale_colour_manual(values = c(MACD = "#2471a3", Signal = "#e67e22"), name = NULL) +
      x_scale +
      labs(x = NULL, y = sprintf("MACD (%g,%g,%g)", prm$macd_fast, prm$macd_slow, prm$macd_sig)) +
      theme_dash
  }

  # Only the bottom panel shows the date labels
  k <- length(plots)
  if (k > 1) {
    for (i in seq_len(k - 1)) {
      plots[[i]] <- plots[[i]] + theme(axis.text.x = element_blank())
    }
  }
  if (k == 1) return(plots[[1]])
  wrap_plots(plots, ncol = 1, heights = c(3.2, rep(1.1, k - 1)))
}


# ==============================================================================
# STEP 2: SHINY APP - USER INTERFACE
# ==============================================================================
app_css <- "
  body { background: #f4f6f9; }
  .app-title { font-weight: 700; color: #1f3b57; }
  .app-title span { display: block; font-size: 14px; font-weight: 400; color: #6b7785; margin-top: 4px; }
  .well { background: #ffffff; border: 1px solid #e1e5ea; box-shadow: none; }
  .well h4 { color: #1f3b57; font-weight: 700; margin-top: 4px; }
  .kpi { background: #fff; border: 1px solid #e1e5ea; border-radius: 8px;
         padding: 12px 14px; margin-bottom: 14px; min-height: 92px; }
  .kpi-label { font-size: 12px; color: #6b7785; text-transform: uppercase; letter-spacing: .04em; }
  .kpi-value { font-size: 22px; font-weight: 700; color: #1f3b57; margin-top: 2px; }
  .kpi-sub { font-size: 13px; color: #6b7785; }
  .kpi-sub.up { color: #1e8449; } .kpi-sub.down { color: #c0392b; }
  .rule-box { background: #eef4fa; border-left: 4px solid #2471a3; padding: 10px 14px;
              margin: 12px 0; border-radius: 4px; }
  .tab-content { background: #fff; border: 1px solid #e1e5ea; border-top: none; padding: 14px; }
  .form-group { margin-bottom: 10px; }
"

ui <- fluidPage(
  tags$head(tags$style(HTML(app_css))),
  titlePanel(
    title = div(class = "app-title", "Portfolio Technical Analysis Dashboard",
                span("BDA400 - Assignment 6 - Keyur Amin")),
    windowTitle = "Portfolio Dashboard - Keyur Amin"),

  sidebarLayout(
    sidebarPanel(
      width = 3,

      # --- Data inputs ---------------------------------------------------------
      h4("1. Data"),
      radioButtons("source", "Data source:", c("Yahoo Finance", "Upload CSV"), inline = TRUE),
      conditionalPanel(
        "input.source == 'Yahoo Finance'",
        textInput("tickers", "Portfolio tickers (comma-separated):", default_portfolio)),
      conditionalPanel(
        "input.source == 'Upload CSV'",
        fileInput("csv_file", "CSV with Date, Open, High, Low, Close, Volume:",
                  accept = ".csv")),
      textInput("weights", "Portfolio weights (optional, e.g. 40,30,20,10):", ""),
      checkboxInput("adjusted", "Adjust prices for splits and dividends", TRUE),
      actionButton("load", "Load / refresh data", class = "btn-primary", width = "100%"),
      hr(),

      # --- Interactive widgets for the chart (Step 2) --------------------------
      h4("2. Chart"),
      selectInput("chart_symbol", "Stock to chart:", choices = stock_symbol),
      dateRangeInput("date_range", "Select Date Range:",
                     start = start_date, end = end_date, max = Sys.Date()),
      selectInput("time_frame", "Select Time Frame:",
                  choices = c("Daily", "Weekly", "Monthly")),
      radioButtons("chart_type", "Chart type:",
                   c("Candlestick", "Line", "Area", "OHLC Bars"), inline = TRUE),
      hr(),

      # --- Indicator toggles and settings (Step 3) -----------------------------
      h4("3. Technical indicators"),
      checkboxGroupInput("technical_indicators", "Turn each overlay on / off:",
                         choices = c("Moving Averages", "Bollinger Bands",
                                     "Volume", "RSI", "MACD"),
                         selected = c("Moving Averages", "Volume", "RSI", "MACD")),
      fluidRow(
        column(4, selectInput("ma_type", "MA type", c("SMA", "EMA"))),
        column(4, numericInput("ma_short", "Short MA", 20, min = 2, max = 200, step = 1)),
        column(4, numericInput("ma_long", "Long MA", 50, min = 3, max = 400, step = 1))),
      fluidRow(
        column(6, numericInput("bb_n", "BB period", 20, min = 5, max = 100, step = 1)),
        column(6, numericInput("bb_sd", "BB std. dev.", 2, min = 0.5, max = 4, step = 0.5))),
      fluidRow(
        column(4, numericInput("rsi_n", "RSI period", 14, min = 2, max = 50, step = 1)),
        column(4, numericInput("rsi_os", "Oversold", 30, min = 5, max = 50, step = 1)),
        column(4, numericInput("rsi_ob", "Overbought", 70, min = 50, max = 95, step = 1))),
      fluidRow(
        column(4, numericInput("macd_fast", "MACD fast", 12, min = 2, max = 50, step = 1)),
        column(4, numericInput("macd_slow", "MACD slow", 26, min = 5, max = 100, step = 1)),
        column(4, numericInput("macd_sig", "Signal", 9, min = 2, max = 50, step = 1))),
      hr(),

      # --- Trading rules (Step 4) ----------------------------------------------
      h4("4. Trading rules"),
      selectInput("strategy", "Trading rule:", choices = strategies),
      checkboxInput("show_signals", "Annotate BUY / SELL bars", TRUE),
      checkboxInput("show_hold", "Also label HOLD bars", FALSE)
    ),

    mainPanel(
      width = 9,
      uiOutput("kpis"),
      uiOutput("rule_text"),
      tabsetPanel(
        type = "tabs",
        tabPanel("Chart", plotOutput("stock_chart", height = "auto")),
        tabPanel("Signals & Back-test",
                 fluidRow(
                   column(4, h4("Back-test summary"), tableOutput("bt_summary")),
                   column(8, plotOutput("equity_plot", height = "300px"))),
                 h4("Signal log"), tableOutput("signal_table"),
                 h4("Trades"), tableOutput("trade_table")),
        tabPanel("Portfolio",
                 plotOutput("portfolio_plot", height = "420px"),
                 h4("Portfolio summary"), tableOutput("portfolio_table")),
        tabPanel("Data",
                 downloadButton("download_data", "Download prices, indicators and signals (CSV)"),
                 br(), br(),
                 tableOutput("data_table"))
      )
    )
  )
)


# ==============================================================================
# STEP 2 - 4: SHINY APP - SERVER LOGIC
# ==============================================================================
server <- function(input, output, session) {

  # ---- Step 1: fetch data (on start, on "Load", or when the dates change) -----
  date_range_d <- debounce(reactive(input$date_range), 800)

  raw_data <- eventReactive(list(input$load, date_range_d()), {
    dr <- date_range_d()
    validate(need(length(dr) == 2 && !any(is.na(dr)) && dr[1] < dr[2],
                  "Please choose a valid date range (start before end)."))
    from <- as.Date(dr[1]) - warmup_days
    to   <- as.Date(dr[2])

    if (input$source == "Yahoo Finance") {
      syms <- parse_symbols(input$tickers)
      validate(need(length(syms) > 0, "Enter at least one ticker symbol."))
      res <- list()
      withProgress(message = "Fetching data from Yahoo Finance", value = 0, {
        for (s in syms) {
          incProgress(1 / length(syms), detail = s)
          res[s] <- list(clean_ohlcv(fetch_yahoo(s, from, to), input$adjusted))
        }
      })
    } else {
      validate(need(!is.null(input$csv_file), "Upload a CSV file to continue."))
      nm  <- toupper(tools::file_path_sans_ext(input$csv_file$name))
      res <- list()
      res[nm] <- list(tryCatch(read_csv_prices(input$csv_file$datapath),
                               error = function(e) {
                                 showNotification(conditionMessage(e), type = "error")
                                 NULL
                               }))
    }

    failed <- names(res)[vapply(res, is.null, logical(1))]
    if (length(failed)) {
      showNotification(paste("Could not load:", paste(failed, collapse = ", "),
                             "- check the symbol or your internet connection."),
                       type = "warning", duration = 8)
    }
    res <- res[!vapply(res, is.null, logical(1))]
    validate(need(length(res) > 0,
                  "No data could be loaded. Check the ticker symbols or try the CSV source."))
    res
  }, ignoreNULL = FALSE)

  # Keep the "Stock to chart" list in sync with the loaded symbols
  observeEvent(raw_data(), {
    syms <- names(raw_data())
    cur  <- isolate(input$chart_symbol)
    updateSelectInput(session, "chart_symbol", choices = syms,
                      selected = if (!is.null(cur) && cur %in% syms) cur else syms[1])
  })

  # ---- User-defined indicator / rule parameters -------------------------------
  params <- reactive({
    nums <- c(input$ma_short, input$ma_long, input$bb_n, input$bb_sd, input$rsi_n,
              input$rsi_os, input$rsi_ob, input$macd_fast, input$macd_slow, input$macd_sig)
    validate(
      need(length(nums) == 10 && all(!is.na(nums)), "Please fill in every indicator setting."),
      need(input$ma_short < input$ma_long, "The short MA must be shorter than the long MA."),
      need(input$macd_fast < input$macd_slow, "MACD fast must be smaller than MACD slow."),
      need(input$rsi_os < input$rsi_ob, "RSI oversold must be below overbought."))
    list(ma_type = input$ma_type,
         ma_short = round(input$ma_short), ma_long = round(input$ma_long),
         bb_n = round(input$bb_n), bb_sd = input$bb_sd,
         rsi_n = round(input$rsi_n), rsi_os = input$rsi_os, rsi_ob = input$rsi_ob,
         macd_fast = round(input$macd_fast), macd_slow = round(input$macd_slow),
         macd_sig = round(input$macd_sig),
         strategy = input$strategy)
  })

  # ---- Time frame + indicators + signals for every symbol ---------------------
  processed <- reactive({
    prm <- params()
    lapply(raw_data(), function(x) compute_indicators(to_timeframe(x, input$time_frame), prm))
  })

  # Filter data based on the selected date range
  in_window <- function(d) {
    dr <- date_range_d()
    d[d$Date >= as.Date(dr[1]) & d$Date <= as.Date(dr[2]), , drop = FALSE]
  }

  filtered_data <- reactive({
    req(input$chart_symbol)
    d <- processed()[[input$chart_symbol]]
    validate(need(!is.null(d), "Loading data..."))
    w <- in_window(d)
    validate(need(nrow(w) >= 2, "Not enough data in the selected date range / time frame."))
    w
  })

  # ---- Key figures above the chart --------------------------------------------
  kpi <- function(label, value, sub, cls = "") {
    column(3, div(class = "kpi",
                  div(class = "kpi-label", label),
                  div(class = "kpi-value", value),
                  div(class = paste("kpi-sub", cls), sub)))
  }

  output$kpis <- renderUI({
    d <- filtered_data()
    n <- nrow(d)
    last <- d[n, ]
    chg  <- last$Close / d$Close[n - 1] - 1
    ret  <- last$Close / d$Close[1] - 1
    ev   <- d[d$Signal != "Hold", ]
    sig_val <- if (nrow(ev)) toupper(tail(ev$Signal, 1)) else "HOLD"
    sig_sub <- if (nrow(ev)) paste("on", format(tail(ev$Date, 1), "%b %d, %Y")) else "no signal in range"
    sig_cls <- if (sig_val == "BUY") "up" else if (sig_val == "SELL") "down" else ""
    trend <- if (is.na(last$Trend)) "n/a" else last$Trend
    fluidRow(
      kpi(paste(input$chart_symbol, "last close"), sprintf("$%.2f", last$Close),
          sprintf("%+.2f%% vs previous bar", 100 * chg), if (chg >= 0) "up" else "down"),
      kpi("Return in range", sprintf("%+.2f%%", 100 * ret),
          paste(format(d$Date[1], "%b %d, %Y"), "to", format(last$Date, "%b %d, %Y")),
          if (ret >= 0) "up" else "down"),
      kpi("Latest signal", sig_val, sig_sub, sig_cls),
      kpi("MA trend", trend, sprintf("%s %g vs %s %g", input$ma_type, params()$ma_short,
                                     input$ma_type, params()$ma_long),
          if (trend == "Bullish") "up" else if (trend == "Bearish") "down" else "")
    )
  })

  # Plain-language description of the active trading rule
  output$rule_text <- renderUI({
    prm <- params()
    txt <- switch(prm$strategy,
      "MA Crossover" = sprintf(
        "BUY when the %s(%g) crosses above the %s(%g); SELL when it crosses below; otherwise HOLD.",
        prm$ma_type, prm$ma_short, prm$ma_type, prm$ma_long),
      "RSI Reversal" = sprintf(
        "BUY when RSI(%g) rises back above %g (leaving oversold); SELL when it falls back below %g (leaving overbought); otherwise HOLD.",
        prm$rsi_n, prm$rsi_os, prm$rsi_ob),
      "MACD Crossover" = sprintf(
        "BUY when MACD(%g,%g) crosses above its %g-period signal line; SELL when it crosses below; otherwise HOLD.",
        prm$macd_fast, prm$macd_slow, prm$macd_sig),
      "MA Crossover + RSI Filter" = sprintf(
        "BUY on a %s(%g)/%s(%g) golden cross only if RSI(%g) is below %g; SELL on a death cross or when RSI falls back below %g; otherwise HOLD.",
        prm$ma_type, prm$ma_short, prm$ma_type, prm$ma_long, prm$rsi_n, prm$rsi_ob, prm$rsi_ob))
    div(class = "rule-box", strong("Active trading rule: "), txt)
  })

  # ---- Step 2-4: main chart (price + overlays + signal annotations) ----------
  output$stock_chart <- renderPlot({
    build_chart(filtered_data(), params(), input$chart_type, input$technical_indicators,
                input$time_frame, input$show_signals, input$show_hold, input$chart_symbol)
  }, height = function() {
    430 + 160 * sum(c("Volume", "RSI", "MACD") %in% input$technical_indicators)
  }, res = 96)

  # ---- Signals & back-test tab ------------------------------------------------
  backtest <- reactive(run_backtest(filtered_data()))

  output$bt_summary <- renderTable(backtest()$summary, colnames = FALSE)

  output$equity_plot <- renderPlot({
    cv <- backtest()$curve
    long <- data.frame(Date = rep(cv$Date, 2),
                       Series = rep(c("Trading rule", "Buy & hold"), each = nrow(cv)),
                       Value = c(cv$Strategy, cv$BuyHold))
    ggplot(long, aes(Date, Value, colour = Series)) +
      geom_hline(yintercept = 1, linetype = "dotted", colour = "grey50") +
      geom_line(linewidth = 0.9) +
      scale_colour_manual(values = c("Trading rule" = "#2471a3", "Buy & hold" = "#95a5a6"),
                          name = NULL) +
      scale_y_continuous(labels = function(v) sprintf("%+.0f%%", 100 * (v - 1))) +
      labs(title = "Growth of the trading rule vs buy & hold", x = NULL, y = NULL) +
      theme_dash
  }, res = 96)

  output$signal_table <- renderTable({
    d  <- filtered_data()
    ev <- d[d$Signal != "Hold", c("Date", "Signal", "Close", "MA_S", "MA_L", "RSI", "MACD", "MACD_sig")]
    validate(need(nrow(ev) > 0, "No BUY or SELL signals in this range with the current rule."))
    ev$Date <- format(ev$Date, "%Y-%m-%d")
    names(ev) <- c("Date", "Signal", "Close",
                   paste(input$ma_type, params()$ma_short), paste(input$ma_type, params()$ma_long),
                   "RSI", "MACD", "MACD signal")
    ev[order(ev$Date, decreasing = TRUE), ]
  }, digits = 2)

  output$trade_table <- renderTable({
    tr <- backtest()$trades
    validate(need(!is.null(tr), "No completed or open trades in this range."))
    data.frame(Entry = format(tr$Entry, "%Y-%m-%d"),
               `Entry price` = sprintf("%.2f", tr$EntryPrice),
               Exit = format(tr$Exit, "%Y-%m-%d"),
               `Exit price` = sprintf("%.2f", tr$ExitPrice),
               Return = sprintf("%+.2f%%", 100 * tr$Return),
               Status = tr$Status, check.names = FALSE)
  })

  # ---- Portfolio tab ----------------------------------------------------------
  portfolio_windows <- reactive({
    ws <- lapply(processed(), in_window)
    ws <- ws[vapply(ws, nrow, integer(1)) >= 2]
    validate(need(length(ws) > 0, "Not enough data in the selected range."))
    ws
  })
  port_weights <- reactive(parse_weights(input$weights, length(portfolio_windows())))

  output$portfolio_plot <- renderPlot({
    ws <- portfolio_windows()
    series <- lapply(ws, function(d) xts(d$Close, order.by = d$Date))
    m <- do.call(merge, series)
    colnames(m) <- names(ws)
    m <- na.locf(m, na.rm = FALSE)
    m <- m[complete.cases(coredata(m)), ]
    validate(need(nrow(m) >= 2, "The portfolio symbols have no overlapping dates."))
    norm <- sweep(coredata(m), 2, coredata(m)[1, ], "/") * 100   # rebased to 100
    port <- as.numeric(norm %*% port_weights())
    dates <- as.Date(index(m))
    stocks <- data.frame(Date = rep(dates, ncol(norm)),
                         Series = rep(colnames(norm), each = nrow(norm)),
                         Value = as.vector(norm))
    ggplot() +
      geom_hline(yintercept = 100, linetype = "dotted", colour = "grey50") +
      geom_line(data = stocks, aes(Date, Value, colour = Series), linewidth = 0.6, alpha = 0.85) +
      geom_line(data = data.frame(Date = dates, Value = port),
                aes(Date, Value), colour = "black", linewidth = 1.3) +
      labs(title = "Portfolio performance (rebased to 100)",
           subtitle = sprintf("Black line = weighted portfolio  (weights: %s)",
                              paste0(names(ws), " ", round(100 * port_weights()), "%", collapse = ", ")),
           x = NULL, y = "Value", colour = NULL) +
      theme_dash
  }, res = 96)

  output$portfolio_table <- renderTable({
    ws  <- portfolio_windows()
    w   <- port_weights()
    ppy <- periods_per_year[[input$time_frame]]
    rows <- lapply(seq_along(ws), function(i) {
      d  <- ws[[i]]
      r  <- diff(log(d$Close))
      ev <- d[d$Signal != "Hold", ]
      data.frame(
        Symbol = names(ws)[i],
        Weight = sprintf("%.0f%%", 100 * w[i]),
        `Last close` = sprintf("%.2f", tail(d$Close, 1)),
        `Return in range` = sprintf("%+.2f%%", 100 * (tail(d$Close, 1) / d$Close[1] - 1)),
        `Annual volatility` = if (length(r) > 1) sprintf("%.1f%%", 100 * sd(r) * sqrt(ppy)) else "n/a",
        `Max drawdown` = sprintf("%.1f%%", 100 * min(d$Close / cummax(d$Close) - 1)),
        `MA trend` = ifelse(is.na(tail(d$Trend, 1)), "n/a", tail(d$Trend, 1)),
        `Latest signal` = if (nrow(ev)) paste(toupper(tail(ev$Signal, 1)),
                                              format(tail(ev$Date, 1), "%Y-%m-%d")) else "HOLD",
        check.names = FALSE)
    })
    do.call(rbind, rows)
  })

  # ---- Data tab ---------------------------------------------------------------
  output$data_table <- renderTable({
    d <- filtered_data()
    d <- d[rev(seq_len(nrow(d))), c("Date", "Open", "High", "Low", "Close", "Volume",
                                    "MA_S", "MA_L", "RSI", "MACD", "MACD_sig", "Signal")]
    d$Date <- format(d$Date, "%Y-%m-%d")
    d$Volume <- fmt_short(d$Volume)
    head(d, 30)
  }, digits = 2, caption = "Most recent 30 bars (download the CSV for all rows)",
     caption.placement = "top")

  output$download_data <- downloadHandler(
    filename = function() sprintf("%s_%s_signals.csv", input$chart_symbol, input$time_frame),
    content  = function(file) write.csv(filtered_data(), file, row.names = FALSE)
  )
}


# ==============================================================================
# RUN THE APP
# ==============================================================================
shinyApp(ui, server)
