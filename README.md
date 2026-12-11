# Technical Analysis using R: Visualization Phase

**BDA400: Data Science Tools and Techniques, Assignment 6 (Part 3 of 3)**

| | |
|---|---|
| **Student** | Keyur Amin |
| **Assignment** | Assignment 6: Technical Analysis using R, Visualization Phase |
| **Repository** | https://github.com/keyurkamleshamin-ship-it/KeyurAmin_BDA400_A06 |

---

## Project description

This project is an interactive **portfolio dashboard built with R Shiny**. It downloads historical stock prices from **Yahoo Finance** with `quantmod`, charts them with `ggplot2`, overlays technical indicators, and applies trading rules that mark each bar as **BUY**, **SELL** or **HOLD**.

### Features

| Area | What the dashboard does |
|---|---|
| **Data collection** | Loads several tickers (default `AAPL, MSFT, GOOGL, AMZN`) from Yahoo Finance and retries once if a download fails. You can also upload a **CSV** as a second data source. Prices can be adjusted for splits and dividends. Missing values, duplicate dates and bad High/Low values are cleaned up. Symbols that fail to load are reported to the user. |
| **Visualization** | Date-range picker, **Daily / Weekly / Monthly** time frame, and four chart types: **Candlestick, Line, Area, OHLC bars**. KPI cards show the last close, the return over the range, the latest signal and the MA trend. |
| **Technical indicators** | **Moving Averages** (SMA or EMA), **Bollinger Bands**, **Volume**, **RSI** and **MACD**. Each one has its own on/off switch and its own settings. RSI, MACD and Volume appear as panels under the price chart and share its date axis. |
| **Trading rules** | Four rules to choose from: **MA Crossover**, **RSI Reversal**, **MACD Crossover**, and **MA Crossover + RSI Filter**. BUY and SELL bars are marked on the chart with green and red arrows and labels, and HOLD bars can be labelled too. |
| **Analysis** | Signal log, a long-only **back-test** compared with buy-and-hold (return, trade count, win rate, drawdown), a list of trades, a weighted **portfolio performance** chart and summary table, and a CSV download of the prices, indicators and signals. |

## How to run

1. Install R (version 4.1 or later) and, if you like, RStudio.
2. Open `app.R` in RStudio and click **Run App**. You can also run this from the R console:
   ```r
   shiny::runApp("path/to/KeyurAmin_BDA400_A06")
   ```
   Any missing packages (`shiny`, `ggplot2`, `quantmod`, `patchwork`) are installed automatically the first time the app runs.
3. Enter your tickers, then click **Load / refresh data**. After that, try the chart types, indicator switches and trading rules.

## Code organization (`app.R`)

The script is split into sections that follow the assignment steps:

| Section | Assignment step |
|---|---|
| `STEP 1: DATA COLLECTION AND SETUP` | Packages, data source, fetching and cleaning the data (`fetch_yahoo`, `clean_ohlcv`, `read_csv_prices`) |
| `STEP 2 (helpers): TIME FRAME CONVERSION` | Daily → Weekly / Monthly bars |
| `STEP 3 (helpers): TECHNICAL INDICATORS` | MA, Bollinger Bands, RSI, MACD (`compute_indicators`) |
| `STEP 4 (helpers): TRADING RULES` | Crossover detection, rules, back-test (`generate_signals`, `run_backtest`) |
| `STEP 2 + 3 + 4 (helpers): BUILDING THE CHART` | Chart types, indicator layers, signal annotations (`build_chart`) |
| `STEP 2: SHINY APP - USER INTERFACE` | `ui`: interactive widgets |
| `STEP 2 - 4: SHINY APP - SERVER LOGIC` | `server`: reactive data, chart, tables |

## Trading rules

| Rule | BUY | SELL |
|---|---|---|
| MA Crossover | Short MA crosses **above** the long MA (golden cross) | Short MA crosses **below** the long MA (death cross) |
| RSI Reversal | RSI rises back above the oversold level | RSI falls back below the overbought level |
| MACD Crossover | MACD crosses above its signal line | MACD crosses below its signal line |
| MA + RSI Filter | Golden cross, but only when RSI is not overbought | Death cross, or RSI leaves overbought |

Every other bar is **HOLD**. All periods and thresholds can be changed in the sidebar. Signals are worked out on the full price history, including the extra warm-up data, so the indicators are already correct on the first bar of the chosen date range.

> *For learning purposes only. This is not investment advice.*
