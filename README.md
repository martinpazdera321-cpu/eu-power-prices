# eu-power-prices

A small Scala 3 command-line tool that fetches **European day-ahead electricity prices** for several bidding zones **in parallel** and turns them into signals that matter for trading and flexibility (batteries, flexible loads).

Data: [Energy-Charts API](https://api.energy-charts.info/) by Fraunhofer ISE (CC BY 4.0). No API key needed.

## What it does

For Czechia, Germany/Luxembourg, Austria and Poland:

- **Average, cheapest and highest** 15-minute price of the day
- **Cheapest 3-hour window**, e.g. the best time to charge a battery or run a flexible load
- **Negative-price slots**, a signal of renewable oversupply
- **Cross-zone spread**: the price gap between the most expensive and the cheapest zone
- **Battery trading simulator**: the most profitable charge/discharge plan for a 1 MWh / 0.5 MW battery, including round-trip losses and wear cost, plus the best zone to run it in
- **Hourly price chart** in the terminal, with the battery's charge/sell decisions next to each hour
- **Fundamental price model**: explains prices from residual load (a merit-order curve), tested honestly against naive guesses, and shows when the market traded above or below its fundamentals
- **History collector**: saves prices together with what drives them (load, residual load, solar, wind) for every 15-minute slot, as CSV files in `data/`

## Example output

```
== Czechia (CZ) ==
  Average:              487,08 EUR/MWh
  Cheapest slot:        257,00 EUR/MWh at 23:45
  Highest slot:         801,95 EUR/MWh at 17:00
  Negative-price slots: 0
  Cheapest 3h window:   02:00-05:00 (avg 273,27 EUR/MWh)

== Poland (PL) ==
  Average:              461,91 EUR/MWh
  Cheapest slot:        140,04 EUR/MWh at 23:45
  Highest slot:         777,32 EUR/MWh at 17:00
  Negative-price slots: 0
  Cheapest 3h window:   02:45-05:45 (avg 181,45 EUR/MWh)

Spread: 28,59 EUR/MWh (most expensive AT, cheapest PL)
Fetched 4 zones in parallel in 738 ms
```

## The system: a daily trading pipeline

One command runs everything, and the daemon repeats it every day without you:

```bash
scala run . -- daily            # run the whole pipeline once
scala run . -- daemon           # run now, then every day at 10:30 (Prague), until Ctrl-C
scala run . -- backtest         # replay the last 90 days to see what the strategy would have earned
scala run . -- dashboard        # charts page from the saved data, no downloads
```

Every daily run also writes **`reports/dashboard.html`**: one self-contained page (double-click to open, works offline) with
- **Tomorrow:** each method's 15-minute price forecast per zone, the real prices once published, and the battery plan as a charge/sell strip under the chart.
- **Track record:** cumulative battery profit per method over the last 30 days against perfect foresight, the share of the possible profit each method kept, and the risk table.
- **Merit order:** every hour of the last 60 days (residual load vs price) with the fitted curve the forecasts use.

Hover any chart for values; every chart has a table view. Light and dark mode follow the computer's setting. Each method keeps one colour everywhere (naive blue, weather orange, official green, perfect weather yellow; real prices in black/white).

```
INGEST -> STORE -> INPUTS -> FORECAST -> STRATEGY -> EVALUATE -> REPORT
```

| Stage | What it does | File |
|---|---|---|
| Ingest | Downloads the latest prices, load and generation, and tomorrow's prices once the auction result is out (~13:00) | `History.scala`, `Api.scala` |
| Store | Keeps the history as one CSV per zone in `data/` | `Store.scala` |
| Inputs | Official day-ahead forecasts of load, solar and wind (TSOs via Energy-Charts) | `Forecast.scala` |
| Forecast | Tomorrow's prices per zone, by every method: **naive** (same as today) and **fundamental** (merit-order curve x forecast residual load) | `Forecast.scala`, `Fundamentals.scala` |
| Strategy | A battery charge/sell plan for tomorrow, made on the best available forecast | `Battery.scala` |
| Evaluate | Logs every forecast made **before the 12:00 auction deadline** to `data/forecasts.csv`, and scores it once the real prices are out | `TrackRecord.scala` |
| Report | Prints the result and saves it to `reports/YYYY-MM-DD.txt` | `Report.scala`, `Pipeline.scala` |

Each stage only talks to the next through plain data (prices, slots, plans), so any stage can be replaced on its own: a new forecasting method is one more function in `Forecast`, a database can replace the CSV store, another strategy can replace the battery.

### How it's scored

A forecast's average error says little about money. What counts is the decision made on it, so every forecast is judged by the **battery plan it leads to**:

- the plan is made on the forecast, then paid at the **real** prices;
- that's compared with the best plan possible with perfect foresight of the real prices;
- **capture** = earned / possible. 100% means the forecast was as good as knowing the future.

Only forecasts made before 12:00 the day before count (that's when the day-ahead auction closes); later runs still report, but aren't logged.

### Forecast methods

| Method | How | Runs live |
|---|---|---|
| `naive` | Tomorrow = today, slot by slot | Always |
| `weather` | Our own forecast: weather -> MW of demand, solar and wind -> residual load -> merit-order curve -> price | Always (Open-Meteo is reliable) |
| `official` | Merit-order curve x the TSOs' official forecasts | Only when all of them are published (often not) |

Every morning the system backtests the last 30 days and **each zone plans its battery on the method that earned the most there**. The report shows that ranking.

### Backtest results (last 90 days, 1 MWh / 0.5 MW battery)

Share of the perfect-foresight profit actually earned:

| Zone | Naive | Weather (live) | Ceiling: perfect weather |
|---|---|---|---|
| CZ | 65% | **68%** | 74% |
| DE-LU | 75% | **78%** | 79% |
| AT | **63%** | 59% | 66% |
| PL | 56% | **65%** | 71% |

- The weather forecaster beats naive in CZ, DE and PL. In Germany it's within 1 point of the ceiling. In Poland it earns about 1,870 EUR more over 90 days and halves the losing days.
- Austria is the exception: its prices follow hydro and imports more than local weather, so naive wins there, and the daily ranking picks naive for AT on its own.
- "Ceiling: perfect weather" is given the real residual load: what a perfect weather forecast would be worth. The remaining gap tells you how much better weather inputs could still add.

### Mix and the significance test (`Combine.scala`, `Significance.scala`)

**Mix** is a weighted average of naive, weather and (since Dec 6) LEAR. Each counts in proportion to 1 / error² over its previous 14 days (Bates & Granger), using only days before the one being forecast. Naive knows the day's shape, weather knows tomorrow's wind and sun; their mistakes partly cancel.

**Is the difference real?** The Diebold-Mariano test takes the daily difference between two methods (battery profit, or price error), and asks whether its average is far enough from zero to rule out luck. It uses Newey-West variance (good and bad days come in streaks) and the Harvey-Leybourne-Newbold small-sample correction (Student's t). p < 0.05 = real.

90-day backtest (to Dec 5 2026), battery profit per day:

| Zone | weather vs naive | mix vs naive | mix vs weather | mix capture |
|---|---|---|---|---|
| CZ | +5.8 € (p 0.20, could be luck) | +15.3 € (p < 0.001) | +9.5 € (p 0.004) | 74% |
| DE-LU | +6.1 € (p 0.13, could be luck) | +13.3 € (p < 0.001) | +7.2 € (p 0.004) | 83% |
| AT | −4.4 € (p 0.26, could be luck) | +8.1 € (p 0.001) | +12.5 € (p < 0.001) | 67% |
| PL | +22.6 € (p < 0.001) | +29.6 € (p < 0.001) | +7.0 € (p 0.022) | 67% |

The mix beats both its parts in every zone, and the differences are real. The daily ranking now picks it everywhere. Note: 24 tests at the 5% level would give about one false "real" by chance, so results near p 0.05 count less than those near 0.

### LEAR: the research benchmark (`Lear.scala`)

LEAR (LASSO-Estimated AutoRegressive; Uniejewski, Nowotarski & Weron 2016; Lago et al. 2021) is the model the price-forecasting literature uses as the bar to beat. Implemented from scratch, no libraries:

- **96 models, one per quarter-hour** of the day, each a linear regression on ~45 inputs: the same slot 1, 2, 3 and 7 days ago, yesterday's 24 hourly averages and last price, tomorrow's load / solar / wind / residual load from our weather model (own country and the region of all four), and the weekday.
- **LASSO** (coordinate descent, warm-started along 30 penalties) keeps only inputs that help; the penalty is picked by AIC.
- **asinh price transform** around the median, scaled by the MAD, so spikes and negative prices don't dominate.
- **Three training windows** (56, 182, 364 days), averaged.
- **No lookahead:** fitted on days up to d-2 only (at 10:30 on d-1, d-1's own load and generation aren't fully known), and for day d it sees only the weather-based forecasts, never the real fundamentals.

Result, 90-day backtest (to Dec 5 2026):

| Zone | LEAR error | mix error (before → with LEAR) | LEAR vs mix, profit/day | new mix vs old mix |
|---|---|---|---|---|
| CZ | 34.0 €/MWh | 35.6 → 32.3 | −12.7 € (p < 0.001) | error −3.3 (p < 0.001), profit +1.9 € (luck) |
| DE-LU | 39.6 | 36.0 → 35.3 | −11.3 € (p < 0.001) | error −0.8 (luck), profit +0.4 € (luck) |
| AT | 34.3 | 33.4 → 30.4 | −11.3 € (p < 0.001) | error −2.9 (p < 0.001), profit +3.7 € (luck) |
| PL | 51.0 | 48.8 → 46.7 | −29.7 € (p < 0.001) | error −2.1 (p 0.017), profit +1.8 € (luck) |

- **On its own, LEAR loses to the mix in battery profit everywhere,** even though its price error is about the same. Its curve is jagged from one quarter-hour to the next (96 separate models), and the battery chases those false jumps.
- **As a third input to the mix it helps:** the mix's price error is significantly smaller in CZ, AT and PL. The profit gains are small and not significant yet. So the mix now averages naive, weather and LEAR.
- The target set beforehand (20% less error than the mix) was missed: the gain was 2-9%.

**Smoothing (Dec 6).** The 96 separate models wobble against each other from one quarter-hour to the next. LEAR now averages each quarter with its 4 neighbours on each side (9 quarters, about ±1 hour, same day only).

- **Chosen on validation days, not the test:** `scala run . -- lear-tune` scores no smoothing, moving averages of 3, 5, 9, 13, 17 and 25 quarters, and hourly blocks on Jul 16 - Sep 6 2026, days the 90-day backtest never sees. 9 quarters earned most in all four zones; wider windows flatten real price moves.
- **Then judged once on the 90-day backtest**, smoothed vs unsmoothed LEAR on the same days:

| Zone | profit/day | price error | LEAR capture | mix capture |
|---|---|---|---|---|
| CZ | +11.1 € (p < 0.001) | −1.3 €/MWh (p < 0.001) | 67% → 74% | 75% → 78% |
| DE-LU | +3.7 € (p 0.007) | −0.8 (p < 0.001) | 76% → 78% | 83% → 82% |
| AT | +11.2 € (p < 0.001) | −1.3 (p < 0.001) | 62% → 70% | 70% → 72% |
| PL | +12.3 € (p 0.001) | −1.8 (p < 0.001) | 56% → 61% | 68% → 70% |

LEAR alone now beats naive on profit for real in CZ and AT. The mix (which includes it) still earns most in every zone.

### Risk: is the profit steady?

The backtest also reports the standard portfolio risk measures on the battery's daily profit and loss (`Risk.scala`):

- **Volatility**: standard deviation of daily P&L, annualized x sqrt(365)
- **Sharpe ratio**: profit per year / volatility per year (higher = steadier)
- **Max drawdown**: the worst fall of cumulative profit from its previous peak
- Losing days and worst day

Difference from stock returns: battery profit isn't reinvested, it adds up. So cumulative P&L is a running sum, not a compounded product.

Sharpe ratios come out very high (around 20) because a battery doing day-ahead arbitrage rarely loses money in a simulation. Real trading adds risks this doesn't model: bids that don't fill, imbalance costs, outages.

### The weather model (`Weather.scala`, `WeatherModel.scala`, `Regression.scala`)

- **Weather** for 4-9 places per country (wind regions, solar regions, cities, offshore wind farms) from Open-Meteo, free, no key. Stored separately in `data/weather/`.
- **Honest history:** past days store the forecast **as issued the day before** (Open-Meteo "previous runs"), exactly what is known when forecasting tomorrow. Training on what the weather actually did would make results look better than they can be.
- **Weather -> MW**, learned per country by least squares and retrained every day on the 60 days before:
  - wind power from wind speed, speed^2 and speed^3 (power grows ~ with speed^3; capped at 25 m/s where turbines stop)
  - solar from sunshine (zero at night)
  - demand from hour of day (workdays and weekends separately) and temperature
- Because it retrains daily, it follows new wind farms and solar parks as they connect, with no capacity data needed.
- Accuracy over the backtest: residual load is off by 5-9% of demand per hour on average (the backtest prints the details per country).

### Market signals (`MarketSignals.scala`, `data/market/`)

Context around the power market, shown in the daily report and not used by the forecasts until it's shown to help:

- **Installed capacity in Germany** (monthly, Energy-Charts): solar, wind and batteries, and how much was added in 12 months. In the 12 months to Dec 2026, Germany added 14.3 GW of solar and 6.3 GW of batteries. More batteries mean smaller day/night spreads, which matters for battery profit.
- **EU gas price** (IMF monthly series via FRED's official API). Gas plants usually set the power price, so gas cost sets the level of the merit-order curve. Needs a free key: register at fred.stlouisfed.org, then `export FRED_API_KEY=your_key` before running. Without it, the report says gas is off.

### Known limits

- **Official forecasts are incomplete** (Czech wind returns 404; German and Polish wind and solar are often late), so `official` rarely runs. That's why the system has its own weather forecast.
- The battery is a simulation: no orders are sent anywhere.
- The daemon runs only while its terminal is open.

## History data

`collect` builds a local dataset for research and forecasting: one CSV per zone (`data/CZ.csv`, `data/DE.csv`, ...), one row per 15-minute slot.

| Column | Meaning |
|---|---|
| `time_utc` | Start of the slot, UTC |
| `price_eur_mwh` | Day-ahead price |
| `load_mw` | Electricity demand (average MW in the slot) |
| `residual_load_mw` | Load minus wind and solar: what conventional plants must cover. The main driver of the price |
| `solar_mw`, `wind_onshore_mw`, `wind_offshore_mw` | Generation (0 where a country has none, e.g. offshore wind in Czechia) |

An empty cell means the value is missing in the source data. Values are never guessed.

Things to know when using the data:

- **Before 1 Oct 2025 the day-ahead market traded hours**, not quarter-hours. The hourly price is written to all four 15-minute slots of its hour.
- For the DE-LU price zone, load and generation are Germany's (Luxembourg is tiny next to it).
- Prices for the rest of today are known in advance, generation is not yet, so the newest rows are incomplete until the next `collect`.
- Running `collect` again is safe: new data is merged in slot by slot, and files are replaced atomically.
- The API rate-limits bursts, so history is fetched one request at a time with a short pause and patient retries. About 3 minutes per zone for a year of data.
- `data/` is not committed to git; anyone can rebuild it with `collect`.

Load it in Python with:

```python
import pandas as pd
cz = pd.read_csv("data/CZ.csv", parse_dates=["time_utc"], index_col="time_utc")
```

## Fundamental model

```bash
scala run . -- model
```

Power plants are dispatched cheapest first, so the price is set by the most expensive plant still needed. How much is needed depends on **residual load**: demand minus wind and solar. The model fits a merit-order curve (residual load -> typical price) for each zone:

- Residual load is cut into 20 equal-sized bins; each bin's median gives one point of the curve (medians ignore price spikes). The curve is forced to never go down: more residual load can't make power cheaper.
- Two drivers are tried per zone: the zone's **own** residual load and the **regional** sum (CZ+DE+AT+PL). The one with the smaller error is used.
- **Walk-forward backtest:** each of the last 90 days is explained by a curve fitted only on the 60 days before it, and compared with two naive guesses: the same quarter-hour yesterday and last week.
- For the last complete day it shows actual vs fundamental price, and the hours furthest above and below.

Results on Sept 2025 - Dec 2026 data (average error, EUR/MWh):

| Zone | Own residual load | Regional residual load | Same slot yesterday | Same slot last week |
|---|---|---|---|---|
| CZ | 51.5 | **35.4** | 46.5 | 63.0 |
| DE-LU | 33.1 | **31.8** | 50.5 | 76.5 |
| AT | 42.4 | 39.1 | **38.5** | 45.2 |
| PL | **42.7** | 47.9 | 67.9 | 75.7 |

What this shows:

- **Czech prices follow the region, not Czechia.** Market coupling ties CZ to its neighbours, so regional residual load explains CZ prices far better than Czech residual load. Poland, with weaker links, follows its own.
- **Germany and Poland:** fundamentals clearly beat the naive guesses.
- **Austria:** the model is about level with "same as yesterday"; its price depends on things not modelled yet (hydro, imports).

Limits, stated plainly:

- **This is an explanation, not a forecast yet.** The backtest gives the model the actual residual load. A real forecast must first forecast wind, solar and demand (next step).
- **Fuel prices are missing.** At the same residual load (~37 GW in Germany), November 2025 averaged 102 EUR/MWh and November 2026 237 EUR/MWh. The curve's shape holds, but its level moves with gas and CO2 prices. A 60-day curve lags behind a market rising this fast.
- **Extremes are underestimated.** Above the highest residual load seen in the training window the curve stays flat, so scarcity peaks (like a cold spell) come out too low.

## Design

| File | Responsibility |
|---|---|
| `Model.scala` | Domain types as ADTs: `Zone`, `PricePoint`, `Stats`, `FetchError` |
| `Api.scala` | HTTP + JSON parsing, retry with exponential backoff |
| `Analysis.scala` | Pure functions: averages (`foldLeft`), sliding-window search, summary |
| `Battery.scala` | Battery model and optimizer (dynamic programming over state of charge) |
| `History.scala` | Downloads prices + load/generation for a date range and joins them per 15-minute slot |
| `Store.scala` | CSV storage: merge new data into old, atomic writes, coverage check (gaps, missing values) |
| `Fundamentals.scala` | Merit-order curve fit, driver choice (own vs regional), walk-forward backtest, actual-vs-fundamental check |
| `Forecast.scala` | Forecast methods (naive, fundamental) and official wind/solar/load forecasts |
| `TrackRecord.scala` | Forecast log, scoring against real prices, battery capture rate |
| `Pipeline.scala` | The daily pipeline, the backtest and the daemon |
| `Dashboard.scala`, `Charts.scala` | The HTML dashboard and its small SVG chart kit (no chart library) |
| `Combine.scala` | The mix forecast: error-weighted average of naive, weather and LEAR |
| `Lear.scala` | LEAR: LASSO regression per quarter-hour, the research benchmark |
| `LearTune.scala` | Chooses LEAR's smoothing on validation days the backtest never sees |
| `SafeFile.scala` | Every save: atomic (temp file + swap), one writer at a time (file lock), temp files always cleaned |
| `Method.scala` | The forecast methods and comparison measures as types: a misspelt method name is a compile error, not a silent mismatch |
| `Asset.scala`, `resources/` | The dashboard's CSS and JavaScript as real files, inlined so the page stays one offline file |
| `Selection.scala` | Which method the battery follows: ranking, "mix unless beaten for real", and the walk-forward judge of rules |
| `Backtest.scala` | Replays past days as if each were tomorrow and scores every method at the real prices |
| `Daemon.scala` | Runs the daily pipeline at a set time every day |
| `Significance.scala` | Diebold-Mariano test: is one method really better, or was it luck? |
| `Weather.scala` | Weather forecasts per country from Open-Meteo, stored in `data/weather/` |
| `WeatherModel.scala` | Weather -> MW of demand, solar and wind, retrained daily |
| `Regression.scala` | Least squares (the maths behind the weather model) |
| `MarketSignals.scala` | Gas price and installed capacity, stored in `data/market/` |
| `Risk.scala` | Volatility, Sharpe ratio and drawdown of daily battery profit |
| `Report.scala` | Formatting for the terminal, including the hourly bar chart |
| `Main.scala` | Cats Effect app and command line: today's report (zones fetched concurrently with `parTraverse`) or `collect` |

Principles:

- **Errors are values, not exceptions.** Network failures, HTTP errors, bad JSON and empty data are modelled as a `FetchError` ADT and returned as `Either`. One failing zone never crashes the others.
- **Retries only when they make sense.** Rate limits (429), server errors (5xx) and network failures are retried with backoff (1s, 2s). Bad data is not.
- **Pure core, effects at the edges.** `Analysis` has no I/O, so it's easy to test. Side effects live in `IO`.
- **Concurrency.** Zones are fetched in parallel on Cats Effect fibers (`parTraverse`), with blocking HTTP calls moved to the blocking pool (`IO.blocking`).
- **Optimization, not guesswork.** The battery plan is found with dynamic programming: for every 15-minute slot and every state of charge, keep the most profitable way to get there. The battery starts and ends empty, and a wear cost per MWh stops it from trading on tiny price wiggles.
- **Resolution-agnostic.** The window search measures the slot length from the data, so it works for both 15-minute and hourly prices.

## Run it

Requires [Scala CLI](https://scala-cli.virtuslab.org/) (the `scala` command). Java 21 is downloaded automatically.

```bash
scala run .                                   # print today's report
scala run . -- collect                        # save the last 7 days of history to data/
scala run . -- collect 2025-09-01             # save from that day until today
scala run . -- collect 2025-09-01 2025-12-31  # save a date range
scala run . -- model                          # fundamental model on the saved history
scala run . -- daily                          # full pipeline once
scala run . -- daemon [HH:MM]                 # full pipeline every day (default 10:30)
scala run . -- backtest                       # strategy backtest, last 90 days
scala run . -- dashboard                      # reports/dashboard.html from the saved data
scala test .                                  # run the tests (munit)
./check.sh                                    # warnings as errors + all tests (add --same-output after a refactor)
```

## Tech

Scala 3 · Cats Effect 3 · sttp client 4 · upickle · munit · Java 21 LTS

## Ideas for next steps

- Add gas (TTF) and CO2 (EUA) prices, so the curve's level follows fuel costs
- Gas-adjusted curve: scale the merit-order curve with the gas price, so it follows fuel costs immediately instead of over 60 days
- Austria: add hydro (reservoir levels, river flow) and imports, the drivers weather doesn't capture
- Longer-term signals: new plants and grid connections being built (capacity pipeline), and regulation (new market rules, subsidies, capacity mechanisms). These change the market over months and years, not days, so they belong in a separate scenario layer rather than in tomorrow's forecast
- Monte Carlo permutation test: check whether a fixed daily charge/discharge schedule beats shuffled prices, i.e. whether the daily price pattern is real or noise
- HTML report with interactive charts
