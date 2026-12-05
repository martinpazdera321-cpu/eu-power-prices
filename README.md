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

## Design

| File | Responsibility |
|---|---|
| `Model.scala` | Domain types as ADTs: `Zone`, `PricePoint`, `Stats`, `FetchError` |
| `Api.scala` | HTTP + JSON parsing, retry with exponential backoff |
| `Analysis.scala` | Pure functions: averages (`foldLeft`), sliding-window search, summary |
| `Battery.scala` | Battery model and optimizer (dynamic programming over state of charge) |
| `Report.scala` | Formatting for the terminal, including the hourly bar chart |
| `Main.scala` | Cats Effect app: fetches all zones concurrently with `parTraverse` |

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
scala run .     # print the report
scala test .    # run the tests (munit)
```

## Tech

Scala 3 · Cats Effect 3 · sttp client 4 · upickle · munit · Java 21 LTS

## Ideas for next steps

- Add more zones and historical date ranges
- Stream data into a database (PostgreSQL / TimescaleDB)
- Monte Carlo permutation test: check whether a fixed daily charge/discharge schedule beats shuffled prices, i.e. whether the daily price pattern is real or noise
- HTML report with interactive charts
