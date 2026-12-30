<div align="center">

# 🐬 FINN-Tuner

**An R Shiny dashboard that measures what rewriting slow Snowflake queries saves in time, cost and carbon.**

![R](https://img.shields.io/badge/R-Shiny-276DC3?logo=r&logoColor=white)
![Snowflake](https://img.shields.io/badge/Snowflake-optional-29B5E8?logo=snowflake&logoColor=white)
![Data](https://img.shields.io/badge/data-CSV%20only-2ea44f)

⏱️ Time &nbsp;•&nbsp; 💸 Cost (CHF) &nbsp;•&nbsp; 🌱 CO₂

</div>

---

## ✨ What it does

Each query was rewritten (live table functions → pre-computed cache tables). The old and new versions were timed on the
most-opened studies, and the time was turned into credits, cost and CO₂ using simple, documented rates.

The dashboard only reads CSV files, so it runs **with no database connection**.

| Pages | Numbers come from | Updated |
|---|---|---|
| **Live Impact** (main page) | `data/live_savings.csv`, built by `scripts/build_live_savings.R` (loads are modelled) | when you run the script |
| **Query Details, Sustainability, Query Optimizer, FINN chat** | the benchmark CSV files in `data/` | already measured |

> These are two different experiments, so their numbers will not match.
> The **Query Optimizer** page works with no data at all.

## 🗺️ How it fits together

```mermaid
flowchart TD
    subgraph SRC["❄️ Optional: Snowflake (only to re-measure)"]
        SQLB["sql/before/*.sql"]
        SQLA["sql/after/*.sql"]
        BENCH["scripts/top_accessed_studies.R<br/>times old vs new, 3 runs, cache off"]
        SQLB --> BENCH
        SQLA --> BENCH
    end

    BENCH --> CSV1[("data/top_accessed_studies.csv<br/>data/top_study_query_level.csv<br/>data/optimized_query_total.csv")]
    ACC[("data/study_access_counts.csv")] --> BENCH
    DEFS[("data/new_query_definitions.csv")]

    CSV1 --> LIVE["scripts/build_live_savings.R<br/>models loads per study, max 50"]
    ACC --> LIVE
    LIVE --> CSV2[("data/live_savings.csv")]

    subgraph APP["📊 Shiny app (app.R + R/)"]
        UTILS["0_utils.R<br/>paths and rates"] --> DATA["1_data.R<br/>loads and scales CSVs"]
        DATA --> P1["8 Live Impact"]
        DATA --> P2["2 Query Details"]
        DATA --> P3["3 Sustainability"]
        DATA --> P5["5 FINN Chatbot"]
        ANALYZER["7 SQL Analyzer<br/>plain base R, no network"] --> P4["7 Query Optimizer"]
    end

    CSV1 --> DATA
    DEFS --> DATA
    CSV2 --> P1
    P5 -. optional .-> LLM["OpenRouter LLM"]

    classDef store fill:#fff7e0,stroke:#d4a017,color:#333;
    classDef page fill:#e6f2ff,stroke:#276DC3,color:#333;
    class CSV1,CSV2,ACC,DEFS store;
    class P1,P2,P3,P4,P5 page;
```

```mermaid
flowchart LR
    T["⏱️ Measured seconds"] --> H["÷ 3600 = hours"]
    H --> C["× credits per hour = credits"]
    C --> CHF["× 2.64 = 💸 CHF"]
    C --> CO2["× 0.4665 = 🌱 kg CO₂"]
```

## 🚀 Run the dashboard (localhost)

```r
install.packages(c("shiny", "bslib", "dplyr", "tidyr", "ggplot2", "DT", "scales", "readr",
                   "plotly", "httr", "jsonlite"))
shiny::runApp(".")      # from the project root; opens http://127.0.0.1:<port>
```

Or open `app.R` in RStudio and click **Run App**. `Rscript --no-init-file scripts/install_requirements.R` installs the
same packages (add `dashboard_only <- TRUE` first to skip the Snowflake ones).

## 🔧 Build the Live Impact data (no Snowflake needed)

```bash
Rscript --no-init-file scripts/build_live_savings.R      # writes data/live_savings.csv from the existing benchmark CSVs
```

Run it once, then start the dashboard. The savings come from the measured benchmark; the number and timing of loads
are modelled (one load per time a study was opened, max 50), and the page says so.

### Optional: regenerate the benchmark from Snowflake

Only needed to re-measure. Needs a Snowflake account, the ODBC driver, and `SNOWFLAKE_SERVER`, `SNOWFLAKE_USER`,
`SNOWFLAKE_PASSWORD`, `SNOWFLAKE_DATABASE`, `SNOWFLAKE_WAREHOUSE`, `SNOWFLAKE_ROLE` in `.Renviron`
(see `scripts/snowflake_helpers.R`). Then `Rscript --no-init-file scripts/top_accessed_studies.R`. `OPENROUTER_API_KEY`
and `OPENROUTER_MODEL` in `.Renviron` enable the FINN chat.

### Scripts that need nothing but R

```bash
Rscript --no-init-file scripts/test_query_optimizer.R     # checks for the SQL analyzer
Rscript --no-init-file scripts/build_query_diff.R         # rebuilds the side-by-side SQL review (HTML)
```

## 🧮 How the numbers are made

**Live Impact** — each study's measured "before" time is the baseline; every modelled load takes its measured "after" time and is
compared with it (saved = baseline − load time; negative = slower, and kept in every total). Cost and CO₂ treat each
second of load time as a second of warehouse time. The forecast is a straight line at the average pace so far.

**Benchmark pages** — every old and new query is timed (3 runs, result cache off) on each top study. Time → hours →
credits (× credits per hour) → CHF (× 2.64) and kg CO₂ (× 0.4665). Queries that got slower are shown, not hidden.
Rates are in `R/0_utils.R`; full details in `documentation.md` and on the dashboard's **i** page.

## 📁 Layout

```
app.R                  Shiny entry point
R/                     one file per page + data loading (Shiny loads these automatically)
  7_SQL_Analyzer.R     the Query Optimizer's engine: plain base R, no AI, no network
www/                   CSS, JS, images
data/                  CSVs the dashboard reads
sql/before, sql/after  original and optimized query definitions
scripts/               benchmark / ETL scripts, SQL analyzer tests, SQL diff builder
documentation.md       where every number comes from
```

## 🛠️ Troubleshooting

- **HTTP 500 at startup:** `font_google("Inter")` in `app.R` downloads a font; delete that argument on networks that
  block Google Fonts.
- **Query Details / Sustainability are empty:** `data/top_accessed_studies.csv` is missing; run the benchmark.
- **Live Impact shows a banner:** `data/live_savings.csv` is missing; run `scripts/build_live_savings.R`.
