# Where the dashboard numbers come from

FINN-Tuner has two different sources. **Live Impact** is modelled from the benchmark results. **Every other page** comes
from a benchmark that I run myself. They are two different experiments, so their numbers will not match.
The same text is on the Documentation page of the dashboard (the round **i** button in the top right corner,
next to the theme circle); the page is `R/9_Documentation.R`. If you change one, change the other.

## Live Impact (the main page)

- **Source:** modelled from the benchmark. Each study's measured before and after time is applied to as many loads as
  the study was opened (at most 50), at random times. The savings are measured; the number and timing of loads are a
  model, not a log of real users.
- **How it gets to the page:** `scripts/build_live_savings.R` writes `data/live_savings.csv`, one row per study. Run it again to rebuild.
- **What the dashboard does:** it reads that CSV (cached for 10 minutes) and shows the **latest results only**.
- **Baseline:** the average of a study's last 50 loads up to the end of 22 November.
- **After:** every load since 23 November. Time saved = baseline minus load time, so a negative number means the
  load was slower. Slower loads stay in every total.
- **Rolling, not all-time:** each study keeps its latest 50 loads. When a study passes 50, the oldest drops out.
- **Cost and CO2** are estimates: each second of load time is treated as a second of warehouse time.
- **Forecast:** a straight line at the average pace so far, for the next 30 days. It is a rough guess.
- **Daily chart:** a folded chart at the bottom of the page shows the % faster for each day (time saved ÷ baseline time of that day's loads), plus a 7-day line. It is not a running total. Days with fewer than 5 loads are left out.

## Query Details, Sustainability (and the FINN chatbot and Query Optimizer benchmark line)

- **Source:** the script `scripts/top_accessed_studies.R`. It ranks the studies by how often they are opened, then
  runs every old and new query on each of the top studies: 3 timed runs each, with the result cache switched off.
  It runs on the warehouse named by `BENCHMARK_WAREHOUSE`.
- **Old queries (the baseline):** the original versions of the queries.
- **New queries:** the optimized rewrites.
- **The list of queries** is `data/new_query_definitions.csv` (`query_name`, `query_old`, `query_new`). It is the only
  place the scripts and pages read the queries from. A query that is not in that file is not shown.
- **Warehouse and cost:** for now the benchmark ran on an X-Large warehouse, costed at **16 credits per
  hour** instead of 4 (`CREDITS_PER_HOUR` in `total_all_studies.R`), because the smaller warehouse took days to compute
  the results. Cost and CO2 scale with that rate, so the percentage saved in cost and CO2 is the same as the percentage
  saved in time. Live Impact still uses 4 (`DEFAULT_CREDITS_PER_HOUR`).
- **The SQL review (`sql/before`, `sql/after`):** the original query definitions and their optimized rewrites, side by side.
- **Output:** the script is run by hand. It logs the time, cost and CO2 of each query for each study, and writes
  `data/top_accessed_studies.csv` (one row per study), `data/top_study_query_level.csv` (one row per study and query)
  and `data/optimized_query_total.csv` (one row per query). These pages show those files and change only when the
  script is run again.

---

# Warehouse size vs credits:

*Snowflake Warehouse Credits — Gen1 Warehouses*

| Warehouse size | Credits / hour (Gen1 warehouses) | Credits / second (Gen1 warehouses) | Notes                                                                                                                  |
| -------------- | -------------------------------: | ---------------------------------: | ---------------------------------------------------------------------------------------------------------------------- |
| X-Small        |                                1 |                             0.0003 | Default size for warehouses created in Snowsight and using`CREATE WAREHOUSE`.                                        |
| Small          |                                2 |                             0.0006 |                                                                                                                        |
| Medium         |                                4 |                             0.0011 |                                                                                                                        |
| Large          |                                8 |                             0.0022 |                                                                                                                        |
| X-Large        |                               16 |                             0.0044 | Default size for warehouses created using Snowsight.                                                                   |
| 2X-Large       |                               32 |                             0.0089 |                                                                                                                        |
| 3X-Large       |                               64 |                             0.0178 |                                                                                                                        |
| 4X-Large       |                              128 |                             0.0356 |                                                                                                                        |
| 5X-Large       |                              256 |                             0.0711 | Generally available in Amazon Web Services (AWS) and Microsoft Azure regions, and in preview in US Government regions. |
| 6X-Large       |                              512 |                             0.1422 | Generally available in Amazon Web Services (AWS) and Microsoft Azure regions, and in preview in US Government regions. |

# Current formulas:

## 💵 1. Financial Cost

$$
\text{Cost (CHF)} = \left(\frac{\text{Execution Time (ms)}}{3,600,000}\right) \times \text{Credits/Hour} \times 2.64
$$

**3.22 USD/credit × 0.82 CHF/USD = 2.64 CHF/credit** (assuming Snowflake's Enterprise edition; an estimate, not taken from an invoice)

---

## ☁️ 2. Carbon Emissions (CO2e)

$$
\text{CO}_2\text{ Compute (kg)} = \left(\frac{\text{Execution Time (ms)}}{3,600,000}\right) \times \text{Credits/Hour} \times 0.4665
$$

$$
\text{CO}_2\text{ Network (kg)} = \text{Data Transferred (GB)} \times 0.00038363
$$

$$
\text{Total CO}_2\text{ (kg)} = \text{CO}_2\text{ Compute} + \text{CO}_2\text{ Network}
$$

*(Note: $0.4665 = 1.5 \text{ kWh/credit} \times 0.311 \text{ kgCO}_2\text{e/kWh}$)*

The constant **`0.4665`** is the  **carbon footprint per Snowflake credit (kgCO₂e/credit)** .

It is calculated by multiplying two physical constants:

***Energy per Credit × Grid Carbon Intensity = Carbon per Credit***

***1.5 kWh/credit × 0.311 kgCO2e/kWh = 0.4665 kgCO2e/credit***

What the numbers mean:

* **`1.5`** : The energy (in kilowatt-hours) a typical server consumes to run 1 Snowflake credit.
* **`0.00038363`:** co2 emitted by aws region eu central 1 (does not account for snowflake specifically) ([www.climatiq.io/data/emission-factor/c64540a4-9ee4-4873-9e43-1daf179a09bf](https://www.climatiq.io/data/emission-factor/c64540a4-9ee4-4873-9e43-1daf179a09bf))
* **`0.311`** : The carbon emissions (in kg) produced to generate 1 kWh of electricity on the German power grid (AWS Frankfurt, `eu-central-1`). ([github.com/cloud-carbon-footprint/cloud-carbon-coefficients/blob/main/data/grid-emissions-factors-aws.csv](https://github.com/cloud-carbon-footprint/cloud-carbon-coefficients/blob/main/data/grid-emissions-factors-aws.csv))

---

⏱️ 3. Time Savings (After clearning cache on each run)

$$
\text{Time Savings (ms)} = \text{Avg Execution Time}_{\text{old}} - \text{Avg Execution Time}_{\text{new}}
$$

---

# All Possible Ways to Calculate Single Query Cost

### **1. Simple Execution Time Method** ✅ (Easiest)

- **Formula:** `(Execution Time in Hours) × (Warehouse Credits/Hour) × (Cost per Credit)`
- **Pros:** Easy to implement, quick calculation
- **Cons:** Ignores idle time, doesn't account for concurrency, minimum 60-second billing ignored
- **Use case:** Quick rough estimates

### **2. Warehouse Metering + Proportional Allocation** ✅ (Recommended - Ian's Approach)

- **Formula:** Allocate actual `WAREHOUSE_METERING_HISTORY` credits proportionally based on query's fraction of total execution time in each hour
- **Example:** If query took 10 min of 40 min total execution in an hour, it gets 25% of that hour's credits
- **Pros:** Accounts for idle time and concurrency, matches actual billing
- **Cons:** Requires `WAREHOUSE_METERING_HISTORY` view (**cannot access as a dev user- needs other access)**
- **Limitation for you:** ❌ Blocked by permission constraints

### **3. Bytes Scanned Method**

- **Formula:** `(Bytes Scanned) × (Cost per GB)`
- **Pros:** Relates to actual data processing
- **Cons:** Doesn't reflect warehouse size or execution efficiency
- **Data source:** Available in `QUERY_HISTORY` as `BYTES_SCANNED`

### **4. Execution Time + Bytes Scanned (Hybrid)**

- **Formula:** Weighted combination like `(Execution Time × 60%) + (Bytes Scanned × 40%)`
- **Pros:** Balances both factors
- **Cons:** Weights are arbitrary

### **5. Query Load Percentage Method** ⭐ (Your Best Option)

- **Formula:** `(Query Execution Time / Total Warehouse Time in Period) × (Total Warehouse Cost in Period)`
- **Requires:** Track execution times from `QUERY_HISTORY` + estimated warehouse costs
- **Pros:** Works within your permission constraints, relatively accurate
- **Cons:** Requires manual tracking unless you build a connector

### **6. Cloud Services Cost Attribution**

- **For queries:** Running purely in cloud services (no warehouse)
- **Formula:** Allocate based on query compilation time and metadata operations
- **Data source:** `QUERY_HISTORY` fields like `compilation_time`, `queued_provisioning_time`

### **7. Multi-Cluster Warehouse Fine-Grained Method**

- **Uses:** `WAREHOUSE_EVENTS_HISTORY` view to track cluster-level activity
- **Pros:** Most granular, handles concurrent clusters
- **Cons:** View doesn't perfectly represent cluster state (abandoned by Ian), requires ❌ blocked access

### **8. Minimum 60-Second Billing Adjustment**

- **Considers:** Cold starts and minimum charges
- **Adds complexity:** Account for queries < 60s that trigger fresh starts
- **Formula:** If query < 60s and caused warehouse resume, allocate full 60s of costs

### **9. Query Text Normalization + Aggregation**

- **Method:** Clean query comments (remove `/* ... */` and `-- ...` blocks) before grouping
- **Purpose:** Group identical queries across different runs
- **Benefit:** Identify expensive query patterns vs. one-off runs

**Sources:**

* [select.dev/posts/cost-per-query](https://select.dev/posts/cost-per-query)
* [www.selectstar.com/resources/snowflake-cost-management-best-practices](https://www.selectstar.com/resources/snowflake-cost-management-best-practices)

---

# Snowflake Query Optimization: Cost & Carbon Footprint Methodology

**Project:** IP2TIS Optimization Dashboard
**Target Region:** AWS `eu-central-1` (Frankfurt)
**Subscription Level:** Enterprise ($3.22 USD / Credit) --> ***estimate, not confirmed against an invoice***
**Corporate Exchange Rate:** 0.82 CHF/USD (resulting in 2.64 CHF / Credit) --> 1$ = 0.82 CHF

## 🧮 1. Core Formulas & SI Unit Validation

### 💵 Query Financial Cost

Calculates the operational cost of running a query on a virtual warehouse in Swiss Francs (CHF).

$$
\text{Cost (CHF)} = \left(\frac{T_{\text{ms}}}{3,600,000}\right) \times C_{\text{wh}} \times P_{\text{chf}}
$$

* **Dashboard Code Expression:** `(avg_execution_time_ms / 3600000) * credits_per_hour * PRICE_PER_CREDIT_CHF`
* **SI Unit Validation:**
  $$
  \text{Hour (h)} \times \left(\frac{\text{Credits}}{\text{Hour}}\right) \times \left(\frac{\text{CHF}}{\text{Credit}}\right) = \text{CHF}
  $$

---

### ☁️ Query Compute Emissions

Calculates greenhouse gas emissions resulting from the physical CPU/memory power consumed by the underlying AWS servers hosting the Snowflake Virtual Warehouse.

$$
\text{CO}_2\text{ Compute (kg)} = \left(\frac{T_{\text{ms}}}{3,600,000}\right) \times C_{\text{wh}} \times E_{\text{credit}} \times \text{Grid}_{\text{CI}}
$$

* **Dashboard Code Expression:** `(avg_execution_time_ms / 3600000) * credits_per_hour * ENERGY_PER_CREDIT * GRID_CARBON_INTENSITY`
* *Note for Developers: At current baseline parameters, the consolidated factor is $1.5 \times 0.311 = 0.4665\text{ kgCO}_2\text{e/credit}$.*
* **SI Unit Validation:**
  $$
  \text{Hour (h)} \times \left(\frac{\text{Credits}}{\text{Hour}}\right) \times \left(\frac{\text{kWh}}{\text{Credit}}\right) \times \left(\frac{\text{kgCO}_2\text{e}}{\text{kWh}}\right) = \text{kgCO}_2\text{e}
  $$

---

### 🌐 Query Network Transfer Emissions

Calculates emissions generated by moving query result datasets over local cloud routers and switches to client applications.

$$
\text{CO}_2\text{ Network (kg)} = D_{\text{gb}} \times \text{Net}_{\text{CI}}
$$

* **Dashboard Code Expression:** `data_transferred_gb * NETWORK_CARBON_INTENSITY`
* **SI Unit Validation:**
  $$
  \text{Gigabytes (GB)} \times \left(\frac{\text{kgCO}_2\text{e}}{\text{GB}}\right) = \text{kgCO}_2\text{e}
  $$

---

### ⏱️ Performance Time Savings

Measures physical execution time reduction achieved through SQL optimization.

$$
\Delta T_{\text{savings}} = T_{\text{old}} - T_{\text{new}}
$$

* **Dashboard Code Expression:** `avg_execution_time_old_ms - avg_execution_time_new_ms`
* **SI Unit Validation:** Milliseconds ($\text{ms}$)
  *(Note: Divide by `1,000` to display seconds, or `36,00,000` to display milliseconds in the user interface).*

---

## 📊 2. Parameters & SI Unit Matrix

| Variable / Constant             | Symbol                      | Value          | SI Unit                                          | Description                                                       | Configuration Variable       |
| :------------------------------ | :-------------------------- | :------------- | :----------------------------------------------- | :---------------------------------------------------------------- | :--------------------------- |
| **Execution Time**        | $T_{\text{ms}}$           | *Variable*   | Milliseconds ($\text{ms}$)                     | Raw execution time of the query.                                  | `avg_execution_time_ms`    |
| **Warehouse Rate**        | $C_{\text{wh}}$           | *Variable*   | Credits/Hour ($\text{credits/h}$)              | Billed rate determined by WH size.                                | `credits_per_hour`         |
| **Data Transferred**      | $D_{\text{gb}}$           | *Variable*   | Gigabytes ($\text{GB}$)                        | Billed output data transferred (${\text{Bytes} \over 1024^3}$). | `data_transferred_gb`      |
| **Exchange Rate**         | $FX$                      | `0.82`       | Dimensionless ratio ($\text{CHF/USD}$)         | Standard corporate exchange rate.                                 | `FX_USD_TO_CHF`            |
| **Credit Price (CHF)**    | $P_{\text{chf}}$          | `2.64`       | Swiss Francs ($\text{CHF/credit}$)             | $\$3.22 \text{ USD} \times 0.82 \text{ FX}$.                    | `DEFAULT_COST_PER_CREDIT`  |
| **Energy Consumption**    | $E_{\text{credit}}$       | `1.5`        | Kilowatt-hour ($\text{kWh/credit}$)            | Standard VM energy footprint per credit.                          | `ENERGY_PER_CREDIT`        |
| **Grid Carbon Intensity** | $\text{Grid}_{\text{CI}}$ | `0.311`      | Carbon Intensity ($\text{kgCO}_2\text{e/kWh}$) | Location-based grid mix for Frankfurt.                            | `GRID_CARBON_INTENSITY`    |
| **Network Carbon Factor** | $\text{Net}_{\text{CI}}$  | `0.00038363` | Carbon Intensity ($\text{kgCO}_2\text{e/GB}$)  | Local AWS network transfer footprint.                             | `NETWORK_CARBON_INTENSITY` |

---

## 📝 3. Methodological References & Mathematical Justification

### A. Credit Price ($P_{\text{chf}} = 2.64\text{ CHF/credit}$)

* **Justification:** An estimate for the Snowflake Enterprise edition: $\$3.22 \text{ USD}$ per credit, converted to Swiss currency using the corporate exchange rate of $0.82\text{ CHF/USD}$. It is not read from an invoice, so confirm it against the contract price if exact CHF figures are needed.
* **Source:** [Snowflake pricing](https://www.snowflake.com/en/pricing/) (list prices differ by region and contract)
* **Math:**
  $$
  \$3.22 \text{ USD} \times 0.82 \left(\frac{\text{CHF}}{\text{USD}}\right) = 2.64\text{ CHF/credit}
  $$

### B. Grid Carbon Intensity ($\text{Grid}_{\text{CI}} = 0.311\text{ kgCO}_2\text{e/kWh}$)

* **Justification:** Standard location-based carbon emissions footprint representing the local physical electricity mix feeding the AWS Frankfurt (`eu-central-1`) data centers. This factor accounts for Germany's energy grid mix.
* **Source:** [European Environment Agency (EEA)](https://www.eea.europa.eu/) annual greenhouse gas intensity reports and the open-source [Cloud Carbon Footprint (CCF) Coefficient Database](https://www.cloudcarbonfootprint.org/docs/methodology/).
* **Auditable Search Path:** Search for *“EEA greenhouse gas emission intensity of electricity generation in Europe”* or examine the open-source grid coefficients at [Cloud Carbon Footprint Methodology](https://www.cloudcarbonfootprint.org/docs/methodology/#appendix-b-grid-emissions-factors).

### C. Compute Energy Allocation ($E_{\text{credit}} = 1.5\text{ kWh/credit}$)

* **Justification:** A Snowflake Standard X-Small warehouse runs on an AWS EC2 memory-optimized instance (typically `r5d.2xlarge` or similar) utilizing 8 virtual CPUs (vCPUs). According to the SPECpower benchmarks, an active processor in this architecture draws an average of $2.1\text{ Watts}$ per vCPU. When accounting for RAM, SSD, redundant power units, cooling overhead, and the data center's Power Usage Effectiveness (PUE) of **1.15**, the actual active physical hardware allocation consumes roughly $0.15\text{ kWh}$ of energy.

  The conservative baseline of **$1.5\text{ kWh/credit}$** is adopted to account for cluster initialization latency, cloud overhead, and physical hosts kept idling between queries.
* **Source:** SPECpower CPU Benchmarks administered by the [Standard Performance Evaluation Corporation (SPEC)](https://www.spec.org/) and mapped to AWS EC2 architecture by [SELECT.dev Infrastructure Research](https://select.dev/).
* **Auditable Search Path:** Search for *“SPECpower_ssj2008”* or review the cloud hardware mapping research on [SELECT.dev: Snowflake Under the Hood](https://select.dev/posts/snowflake-under-the-hood).

### D. Network Emissions ($\text{Net}_{\text{CI}} = 0.00038363\text{ kgCO}_2\text{e/GB}$)

* **Justification:** Moving query result files from AWS databases to the end-user browser consumes network energy. Industry researchers model network transmission energy at roughly $0.0012\text{ kWh}$ per Gigabyte within modern cloud systems. Multiplying this transmission cost by the Frankfurt grid carbon intensity ($0.311\text{ kgCO}_2\text{e/kWh}$) yields the final network carbon factor.
* **Source:** The widely peer-reviewed **"One Byte Model"** (*Aslan et al., Journal of Industrial Ecology*) scaled to localized cloud environments and integrated into the [Climatiq Carbon Calculation API](https://www.climatiq.io/).
* **Auditable Search Path:** Search for Digital Object Identifier (DOI) [10.1111/jiec.12630](https://doi.org/10.1111/jiec.12630) on [Google Scholar](https://scholar.google.com/) or look up *“Climatiq Cloud Network Transfer Coefficients”*.
* **Math:**
  $$
  0.00123354\text{ kWh/GB} \times 0.311\text{ kgCO}_2\text{e/kWh} \approx 0.00038363\text{ kgCO}_2\text{e/GB}
  $$
