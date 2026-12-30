# =============================================================================
# R/9_Documentation.R  -  the Documentation page
# =============================================================================
# Opened by the round "i" button in the top right corner, next to the theme
# circle. It is not in the sidebar. It says where every number in the
# dashboard comes from. The same text is in documentation.md, so if you change
# one, change the other.
#
# The only live part is the "Live Impact right now" box, which shows the output
# "notes" that R/8_Live_Impact.R already builds (last refresh time, number of
# loads). All outputs share one namespace, so this page can use it.

documentation_page <- function() {

  div(
    class = "dashboard-content",
    div(
      class = "mt-wrap",

      div(
        class = "mt-hero",
        div(class = "mt-eyebrow", "Documentation"),
        h3("Where the numbers on each page come from"),
        p("FINN-Tuner has two different sources. Live Impact comes from query load
           times logged in a Snowflake table. Every other page comes from a benchmark
           that I run myself. The two are not the same experiment, so their numbers
           will not match. Everything shown here is read from CSV files in data/.")
      ),

      # ---- The flowchart: what connects to what ------------------------------
      div(
        class = "mt-card docs-chart",
        div(class = "mt-card-head",
            span(class = "mt-card-icon", "\U0001F5FA\ufe0f"),
            h4("What connects to what")),

        div(class = "docs-lane-title", "Live Impact: when you run build_live_savings.R"),
        div(
          class = "mt-flow docs-flow",
          mt_step("\U0001F4CB", "Benchmark CSVs",
                  "Measured before/after time and access count per study"),
          mt_arrow("one modelled load per access"),
          mt_step("\u2699\ufe0f", "build_live_savings.R",
                  "Baseline vs each load since the switch date"),
          mt_arrow("saves"),
          mt_step("\U0001F5C4\ufe0f", "live_savings.csv",
                  "One row per study, written to data/"),
          mt_arrow("read from disk"),
          mt_step("\U0001F4E1", "Live Impact page",
                  "Latest 50 loads per study. Cached 10 min"),
          mt_arrow("sum of baseline minus load time"),
          mt_step("\U0001F3AF", "Final numbers",
                  "Time, CO2 and CHF saved, efficiency %, 30-day forecast")
        ),

        div(class = "docs-lane-title",
            "Query Details, Sustainability, Query Optimizer, FINN: when you run the script"),
        div(
          class = "mt-flow docs-flow",
          mt_step("\U0001F4C4", "Query list",
                  "new_query_definitions.csv: the old and new version of each query"),
          mt_arrow("timed on a Snowflake warehouse"),
          mt_step("\u2699\ufe0f", "top_accessed_studies.R",
                  "Top studies, timed runs per query, cache off"),
          mt_arrow("writes"),
          mt_step("\U0001F5C2\ufe0f", "CSV files in data/",
                  "Per study, per study and query, per query"),
          mt_arrow("read at app start"),
          mt_step("\U0001F9FE", "Benchmark pages",
                  "Only queries listed in the query list"),
          mt_arrow("time \u2192 credits \u2192 CHF and kg"),
          mt_step("\U0001F3AF", "Final numbers",
                  "Before, after and saved per query and per study")
        ),

        div(class = "mt-formula-sub",
            paste0("Rates (R/0_utils.R): ", DEFAULT_COST_PER_CREDIT, " CHF per credit, ",
                   DEFAULT_CO2_FACTOR, " kg CO2 per credit. Credits per hour: ",
                   DEFAULT_CREDITS_PER_HOUR, " for Live Impact, ",
                   BENCHMARK_CREDITS_PER_HOUR, " for the benchmark pages (X-Large warehouse)."))
      ),

      div(
        class = "mt-two-col",

        # ---- Live Impact -----------------------------------------------------
        div(
          class = "mt-card",
          div(class = "mt-card-head",
              span(class = "mt-card-icon", "\U0001F4E1"),
              h4("Live Impact")),
          tags$ul(
            tags$li("It is modelled from the benchmark: each study's measured before and
                     after time is applied to as many loads as the study was opened
                     (at most 50), at random times. The savings are measured; the
                     number and timing of loads are not a log of real users."),
            tags$li("A script (scripts/build_live_savings.R) does this and writes
                     data/live_savings.csv, one row per study. Run it again to rebuild."),
            tags$li("The dashboard reads that CSV and shows the latest results
                     only."),
            tags$li("Baseline: the average of a study's last 50 loads up to the end of
                     22 November."),
            tags$li("After: every load since 23 November. Time saved = baseline minus
                     load time, so a negative number means the load was slower. Slower
                     loads stay in every total."),
            tags$li("Each study keeps its latest 50 loads, so the totals are a rolling
                     figure, not an all-time one."),
            tags$li("Cost and CO2 are estimates: each second of load time is treated
                     as a second of warehouse time."),
            tags$li("A folded chart at the bottom of the page shows the % faster for
                     each day (not a running total), with a 7-day line. Days with
                     fewer than 5 loads are left out.")
          )
        ),

        # ---- The other pages ---------------------------------------------------
        div(
          class = "mt-card",
          div(class = "mt-card-head",
              span(class = "mt-card-icon", "\U0001F9FE"),
              h4("Query Details and Sustainability")),
          tags$ul(
            tags$li("They come from the script top_accessed_studies.R. It ranks the
                     studies by how often they are opened, then runs every old and new
                     query on each of the top studies, 3 timed runs each, with the
                     result cache off."),
            tags$li("Old queries: the original versions of the queries."),
            tags$li("New queries: the optimized rewrites. Both versions of every
                     query are listed in data/new_query_definitions.csv."),
            tags$li("The script is run by hand. It logs the time, cost and CO2 of
                     every query for every study (per-query details), and these pages
                     show that file. They change only when the script is run again."),
            tags$li("The list of queries is data/new_query_definitions.csv. A query
                     that is not in that file is not shown."),
            tags$li(paste0("Warehouse and cost: for now the benchmark ran on an X-Large
                     warehouse, costed at ", BENCHMARK_CREDITS_PER_HOUR,
                     " credits per hour instead of ", DEFAULT_CREDITS_PER_HOUR,
                     ", because the smaller warehouse took days to compute the
                     results. Cost and CO2 scale with that rate, so the percentage saved
                     in cost and CO2 is the same as the percentage saved in time.")),
            tags$li("The SQL review (sql/before and sql/after): the original query
                     definitions and their optimized rewrites, side by side.")
          )
        )
      ),

      # ---- Live numbers ------------------------------------------------------
      div(
        class = "mt-card",
        div(class = "mt-card-head",
            span(class = "mt-card-icon", "\U0001F552"),
            h4("Live Impact right now")),
        uiOutput("notes")
      )
    )
  )
}
