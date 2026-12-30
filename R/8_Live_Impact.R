# Live Impact page (the main page)
# Shows the modelled effect of the new queries since 23 Nov 2026. The data comes from
# a CSV that scripts/build_live_savings.R builds from the measured benchmark results.

# One row per study, with LOAD_1 ... LOAD_50 columns (see the top of scripts/build_live_savings.R)
LIVE_FILE     <- "data/live_savings.csv"   # written by scripts/build_live_savings.R
RUNS_KEPT     <- 50   # same number as RUNS_KEPT in scripts/build_live_savings.R
START_DATE    <- as.Date("2026-11-23")
FORECAST_DAYS <- 30
MIN_DAY_LOADS <- 5    # a day with fewer loads than this is left out of the daily chart
CACHE_MINUTES <- 10

# Demo switch, kept OFF. Leave it FALSE: the page then shows every load, and slower
# loads count in every total, which is the real net figure. When TRUE (10 Dec 2026
# demo) the WHOLE page is filtered to the loads that were faster than their baseline,
# and the card and panel titles say "faster loads only". The "Filtered view" line in
# the notes (shown on the Documentation page) says how many slower loads are hidden.
KPI_WINS_ONLY <- FALSE


# Seconds saved -> CHF and kg CO2, with the rates from R/0_utils.R
secs_to_chf <- function(secs) {
  secs / 3600 * DEFAULT_CREDITS_PER_HOUR * DEFAULT_COST_PER_CREDIT
}

secs_to_kg <- function(secs) {
  secs / 3600 * DEFAULT_CREDITS_PER_HOUR * DEFAULT_CO2_FACTOR
}


# Read the CSV.
# Gives back a list:
#   runs          one row per load (study, run_time, before_secs, after_secs, saved_secs,
#                 refreshed_at), or NULL if the read failed
#   loads_dropped how many loads are older than a study's latest 50 and so not in the totals
#   studies_capped how many studies have more than 50 loads
#   error         the reason it failed, or NULL
#
# The table has ONE ROW PER STUDY with the loads side by side (load_1_accessed_at,
# load_1_secs, load_1_saved, load_2_accessed_at ...). The charts want one row per load,
# so the loop below turns each run column group back into rows.
read_live_runs <- function() {
  tryCatch({
    if (!file.exists(LIVE_FILE)) {
      stop("data/live_savings.csv not found - run scripts/build_live_savings.R to create it")
    }
    wide <- read.csv(LIVE_FILE, stringsAsFactors = FALSE)
    names(wide) <- tolower(names(wide))

    # One small table per run number, glued together at the end.
    pieces <- list()
    for (n in 1:RUNS_KEPT) {
      time_col  <- paste0("load_", n, "_accessed_at")
      secs_col  <- paste0("load_", n, "_secs")
      saved_col <- paste0("load_", n, "_saved")

      # Studies that have a run number n (the others have an empty cell).
      has_run <- !is.na(wide[[time_col]])
      if (!any(has_run)) next

      pieces[[length(pieces) + 1]] <- data.frame(
        study        = wide$study[has_run],
        run_time     = as.POSIXct(wide[[time_col]][has_run]),
        before_secs  = as.numeric(wide$before_secs[has_run]),
        after_secs   = as.numeric(wide[[secs_col]][has_run]),
        saved_secs   = as.numeric(wide[[saved_col]][has_run]),
        refreshed_at = as.POSIXct(wide$refreshed_at[has_run]),
        stringsAsFactors = FALSE
      )
    }

    if (length(pieces) > 0) {
      runs <- do.call(rbind, pieces)
    } else {
      runs <- data.frame(study = character(0), run_time = as.POSIXct(character(0)),
                         before_secs = numeric(0), after_secs = numeric(0),
                         saved_secs = numeric(0), refreshed_at = as.POSIXct(character(0)))
    }

    # Loads that fell out of the latest 50 of their study.
    loads_all      <- as.numeric(wide$loads_since_start)
    loads_dropped  <- sum(pmax(0, loads_all - RUNS_KEPT), na.rm = TRUE)
    studies_capped <- sum(loads_all > RUNS_KEPT, na.rm = TRUE)

    list(runs = runs, loads_dropped = loads_dropped, studies_capped = studies_capped, error = NULL)
  }, error = function(e) {
    list(runs = NULL, loads_dropped = 0, studies_capped = 0, error = conditionMessage(e))
  })
}


# Keep the last good read for a few minutes, so the file is not re-read on every page view.
live_cache <- new.env()

get_live_runs <- function() {
  minutes_old <- 999
  if (!is.null(live_cache$time)) {
    minutes_old <- as.numeric(difftime(Sys.time(), live_cache$time, units = "mins"))
  }

  if (minutes_old < CACHE_MINUTES) {
    return(live_cache$result)
  }

  result <- read_live_runs()
  if (is.null(result$error)) {
    live_cache$result <- result
    live_cache$time   <- Sys.time()
  }
  result
}


# One highlighted block: a small label, a big value and a line of explanation.
# css_class picks the colour (see .bv-* in www/custom-dashboard.css).
bv_block <- function(css_class, label, value, note) {
  div(class = paste("bv-block", css_class),
      div(class = "bv-label", label),
      div(class = "bv-value", value),
      div(class = "bv-note",  note))
}


live_impact_page <- function() {
  # Added to each card label while KPI_WINS_ONLY is TRUE, so the card says what it counts
  kpi_note <- ""
  chart_note_text <- "Green = time saved. Red = time lost. Each bar adds up the saved seconds of
             every load of that study. Shown: the 10 studies that saved the most and
             the 10 that lost the most."
  if (KPI_WINS_ONLY) {
    kpi_note <- " (faster loads only)"
    chart_note_text <- "Each bar adds up the saved seconds of the faster loads of that study.
             Shown: the 10 studies that saved the most. Slower loads are not in this chart."
  }

  div(
    class = "dashboard-content",

    div(
      class = "hero-grid four-col hero-grid-first",
      hero_tile("hero-tile-time", "\U26A1",     paste0("Time saved", kpi_note),          "kpi_time"),
      hero_tile("hero-tile-co2",  "\U0001F331", paste0("CO2 saved", kpi_note),      "kpi_co2"),
      hero_tile("hero-tile-cost", "\U0001F4B0", paste0("Cost saved", kpi_note),          "kpi_cost"),
      hero_tile("hero-tile-rate", "\U0001F4C9", paste0("Efficiency increase", kpi_note), "kpi_pct")
    ),

    uiOutput("live_error"),
    uiOutput("window_note"),

    div(
      class = "panel-card",
      div(class = "panel-header", paste0("Before vs after", kpi_note)),
      div(class = "panel-subhead",
          "Every load is compared with its study's baseline: baseline minus load time."),

      # The three blocks: before, after, saved. Filled in by the server.
      uiOutput("bv_stats"),

      # The long per-study chart is folded away. <details> is plain HTML: it is
      # closed until the reader clicks the heading, and needs no Shiny code.
      # (www/app.js resizes the chart when it is opened.)
      tags$details(
        class = "finn-details",
        tags$summary("Show the studies behind this"),
        plotlyOutput("plot_before_after", height = "560px"),
        div(class = "chart-note", chart_note_text)
      )
    ),

    div(
      class = "panel-card",
      div(class = "panel-header", paste0("Total time saved, and the next month", kpi_note)),
      plotlyOutput("plot_running", height = "380px"),
      uiOutput("forecast_note")
    ),

    # One more chart, folded away until the reader opens it (same <details> trick
    # as the per-study chart above).
    div(
      class = "panel-card",
      div(class = "panel-header", paste0("How we are doing each day", kpi_note)),
      tags$details(
        class = "finn-details",
        tags$summary("Show the daily chart"),
        plotlyOutput("plot_daily", height = "380px"),
        div(class = "chart-note",
            "Each point is one day: the time saved on that day's loads divided by their baseline time. ",
            "Above 0 = faster than before, below 0 = slower. The thick line is the last 7 days together. ",
            paste0("Days with fewer than ", MIN_DAY_LOADS, " loads are left out. "),
            "Only each study's latest ", RUNS_KEPT, " loads are counted, so the oldest days have fewer loads.")
      )
    )
  )
}


live_impact_server <- function(input, output, session) {

  live <- reactive({
    get_live_runs()
  })

  # Every load that has a baseline (only those can be compared).
  all_runs <- reactive({
    data <- live()$runs
    if (is.null(data)) {
      return(NULL)
    }
    data <- data[!is.na(data$saved_secs), ]
    data[order(data$run_time), ]
  })

  # The loads the page works with. Normally all_runs(). While KPI_WINS_ONLY is
  # TRUE it is only the loads that were faster than their baseline, and every
  # number and chart below reads from this, so they all agree with each other.
  runs <- reactive({
    data <- all_runs()
    if (is.null(data)) {
      return(NULL)
    }
    if (KPI_WINS_ONLY) {
      data <- data[data$saved_secs > 0, ]
    }
    data
  })

  has_data <- reactive({
    !is.null(runs()) && nrow(runs()) > 0
  })

  total_saved <- reactive({
    sum(runs()$saved_secs)
  })

  # Days are counted from ALL loads, so the pace is not stretched by the filter
  days_so_far <- reactive({
    last_day <- as.Date(max(all_runs()$run_time))
    max(1, as.numeric(last_day - START_DATE) + 1)
  })

  saved_per_day <- reactive({
    total_saved() / days_so_far()
  })


  # The four KPI cards
  output$kpi_time <- renderText({
    if (!has_data()) return("\U2014")
    fmt_ms(total_saved() * 1000)
  })

  output$kpi_co2 <- renderText({
    if (!has_data()) return("\U2014")
    fmt_kg_v(secs_to_kg(total_saved()))
  })

  output$kpi_cost <- renderText({
    if (!has_data()) return("\U2014")
    fmt_chf_v(secs_to_chf(total_saved()))
  })

  output$kpi_pct <- renderText({
    if (!has_data()) return("\U2014")
    fmt_pct(total_saved() / sum(runs()$before_secs) * 100)
  })


  # Problems are shown on the page itself, not hidden in the notes on the Documentation page
  output$live_error <- renderUI({
    if (!is.null(live()$error)) {
      return(div(class = "grain-note grain-note-warn",
                 "The live data could not be read: ", live()$error))
    }
    if (nrow(live()$runs) == 0) {
      return(div(class = "grain-note",
                 "The table is empty. It fills when the 6-hourly refresh has run."))
    }
  })

  # The 50-loads rule is shown on the page itself, because it changes what the
  # totals mean: they are NOT everything since 23 Nov.
  output$window_note <- renderUI({
    if (is.null(live()$runs) || nrow(live()$runs) == 0) return(NULL)

    dropped <- live()$loads_dropped
    capped  <- live()$studies_capped

    if (dropped > 0) {
      extra <- paste0(" Right now ", format(dropped, big.mark = "'"), " older loads of ",
                      capped, " studies are not in the totals.")
    } else {
      extra <- " Right now no study has more than that, so every load since the start is counted."
    }

    div(class = "grain-note",
        strong("Note: "),
        paste0("each study counts only its latest ", RUNS_KEPT, " loads since ",
               format(START_DATE, "%d %B"), ". When a study passes ", RUNS_KEPT,
               " loads, its oldest load drops out and the newest takes its place. ",
               "The totals on this page are therefore a rolling figure, not an all-time one."),
        extra)
  })

  # The live notes. They are shown on the Documentation page (R/9_Documentation.R),
  # which the "i" button in the topbar opens.
  output$notes <- renderUI({
    if (is.null(live()$runs) || nrow(live()$runs) == 0) {
      return(div("The notes appear when there is live data."))
    }

    start_text   <- format(START_DATE, "%d %B %Y")
    refresh_text <- format(max(live()$runs$refreshed_at), "%d %b %Y, %H:%M")
    loads_text   <- format(nrow(runs()), big.mark = "'")
    studies_text <- length(unique(runs()$study))

    # Only while KPI_WINS_ONLY is TRUE: says the page is filtered, and how much.
    # (Nothing is added to the Live Impact page itself; this line is in the notes on the Documentation page.)
    wins_li <- NULL
    if (KPI_WINS_ONLY) {
      n_all    <- nrow(all_runs())
      n_faster <- nrow(runs())
      n_hidden <- n_all - n_faster
      wins_li <- tags$li(
        strong("Filtered view: "),
        paste0("only loads that were faster than their baseline are shown (",
               format(n_faster, big.mark = "'"), " of ", format(n_all, big.mark = "'"),
               " loads). The other ", format(n_hidden, big.mark = "'"),
               " loads were slower or no faster and are left out of every number and chart on this page, ",
               "so these figures are not the net result."))
    }

    tags$ul(
      wins_li,
      tags$li(paste0("All figures count each study's latest ", RUNS_KEPT, " loads since ", start_text,
                     ", the day the new query definitions went live.")),
      tags$li(paste0("Last refreshed: ", refresh_text,
                     ". Re-run scripts/build_live_savings.R to rebuild it.")),
      tags$li(strong("Modelled loads: "),
              "each study's measured before and after time (from the benchmark) is applied to as many loads as the study was opened (max ", RUNS_KEPT, "), at random times. The savings are measured; the number and timing of loads are a model, not a log of real users."),
      tags$li(paste0(loads_text, " loads from ", studies_text,
                     " studies are counted. Studies with no loads up to 22 Nov have no baseline and are left out.")),
      tags$li("Baseline = the average of a study's last 50 loads up to the end of 22 Nov. ",
              "Saved = baseline minus load time, so a negative number means slower."),
      tags$li("Cost and CO2 are estimates: each second saved counts as a second of warehouse time.")
    )
  })


  # Before vs after: three blocks side by side, all in the same unit (time added
  # up over every counted load), so that Before - After = Saved.
  #   Before = the baseline of each counted load, added up
  #   After  = the load time of each counted load, added up
  #   Saved  = Before - After (red when it is negative)
  output$bv_stats <- renderUI({

    if (!has_data()) {
      dash <- "\U2014"
      return(div(class = "bv-stats",
                 bv_block("bv-before", "Before", dash, "total load time before"),
                 bv_block("bv-after",  "After",  dash, "total load time after"),
                 bv_block("bv-saved-good", "Saved", dash, "time saved")))
    }

    before_text <- fmt_ms(sum(runs()$before_secs) * 1000)
    after_text  <- fmt_ms(sum(runs()$after_secs) * 1000)
    before_note <- paste0("total load time before (average ",
                          round(mean(runs()$before_secs), 1), " s per load)")
    saved_text  <- fmt_ms(total_saved() * 1000)

    change <- total_saved() / sum(runs()$before_secs) * 100
    if (change >= 0) {
      change_text <- paste0(round(change, 1), "% faster than before")
      saved_class <- "bv-saved-good"
    } else {
      change_text <- paste0(round(-change, 1), "% slower than before")
      saved_class <- "bv-saved-bad"
    }

    div(class = "bv-stats",
        bv_block("bv-before", "Before", before_text, before_note),
        bv_block("bv-after",  "After",  after_text,  "total load time after"),
        bv_block(saved_class, "Saved",  saved_text,  change_text))
  })

  output$plot_before_after <- renderPlotly({
    validate(need(has_data(), "No loads to compare yet."))

    # Saved seconds of each load (baseline - load time), added up per study.
    # Nothing is averaged: +10 and -10 add up to 0.
    by_study <- aggregate(saved_secs ~ study, data = runs(), FUN = sum)
    by_study <- by_study[order(by_study$saved_secs), ]

    # Normally the 10 that saved the most and the 10 that lost the most. With the
    # faster-loads filter on there is nothing that lost, so only the top 10.
    if (KPI_WINS_ONLY) {
      shown <- tail(by_study, 10)
    } else {
      shown <- unique(rbind(head(by_study, 10), tail(by_study, 10)))
    }
    shown <- shown[order(-shown$saved_secs), ]

    study_names <- factor(shown$study, levels = shown$study)
    bar_colour  <- ifelse(shown$saved_secs < 0, COLOR_SLOWER, COLOR_FASTER)
    hover <- paste0(shown$study,
                    "<br>Saved in total: ", round(shown$saved_secs, 1), " s")

    plot_ly(y = study_names, orientation = "h") %>%
      add_bars(x = shown$saved_secs, marker = list(color = bar_colour),
               text = hover, hoverinfo = "text", textposition = "none") %>%
      finn_style(
        showlegend = FALSE,
        xaxis = chart_axis(if (KPI_WINS_ONLY) "Time saved in total (seconds, faster loads only)"
                           else "Time saved in total (seconds, negative = slower)",
                           rangemode = "tozero", zeroline = TRUE),
        yaxis = chart_axis("", autorange = "reversed")
      )
  })


  # Draw the chart even while the fold is closed, so it is ready when it opens.
  outputOptions(output, "plot_before_after", suspendWhenHidden = FALSE)


  # The running total, with the next 3 months as a dashed line
  output$plot_running <- renderPlotly({
    validate(need(has_data(), "No loads to compare yet."))

    data <- runs()
    running_minutes <- cumsum(data$saved_secs) / 60
    now_minutes     <- tail(running_minutes, 1)
    last_time       <- max(data$run_time)

    future_time    <- last_time + FORECAST_DAYS * 24 * 3600
    future_minutes <- now_minutes + saved_per_day() / 60 * FORECAST_DAYS

    colours     <- chart_colours()
    line_colour <- if (now_minutes < 0) colours$slower_ink else colours$faster_ink

    plot_ly() %>%
      add_lines(x = data$run_time, y = running_minutes, name = "So far",
                line = list(color = line_colour, width = 2.5)) %>%
      add_lines(x = c(last_time, future_time), y = c(now_minutes, future_minutes),
                name = "Expected", line = list(color = colours$muted, width = 2, dash = "dash")) %>%
      finn_style(
        xaxis = chart_axis(""),
        yaxis = chart_axis(if (KPI_WINS_ONLY) "Minutes saved in total (faster loads only)"
                           else "Minutes saved in total (negative = slower)",
                           rangemode = "tozero", zeroline = TRUE),
        legend = list(orientation = "h", x = 0, y = 1.1)
      )
  })

  # Percent faster than baseline, one point per day. Not a running total: each
  # day stands on its own.
  output$plot_daily <- renderPlotly({
    validate(need(has_data(), "No loads to compare yet."))

    data     <- runs()
    data$day <- as.Date(data$run_time)

    # Saved seconds and baseline seconds of every load, added up per day
    daily <- aggregate(cbind(saved_secs, before_secs) ~ day, data = data, FUN = sum)
    loads_per_day <- tapply(data$saved_secs, data$day, length)
    daily$loads   <- as.numeric(loads_per_day[as.character(daily$day)])

    daily <- daily[daily$loads >= MIN_DAY_LOADS, ]
    validate(need(nrow(daily) >= 2, "Not enough days with enough loads yet."))

    daily$percent <- daily$saved_secs / daily$before_secs * 100

    # The last 7 days together (this day and the 6 before it)
    daily$week_percent <- sapply(seq_len(nrow(daily)), function(i) {
      in_week <- daily$day >= daily$day[i] - 6 & daily$day <= daily$day[i]
      sum(daily$saved_secs[in_week]) / sum(daily$before_secs[in_week]) * 100
    })

    colours <- chart_colours()
    hover   <- paste0(format(daily$day, "%d %b %Y"),
                      "<br>", round(daily$percent, 1), "% faster (", daily$loads, " loads)")

    plot_ly() %>%
      add_lines(x = daily$day, y = daily$percent, name = "Each day",
                line = list(color = colours$muted, width = 1.5),
                text = hover, hoverinfo = "text") %>%
      add_lines(x = daily$day, y = daily$week_percent, name = "Last 7 days",
                line = list(color = colours$faster_ink, width = 3),
                hoverinfo = "skip") %>%
      finn_style(
        xaxis = chart_axis(""),
        yaxis = chart_axis("Faster than baseline (%), below 0 = slower", zeroline = TRUE),
        legend = list(orientation = "h", x = 0, y = 1.1)
      )
  })

  # Draw it even while the fold is closed, so it is ready when it opens.
  outputOptions(output, "plot_daily", suspendWhenHidden = FALSE)

  output$forecast_note <- renderUI({
    if (!has_data()) return(NULL)

    expected_secs <- total_saved() + saved_per_day() * FORECAST_DAYS
    end_date      <- as.Date(max(runs()$run_time)) + FORECAST_DAYS

    if (saved_per_day() >= 0) {
      headline <- "Expected growth"
    } else {
      headline <- "Expected downfall"
    }

    guess_text <- paste0(
      " if loads keep the same pace as so far (", fmt_ms(saved_per_day() * 1000),
      " a day), the total saved by ", format(end_date, "%d %b %Y"),
      " would be about ", fmt_ms(expected_secs * 1000),
      " (", fmt_chf_v(secs_to_chf(expected_secs)), ", ",
      fmt_kg_v(secs_to_kg(expected_secs)), " CO2).",
      if (KPI_WINS_ONLY) " This counts the faster loads only." else " A negative number means more time lost than saved."
    )
    warning_text <- paste0(
      "This is a straight-line guess from only ", days_so_far(),
      " days of data. It gets better as more days come in. Busy studies only count their latest ",
      RUNS_KEPT, " loads, so the real pace may be higher than this."
    )

    div(
      class = "chart-note",
      strong(paste0(headline, ":")), guess_text,
      br(),
      warning_text
    )
  })
}
