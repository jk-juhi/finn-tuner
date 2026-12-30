# =============================================================================
# 0_utils.R - shared helpers for the whole dashboard
# =============================================================================
#
# What this file does:
#   * Works out WHERE the data files are, without any filename being written
#     into the dashboard code.
#   * Holds the warehouse rate constants.
#   * Holds the number/time formatters that every page uses.
#   * Holds the colour palette and the theme list.
#
# Shiny loads every file in the R/ folder automatically, in filename order,
# BEFORE it runs app.R.  That is why this file is called "0_" - it has to be
# first, because the files after it use the things defined here.
#
# This file reads nothing and writes nothing.
# =============================================================================


# -----------------------------------------------------------------------------
# 1. WHERE THE DATA FILES ARE
# -----------------------------------------------------------------------------
# Every data file the dashboard reads is named here, and nowhere else in the
# code. If a file is renamed or moved, change it here and you are done.
#
# The paths are relative to the PROJECT ROOT - the folder app.R sits in. Shiny
# starts the app from there, so always run it as:
#
#     shiny::runApp(".")
#
# You do NOT need to edit these when a benchmark produces new numbers. The
# benchmark scripts write to these exact paths, so re-running one and
# reloading the page is all it takes.

STUDY_LEVEL_FILE   <- "data/top_accessed_studies.csv"   # one row per study
QUERY_DETAIL_FILE  <- "data/top_study_query_level.csv"  # one row per study AND query
QUERY_SUMMARY_FILE <- "data/optimized_query_total.csv"  # one row per query
ACCESS_COUNTS_FILE <- "data/study_access_counts.csv"    # how often each study is opened
QUERY_DEFS_FILE    <- "data/new_query_definitions.csv"  # the before/after SQL pairs


# Read one CSV file and hand back a plain data frame.
#
# Returns NULL if the file is missing, unreadable or empty, so the caller can
# decide whether that matters. Only R/1_data.R calls this.
read_csv_file <- function(path) {

  if (!file.exists(path)) {
    return(NULL)
  }

  table_in <- tryCatch(
    readr::read_csv(path, show_col_types = FALSE),
    error = function(e) {
      warning("Could not read ", path, ": ", conditionMessage(e))
      NULL
    }
  )

  if (is.null(table_in) || nrow(table_in) == 0) {
    return(NULL)
  }

  table_in <- as.data.frame(table_in, stringsAsFactors = FALSE)

  # Column names sometimes arrive with stray spaces around them.
  names(table_in) <- trimws(names(table_in))

  if ("Study" %in% names(table_in)) {
    table_in$Study <- trimws(as.character(table_in$Study))
  }
  if ("Query_Name" %in% names(table_in)) {
    table_in$Query_Name <- trimws(as.character(table_in$Query_Name))
  }

  table_in
}


# -----------------------------------------------------------------------------
# 2. WAREHOUSE RATES
# -----------------------------------------------------------------------------
# These three numbers turn a runtime in milliseconds into money and CO2.
# The dashboard reads them from here. The benchmark scripts keep their own copies,
# because they must run without the dashboard loaded.
#
#   cost  (CHF) = (milliseconds / 3,600,000) * credits_per_hour * cost_per_credit
#   CO2   (kg)  = (milliseconds / 3,600,000) * credits_per_hour * co2_factor
#
# 2.64 CHF per credit = 3.22 USD (Enterprise edition) x 0.82 CHF per USD.
# It is an estimate, not an invoice figure; documentation.md has the working.
DEFAULT_CREDITS_PER_HOUR <- 4

# The benchmark (top_accessed_studies.R) ran on an X-Large warehouse,
# because the smaller one took days. It is costed at this rate instead. Only text
# on the Documentation and Methodology pages reads it: the cost columns in the CSVs
# carry the rate each row was measured at. Live Impact keeps DEFAULT_CREDITS_PER_HOUR,
# because real users do not load studies on that warehouse.
BENCHMARK_CREDITS_PER_HOUR <- 16
DEFAULT_COST_PER_CREDIT  <- 2.64
DEFAULT_CO2_FACTOR       <- 0.4665

MS_PER_HOUR   <- 3600000
MS_PER_MINUTE <- 60000


# -----------------------------------------------------------------------------
# 3. FORMATTERS
# -----------------------------------------------------------------------------
# Turn a number of milliseconds into something a person can read.
# Works on a single number or on a whole column.
#
# EVERY duration in this dashboard is shown in MINUTES. One unit everywhere is
# easier to compare and to total up than a mix of hours, minutes and seconds
# ("12h 25m" next to "48.99 s" says little about the ratio between them).
#
# Negative values mean it got SLOWER, and keep their minus sign.
fmt_ms <- function(ms) {
  vapply(ms, function(one_value) {

    if (is.na(one_value) || !is.finite(one_value)) {
      return("—")                       # an em-dash
    }

    minutes <- one_value / MS_PER_MINUTE
    size    <- abs(minutes)

    # How many decimal places to keep. A single query run is about a minute, so
    # without two places "1.02 min -> 0.82 min" would both print as "1 min" and
    # the improvement would look like nothing at all. Big totals do not need
    # that precision and read better without it.
    digits <- if (size < 10) 2 else if (size < 100) 1 else 0

    paste0(formatC(minutes, format = "f", digits = digits, big.mark = "'"),
           " min")
  }, character(1))
}


# A plain number with thousands separators, e.g. 12'345.67
fmt_n <- function(x, digits = 2) {
  formatC(x, format = "f", digits = digits, big.mark = "'")
}

fmt_chf <- function(x, digits = 4) paste0("CHF ", fmt_n(x, digits))
fmt_kg  <- function(x, digits = 6) paste0(fmt_n(x, digits), " kg")


# Totals run into the hundreds while a single study can be a thousandth of one.
# Pick how many decimal places to show based on how big the number is.
auto_digits <- function(x, big = 2, small = 5) {
  if (isTRUE(is.finite(x)) && abs(x) >= 1) big else small
}

# auto_digits() only handles one number at a time, so these wrappers are what
# you use on a whole column.
fmt_chf_v <- function(x) {
  vapply(x, function(v) fmt_chf(v, auto_digits(v)), character(1))
}
fmt_kg_v <- function(x) {
  vapply(x, function(v) fmt_kg(v, auto_digits(v)), character(1))
}


# Show a percentage.  Keeps the minus sign on a regression.
fmt_pct <- function(p, digits = 1) {
  if (length(p) == 0 || is.na(p) || !is.finite(p)) {
    return("—")
  }
  paste0(round(p, digits), "%")
}


# Did this result get better or worse?  Used to pick a colour and a word.
# Returns "faster", "slower", or "same".
change_direction <- function(saved_value) {
  if (is.na(saved_value) || !is.finite(saved_value) || saved_value == 0) {
    return("same")
  }
  if (saved_value > 0) "faster" else "slower"
}


# -----------------------------------------------------------------------------
# 4. COLOURS
# -----------------------------------------------------------------------------
# Plotly and ggplot read their colours from R, so unlike the CSS they cannot
# simply follow the theme switcher.  PAL is the light set (the three pastel
# themes).  PAL_DARK is the same set for the dark blue theme; the two blues here
# match --card and --text in www/dark-theme.css.  Charts do not read these two
# directly: they ask chart_colours() (section 7), which picks the right one.
PAL <- list(
  accent = "#93DCD0", aqua   = "#8FD9EA", navy  = "#0F2E3A",
  green  = "#8ADCAE", purple = "#CBB8F7", teal  = "#9BDCD8",
  amber  = "#F8DCA8", red    = "#F9C4BE", muted = "#5C7480",
  grid   = "#EDF4F6", text   = "#142F3A"
)

PAL_DARK <- list(
  text = "#E6EEFC", muted = "#9BB0D6", grid = "#2A4073",
  navy = "#F1F6FF", card  = "#14264F"
)

SERIES <- c(PAL$accent, PAL$aqua, PAL$green, PAL$purple, PAL$teal, PAL$amber)

# "This got better" and "this got worse".
#
# The BAR colours are pastel, to match the rest of the dashboard.  The INK
# colours are the darker versions of the same two hues, and are used for the
# text labels printed next to the bars - a pastel label on a white background
# is too faint to read.
COLOR_FASTER <- "#8ADCAE"   # pastel mint
COLOR_SLOWER <- "#F6A9A3"   # pastel red

COLOR_FASTER_INK <- "#1F7A52"
COLOR_SLOWER_INK <- "#B3382F"

# The "before tuning" bar. Deliberately a cool grey: a very pale blue reads as a
# second, lighter green on this page's teal background, so the two bars in each
# pair would look like the same thing twice.
COLOR_BEFORE <- "#C3D1D8"

# How many studies the ranked bar charts show.  Everything else uses all rows.
TOP_N <- 10


# -----------------------------------------------------------------------------
# 5. BRAND MARK AND THEMES
# -----------------------------------------------------------------------------
# One place that knows about the logo image.  `variant` selects the size in CSS.
finn_logo <- function(variant = "brand-logo") {
  tags$img(src = "finn-logo.png", class = paste("finn-logo", variant),
           alt = "FINN", draggable = "false")
}

# The four page themes, in the order the topbar circle cycles through them.
# `key` becomes the data-theme attribute on <html>; every colour lives in
# www/custom.css, so switching theme is one attribute change.
THEME_CHOICES <- list(
  list(key = "green", cls = "dot-green", label = "Mint"),
  list(key = "blue",  cls = "dot-blue",  label = "Sky"),
  list(key = "coral", cls = "dot-coral", label = "Blossom"),
  list(key = "dark",  cls = "dot-dark",  label = "Midnight")
)
THEME_KEYS <- vapply(THEME_CHOICES, `[[`, character(1), "key")

# Where a theme sits in the cycle, and which one comes next.
# Falls back to the first theme rather than NA if the key is not recognised.
theme_index <- function(key) {
  position <- match(key, THEME_KEYS)
  if (is.na(position)) 1L else position
}

theme_next <- function(key) {
  theme_index(key) %% length(THEME_KEYS) + 1L
}


# -----------------------------------------------------------------------------
# 6. SMALL HELPERS
# -----------------------------------------------------------------------------
# Read a CSS file if it is there, otherwise give back nothing.
read_css <- function(path) {
  if (file.exists(path)) readLines(path, warn = FALSE) else character(0)
}

# Drop the rows whose value in `column` is the word "TOTAL".
#
# WHY THIS EXISTS: writing df[df$Query_Name != "TOTAL", ] looks right but goes
# wrong the moment one of the values is missing - R turns that row into a row
# full of NAs instead of dropping it.  Using %in% avoids that completely.
drop_total_rows <- function(table_in, column) {

  if (is.null(table_in) || nrow(table_in) == 0) {
    return(table_in)
  }
  if (!column %in% names(table_in)) {
    return(table_in)
  }

  values   <- toupper(trimws(as.character(table_in[[column]])))
  is_total <- values %in% "TOTAL"        # NA %in% "TOTAL" is FALSE, which is what we want
  is_blank <- is.na(table_in[[column]]) | !nzchar(values)

  table_in[!is_total & !is_blank, , drop = FALSE]
}


# The weighted reduction percentage: total saved divided by total before.
#
# This is NOT the same as averaging the per-row percentages.  A plain average
# treats a tiny query and a huge one as equally important; this one does not.
# Every headline percentage in the dashboard uses this version.
weighted_pct <- function(saved_values, before_values) {
  before_total <- sum(before_values, na.rm = TRUE)
  if (!is.finite(before_total) || before_total <= 0) {
    return(NA_real_)
  }
  sum(saved_values, na.rm = TRUE) / before_total * 100
}


# -----------------------------------------------------------------------------
# 7. CHART STYLING
# -----------------------------------------------------------------------------
# Is the dark blue theme switched on right now?
#
# The browser tells the server when the theme changes (see the setTheme handler
# in www/app.js).  Reading input$is_dark inside a chart's render function makes
# that chart draw itself again when the theme changes, which is how the charts
# pick up the new colours.  Before the first click the input does not exist yet,
# and isTRUE() turns that into FALSE.
is_dark_theme <- function() {
  session <- shiny::getDefaultReactiveDomain()
  if (is.null(session)) {
    return(FALSE)
  }
  isTRUE(session$input$is_dark)
}

# The colours a chart should use right now: the light set or the dark one.
#   text, muted, grid  chart text, axis text, grid lines
#   ink                the strong colour for bold labels and the zero line
#   card               the background colour of the cards the charts sit on
#   faster_ink, slower_ink   readable green and red for lines and text
chart_colours <- function() {
  if (is_dark_theme()) {
    list(text = PAL_DARK$text, muted = PAL_DARK$muted, grid = PAL_DARK$grid,
         ink = PAL_DARK$navy, card = PAL_DARK$card,
         faster_ink = "#6EE7A8", slower_ink = "#FF8F86",
         hover_bg = "#F1F6FF", hover_text = "#0B1733")
  } else {
    list(text = PAL$text, muted = PAL$muted, grid = PAL$grid,
         ink = PAL$navy, card = "#FFFFFF",
         faster_ink = COLOR_FASTER_INK, slower_ink = COLOR_SLOWER_INK,
         hover_bg = PAL$navy, hover_text = "#FFFFFF")
  }
}

# The house style for every plotly chart, so they all look the same.
# Anything passed in through ... overrides the defaults below.
finn_style <- function(p, ...) {

  colours <- chart_colours()

  defaults <- list(
    font          = list(family = "Inter, system-ui, sans-serif",
                         color = colours$text, size = 12),
    paper_bgcolor = "rgba(0,0,0,0)",
    plot_bgcolor  = "rgba(0,0,0,0)",
    margin        = list(l = 8, r = 12, t = 14, b = 8),
    hoverlabel    = list(bgcolor = colours$hover_bg, bordercolor = "transparent",
                         font = list(color = colours$hover_text, family = "Inter", size = 12))
  )

  settings <- utils::modifyList(defaults, list(...))

  p <- do.call(plotly::layout, c(list(p), settings))
  plotly::config(p, displayModeBar = FALSE, responsive = TRUE)
}


# The house style for one chart axis.
chart_axis <- function(title = "", ...) {

  colours <- chart_colours()

  defaults <- list(
    title      = list(text = title, font = list(size = 10.5, color = colours$muted)),
    gridcolor  = colours$grid,
    zeroline   = FALSE,
    linecolor  = colours$grid,
    zerolinecolor = colours$grid,
    tickfont   = list(size = 10.5, color = colours$muted),
    automargin = TRUE
  )

  utils::modifyList(defaults, list(...))
}


# -----------------------------------------------------------------------------
# 8. SHARED UI PIECES
# -----------------------------------------------------------------------------
# One big number with a label and an emoji badge.
hero_tile <- function(css_class, icon, label, value_id) {
  div(class = paste("hero-tile", css_class),
      div(class = "hero-tile-head",
          div(class = "hero-tile-label", label),
          div(class = "hero-tile-badge", icon)),
      div(class = "hero-tile-value", textOutput(value_id, inline = TRUE)))
}

# An empty hero tile, the same size and shape as the real ones.
#
# Used by the query-optimization row on the dashboard, which is on the page as
# a placeholder: no label, no icon, no value and nothing wired up behind it.
# Give it a label and a value_id and switch it to hero_tile() when there is
# something real to show.
hero_placeholder <- function(css_class) {
  div(class = paste("hero-tile hero-tile-placeholder", css_class))
}

# One line in the "Standouts" list.
snap_item <- function(label, output_id) {
  div(class = "snapshot-item",
      span(label),
      strong(textOutput(output_id, inline = TRUE)))
}

# The header row of a before/after/saved table.
# Used by the main dashboard AND by the Query Optimizer page, which is why it
# lives here rather than inside either of them.
impact_header <- function() {
  div(class = "impact-header",
      div("Metric"), div("Before"), div("After"),
      div("Change"), div("Difference"))
}

# One row of a before/after/saved table.
#
# `badge` is the colour class for the change figure.  Pass "red" when the
# number got worse - the dashboard shows regressions, it does not hide them.
impact_row <- function(metric, before, after, change, pct, badge) {
  div(class = "impact-row",
      div(class = "impact-cell impact-metric", metric),
      div(class = "impact-cell",
          span(class = "impact-label-mobile", "Before"),
          span(class = "impact-value-before", before)),
      div(class = "impact-cell",
          span(class = "impact-label-mobile", "After"),
          span(class = "impact-value-after", after)),
      div(class = "impact-cell",
          span(class = paste("impact-badge", badge), change)),
      div(class = "impact-cell impact-reduction", pct))
}
