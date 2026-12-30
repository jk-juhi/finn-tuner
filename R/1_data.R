# =============================================================================
# 1_data.R - loads every data file the dashboard needs
# =============================================================================
#
# What this file does:
#   Reads the CSV files (found by role - see 0_utils.R) and prepares the
#   data frames that the pages use.  Nothing else in the app reads a CSV.
#
# What it reads (the file paths are set at the top of R/0_utils.R):
#   data/optimized_query_total.csv   one row per query
#   data/top_accessed_studies.csv    one row per study
#   data/top_study_query_level.csv   one row per study and query
#   data/study_access_counts.csv     how often each study is opened
#   data/new_query_definitions.csv   the before/after SQL pairs
#
# What it writes: nothing.
#
# The data frames it creates, which app.R and the pages then use:
#   df_query_summary   per query, for the Sustainability page and FINN
#   df_study_runs      per study, ONE run each (not scaled)
#   df_query_detail    per study and query, one run each
#   df_dashboard       per study, scaled up by how often the study is opened
#   df_query_defs      the before/after SQL pairs
# =============================================================================


# -----------------------------------------------------------------------------
# 0. CHECK 0_utils.R LOADED FIRST
# -----------------------------------------------------------------------------
# Shiny loads R/ in filename order, so 0_utils.R runs before this file and
# everything below can use read_csv_file(), drop_total_rows() and friends.
#
# If 0_utils.R is missing from a deployment this file is the first thing to
# break, with "could not find function read_csv_file" - which does not tell
# you that a whole file is absent. This says it plainly instead. It is the
# same check app.R makes, repeated here only because this file fails earlier.
if (!exists("read_csv_file") || !exists("drop_total_rows")) {
  stop(
    "R/1_data.R cannot run because R/0_utils.R was not loaded.\n",
    "Shiny loads every .R file in R/ automatically, in filename order, so if\n",
    "0_utils.R did not run it was not deployed. Check that it is committed to\n",
    "git and included in the deployment.",
    call. = FALSE
  )
}


# -----------------------------------------------------------------------------
# 1. READ THE FILES
# -----------------------------------------------------------------------------
df_query_summary <- read_csv_file(QUERY_SUMMARY_FILE)
df_study_runs    <- read_csv_file(STUDY_LEVEL_FILE)
df_query_detail  <- read_csv_file(QUERY_DETAIL_FILE)
df_access        <- read_csv_file(ACCESS_COUNTS_FILE)
df_query_defs    <- read_csv_file(QUERY_DEFS_FILE)


# The per-study file is the benchmark's main output. If it is missing (for
# example just before a fresh benchmark run) the app must still start, because
# the Live Impact page does not use it at all. Query Details and Sustainability
# simply show no data until a benchmark has been run.
if (is.null(df_study_runs)) {
  message("No per-study results file yet: ", STUDY_LEVEL_FILE, "\n",
          "  Query Details and Sustainability stay empty until you run:\n",
          "  Rscript --no-init-file scripts/top_accessed_studies.R")
  df_study_runs <- data.frame(
    Study          = character(0),
    Before_Time_ms = numeric(0),
    stringsAsFactors = FALSE
  )
}

# Print which files were loaded, so the console says plainly what you are
# looking at. A missing optional file shows as "(not found)".
data_files <- c(
  "per query"         = QUERY_SUMMARY_FILE,
  "per study"         = STUDY_LEVEL_FILE,
  "per study + query" = QUERY_DETAIL_FILE,
  "access counts"     = ACCESS_COUNTS_FILE,
  "SQL pairs"         = QUERY_DEFS_FILE
)

message("FINN-Tuner data files:")
for (label in names(data_files)) {
  path <- data_files[[label]]
  message("  ", format(label, width = 18), path,
          if (file.exists(path)) "" else "   (not found)")
}


# -----------------------------------------------------------------------------
# 2. TIDY UP THE PER-STUDY TABLE
# -----------------------------------------------------------------------------
# Some result files carry a summary row where the study name is "TOTAL".
# We always add our own totals up in R, so that row is dropped here to stop it
# being counted twice.
df_study_runs <- drop_total_rows(df_study_runs, "Study")


# -----------------------------------------------------------------------------
# KEEP ONLY THE STUDIES THAT WERE ACTUALLY MEASURED
# -----------------------------------------------------------------------------
# The benchmark writes a row for EVERY study in the cohort, not just the ones
# it managed to measure. A study it could not finish gets a name ending in "*"
# and empty metric columns.
#
# WHY THIS MATTERS: on 11 Nov 2026 the cohort was 200 studies, of which 56 were
# measured and 144 failed. Those 144 empty rows still carried an access_count,
# so "Total runs" counted the opens of studies we had no measurement for -
# 46'793 instead of 46'069 - and every per-run average was divided by the
# wrong number. The timings themselves were never affected, because the sums
# all use na.rm = TRUE.
#
# These three counts are kept so the dashboard can say how complete the run is
# rather than quietly showing a part of it.
STUDIES_IN_COHORT <- nrow(df_study_runs)

name_is_incomplete <- grepl("\\*\\s*$", df_study_runs$Study)
has_a_measurement  <- is.finite(suppressWarnings(as.numeric(df_study_runs$Before_Time_ms))) &
                      suppressWarnings(as.numeric(df_study_runs$Before_Time_ms)) > 0

df_study_runs <- df_study_runs[has_a_measurement & !name_is_incomplete, , drop = FALSE]

STUDIES_MEASURED <- nrow(df_study_runs)
STUDIES_FAILED   <- STUDIES_IN_COHORT - STUDIES_MEASURED

if (STUDIES_FAILED > 0) {
  message("  NOTE: ", STUDIES_FAILED, " of ", STUDIES_IN_COHORT,
          " studies in the cohort have no usable measurement and are excluded.")
}


# Same idea for the detailed table.
if (!is.null(df_query_detail)) {
  df_query_detail <- drop_total_rows(df_query_detail, "Query_Name")
}
if (!is.null(df_query_summary)) {
  df_query_summary <- drop_total_rows(df_query_summary, "Query_Name")
}


# Show only the queries named in new_query_definitions.csv. That file is the
# single list of what is being tested, so a query that is not in it (left over
# from an older benchmark) never reaches Query Details or Sustainability.
keep_defined_queries <- function(table_in) {
  if (is.null(table_in) || is.null(df_query_defs) ||
      !"query_name" %in% names(df_query_defs) ||
      !"Query_Name" %in% names(table_in)) {
    return(table_in)
  }
  defined <- trimws(as.character(df_query_defs$query_name))
  table_in[trimws(as.character(table_in$Query_Name)) %in% defined, , drop = FALSE]
}

df_query_detail  <- keep_defined_queries(df_query_detail)
df_query_summary <- keep_defined_queries(df_query_summary)


# -----------------------------------------------------------------------------
# 3. HOW OFTEN IS EACH STUDY OPENED?
# -----------------------------------------------------------------------------
# The benchmark measures ONE run of each study.  The real-world impact is that
# one run multiplied by how many times users actually open the study.
# That count lives in a separate file, so we join it on here.
#
# The access file names its columns STUDY_NUMBER and NO_OF_TIME_FILE_ACCESSED.
add_access_counts <- function(studies, access) {

  # No access file?  Then we have no idea how often anything is opened.
  # Use 1, which means "report the single measured run as-is".
  if (is.null(access) ||
      !all(c("STUDY_NUMBER", "NO_OF_TIME_FILE_ACCESSED") %in% names(access))) {
    studies$access_count <- rep(1L, nrow(studies))
    return(studies)
  }

  lookup <- data.frame(
    Study        = trimws(as.character(access$STUDY_NUMBER)),
    access_count = suppressWarnings(as.numeric(access$NO_OF_TIME_FILE_ACCESSED)),
    stringsAsFactors = FALSE
  )

  # One row per study, just in case the file has duplicates.
  lookup <- lookup[!duplicated(lookup$Study), , drop = FALSE]

  studies <- merge(studies, lookup, by = "Study", all.x = TRUE, sort = FALSE)

  # A study we have no count for is treated as opened once.
  missing_count <- is.na(studies$access_count) | studies$access_count < 0
  studies$access_count[missing_count] <- 1

  studies
}


# -----------------------------------------------------------------------------
# 4. BUILD THE MAIN DASHBOARD TABLE
# -----------------------------------------------------------------------------
# The main dashboard shows CUMULATIVE impact: one measured run multiplied by
# how often the study is opened.
#
# There are two kinds of per-study file and they must be handled differently:
#
#   a) A file that ALREADY has an access_count column (live_study_data.csv).
#      live_study_data.R did the multiplying before writing it out, so the
#      numbers in it are already cumulative.  Multiplying again would count
#      every run twice.
#
#   b) A file with no access_count column (top_accessed_studies.csv and
#      total_all_studies.csv).  These hold one plain run per study, so we join
#      the counts on and do the multiplying here.
#
# Either way df_dashboard ends up meaning the same thing.

# These are the columns that scale with the number of runs.  Percentages and
# the warehouse rates do NOT scale, so they are deliberately not in this list.
SCALABLE_COLUMNS <- c(
  "Before_Time_ms", "After_Time_ms", "Saved_Time_ms",
  "Before_Cost_CHF", "After_Cost_CHF", "Saved_Cost_CHF",
  "Before_CO2_kg",  "After_CO2_kg",  "Saved_CO2_kg"
)

build_dashboard_table <- function(studies, access) {

  already_scaled <- "access_count" %in% names(studies)

  if (already_scaled) {
    # Case (a).  Just clean the count column up and leave the numbers alone.
    studies$access_count <- suppressWarnings(as.numeric(studies$access_count))
    bad_count <- is.na(studies$access_count) | studies$access_count < 0
    studies$access_count[bad_count] <- 0
    return(studies)
  }

  # Case (b).  Join the counts on, then multiply.
  studies <- add_access_counts(studies, access)

  for (column_name in SCALABLE_COLUMNS) {
    if (column_name %in% names(studies)) {
      studies[[column_name]] <- studies[[column_name]] * studies$access_count
    }
  }

  studies
}

df_dashboard <- build_dashboard_table(df_study_runs, df_access)


# -----------------------------------------------------------------------------
# 5. A FALLBACK FOR THE PER-QUERY TABLE
# -----------------------------------------------------------------------------
# The Sustainability page and the FINN chatbot work per query.  If no per-query
# summary file exists we build one by adding the detailed table up ourselves,
# so those pages still have something real to show instead of being empty.
if (is.null(df_query_summary) && !is.null(df_query_detail)) {

  message("No per-query summary file found - adding the detailed table up instead.")

  grouped <- split(df_query_detail, df_query_detail$Query_Name)

  df_query_summary <- do.call(rbind, lapply(names(grouped), function(query_name) {

    rows <- grouped[[query_name]]

    sum_or_na <- function(column_name) {
      if (column_name %in% names(rows)) sum(rows[[column_name]], na.rm = TRUE) else NA_real_
    }

    before_ms <- sum_or_na("Before_Time_ms")
    saved_ms  <- sum_or_na("Saved_Time_ms")

    data.frame(
      Query_Name      = query_name,
      Studies_Counted = nrow(rows),
      Before_Time_ms  = before_ms,
      After_Time_ms   = sum_or_na("After_Time_ms"),
      Saved_Time_ms   = saved_ms,
      Saved_Time_Pct  = weighted_pct(saved_ms, before_ms),
      Before_Cost_CHF = sum_or_na("Before_Cost_CHF"),
      After_Cost_CHF  = sum_or_na("After_Cost_CHF"),
      Saved_Cost_CHF  = sum_or_na("Saved_Cost_CHF"),
      Before_CO2_kg   = sum_or_na("Before_CO2_kg"),
      After_CO2_kg    = sum_or_na("After_CO2_kg"),
      Saved_CO2_kg    = sum_or_na("Saved_CO2_kg"),
      stringsAsFactors = FALSE
    )
  }))
}


# -----------------------------------------------------------------------------
# 6. MAKE SURE THE COLUMNS THE PAGES EXPECT ARE THERE
# -----------------------------------------------------------------------------
# Different result files carry slightly different columns.  Rather than let a
# page fall over on a missing column, fill the gaps in once, here.

# Columns every page may ask for.
EXPECTED_COLUMNS <- c(
  "Before_Time_ms", "After_Time_ms", "Saved_Time_ms", "Saved_Time_Pct",
  "Before_Cost_CHF", "After_Cost_CHF", "Saved_Cost_CHF", "Saved_Cost_Pct",
  "Before_CO2_kg", "After_CO2_kg", "Saved_CO2_kg", "Saved_CO2_Pct",
  "Credits_Per_Hour", "Cost_Per_Credit", "CO2_Factor"
)

fill_missing_columns <- function(table_in) {

  if (is.null(table_in)) {
    return(NULL)
  }

  for (column_name in EXPECTED_COLUMNS) {
    if (!column_name %in% names(table_in)) {
      table_in[[column_name]] <- rep(NA_real_, nrow(table_in))
    }
  }

  # An empty table (no benchmark run yet) has no rows to fill rates into.
  if (nrow(table_in) == 0) {
    return(table_in)
  }

  # The rate columns have a sensible default if the file did not record them.
  if (all(is.na(table_in$Credits_Per_Hour))) {
    table_in$Credits_Per_Hour <- DEFAULT_CREDITS_PER_HOUR
  }
  if (all(is.na(table_in$Cost_Per_Credit))) {
    table_in$Cost_Per_Credit <- DEFAULT_COST_PER_CREDIT
  }
  if (all(is.na(table_in$CO2_Factor))) {
    table_in$CO2_Factor <- DEFAULT_CO2_FACTOR
  }

  # A percentage column can be worked out from the figures either side of it.
  # Doing it here means a file that only stored the raw numbers still shows
  # percentages - including negative ones, where the query got slower.
  #
  # Each row below is: the "saved" column, the "before" column, and the
  # percentage column to fill in from them.
  percent_columns <- list(
    c("Saved_Time_ms",  "Before_Time_ms",  "Saved_Time_Pct"),
    c("Saved_Cost_CHF", "Before_Cost_CHF", "Saved_Cost_Pct"),
    c("Saved_CO2_kg",   "Before_CO2_kg",   "Saved_CO2_Pct")
  )

  for (trio in percent_columns) {

    saved_col  <- trio[1]
    before_col <- trio[2]
    pct_col    <- trio[3]

    # Only fill it in if the file did not already have it.
    needs_filling <- all(is.na(table_in[[pct_col]])) &&
                     !all(is.na(table_in[[saved_col]]))

    if (needs_filling) {
      before <- table_in[[before_col]]
      saved  <- table_in[[saved_col]]
      table_in[[pct_col]] <- ifelse(is.finite(before) & before > 0,
                                    saved / before * 100,
                                    NA_real_)
    }
  }

  table_in
}

df_dashboard     <- fill_missing_columns(df_dashboard)
df_study_runs    <- fill_missing_columns(df_study_runs)
df_query_detail  <- fill_missing_columns(df_query_detail)
df_query_summary <- fill_missing_columns(df_query_summary)


# -----------------------------------------------------------------------------
# 7. A NAME COLUMN FOR EVERY TABLE
# -----------------------------------------------------------------------------
# Some pages ask for Study, some ask for Query_Name.  Give every table both,
# so no page can fall over just because its file is keyed the other way round.
add_missing_key_column <- function(table_in) {

  if (is.null(table_in)) {
    return(NULL)
  }
  if (!"Study" %in% names(table_in) && "Query_Name" %in% names(table_in)) {
    table_in$Study <- table_in$Query_Name
  }
  if (!"Query_Name" %in% names(table_in) && "Study" %in% names(table_in)) {
    table_in$Query_Name <- table_in$Study
  }

  table_in
}

df_dashboard     <- add_missing_key_column(df_dashboard)
df_study_runs    <- add_missing_key_column(df_study_runs)
df_query_detail  <- add_missing_key_column(df_query_detail)
df_query_summary <- add_missing_key_column(df_query_summary)
