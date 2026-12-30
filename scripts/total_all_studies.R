#By Kshitij Jadhav

# ══════════════════════════════════════════════════════════════════════════════
# total_all_studies.R — benchmark every study, one averaged row per study
#
# For each study:
#   every old/new query pair in new_query_definitions.csv is run NUM_RUNS times,
#   the mean runtime of each is taken, and those per-query means are AVERAGED
#   into a single figure for the study. Cost and CO2 are derived from it.
#
# Three outputs, all created on first run; see RESULTS_CSV below for why these
# filenames and not total_all_studies.csv:
#
#   optimized_queries.csv            one appended row per study, no Query_Name
#   optimized_queries_by_query.csv   one appended row per study AND query pair
#   ..._by_query_totals.csv          one row per query, REWRITTEN each study,
#                                    holding that query's running total across
#                                    every study measured so far
#
# The totals file is a pure rollup of the by-query file — it is recomputed from
# it rather than incremented — so it cannot drift, and a study that gets re-run
# is counted once, not twice.
#
# If anything goes wrong for a study — a failed query, a dropped connection —
# the study is still written, with a star appended to its id (BO42353*), and
# the run moves on to the next study. No study is ever skipped because of an
# error, and a starred study is retried automatically on the next run.
#
#   Rscript --no-init-file total_all_studies.R
#
# --no-init-file skips .Rprofile so renv does not repoint the library path at
# the (empty) project library. .Renviron is still read, so the Snowflake
# credentials below are picked up.
# ══════════════════════════════════════════════════════════════════════════════

source("scripts/snowflake_helpers.R")

# Write small numbers in full rather than as 6e-04. R picks scientific notation
# whenever it is shorter, which is how "0.000622" ends up in the CSV as
# "6.22e-04"; a large scipen penalty makes fixed notation always win.
options(scipen = 999)


# ══════════════════════════════════════════════════════════════════════════════
# CONFIGURATION
# ══════════════════════════════════════════════════════════════════════════════
# Every setting can be overridden by an environment variable, so nothing here
# has to be edited to run this somewhere else.

env_chr <- function(name, default) {
  value <- trimws(Sys.getenv(name, ""))
  if (nzchar(value)) value else default
}
env_num <- function(name, default) {
  value <- suppressWarnings(as.numeric(env_chr(name, NA_character_)))
  if (length(value) == 1L && !is.na(value)) value else default
}

# Relative to the PROJECT ROOT - run from there, not from inside scripts/.
QUERY_DEFS_CSV <- env_chr("QUERY_DEFS_CSV", "data/new_query_definitions.csv")

# Deliberately NOT total_all_studies.csv. That file holds the earlier
# experiment — 9 query pairs against the *_CACHE tables in PDIL_PROD — and the
# pairs in new_query_definitions.csv are now the hand-optimized *_FINAL table
# functions in PDIL_DEV_DCH04. Appending the second set to the first would
# interleave two different experiments in one file with no column telling them
# apart, and nothing could separate them afterwards.
#
# To extend the old dataset instead, set RESULTS_CSV=total_all_studies.csv and
# QUERY_RESULTS_CSV=query_level_all_studies.csv explicitly.
RESULTS_CSV <- env_chr("RESULTS_CSV", "data/optimized_queries.csv")

# The per-query detail behind each study row — one row per query pair instead
# of one averaged row per study. Same shape as the file the dashboard's Query
# Details page reads (query_level_all_studies.csv), under a new name so the two
# experiments stay apart. An empty value switches the file off.
QUERY_RESULTS_CSV <- env_chr("QUERY_RESULTS_CSV", "data/optimized_queries_by_query.csv")

# The per-query rollup: one row per query name, carrying the SUM of that query's
# runtime / cost / CO2 over every study in QUERY_RESULTS_CSV. If MISSINGLAB_RANGES
# took 10 s in one study and 15 s in the next, its row reads 25 s.
#
# Unlike the other two files this one is rewritten, not appended — a query's row
# is restated after every study. It is recomputed from QUERY_RESULTS_CSV each
# time rather than added to in place, which is what makes it idempotent: a study
# whose starred row is re-run has its old query rows purged first, so it
# contributes once however many times it is attempted. That also means the
# totals need the detail file; with QUERY_RESULTS_CSV empty there is no ledger
# to roll up and this file is skipped.
QUERY_TOTALS_CSV <- env_chr("QUERY_TOTALS_CSV", "data/optimized_queries_by_query_totals.csv")

# Timed executions of each query. Three is the floor — fewer would not average
# out warm-up noise — so a smaller value is raised rather than honoured.
NUM_RUNS <- max(3L, as.integer(env_num("NUM_RUNS", 3)))

# Cost / carbon constants. Derivations are in documentation.md.
CREDITS_PER_HOUR <- env_num("CREDITS_PER_HOUR", 16)     # X-Large warehouse DCH_PROD_DIS_5 (was 4, Medium)
COST_PER_CREDIT  <- env_num("COST_PER_CREDIT",  2.64)   # CHF per credit
CO2_FACTOR       <- env_num("CO2_FACTOR",       0.4665) # kg CO2e per credit

# Only the first column of the result is read, so an override may name it
# anything.
STUDIES_SQL <- env_chr("STUDIES_SQL", paste(
  "SELECT DISTINCT study_number",
  "FROM PDIL_PROD.DIS_CORE_DCHADDONS_DOLPHIN_DATA.DOLPHIN_USER_TRACKER_PROD",
  "WHERE app_name = 'study_metrics'",
  "ORDER BY study_number"
))

# Cap a single batch; unset means "every study that has no completed row yet".
STUDY_LIMIT <- env_num("STUDY_LIMIT", NA_real_)

# Benchmark a random subset of the studies rather than all of them. Unset means
# all of them, as before.
#
# The cohort is drawn once and written to STUDY_SAMPLE_FILE. A later run that
# finds that file reuses the cohort instead of drawing a new one, so a batch
# interrupted after ten studies resumes on the same fifty it started with
# rather than wandering onto a fresh random fifty. Delete the file to draw
# again; STUDY_SEED only matters for the first draw.
STUDY_SAMPLE      <- env_num("STUDY_SAMPLE", NA_real_)
STUDY_SEED        <- env_num("STUDY_SEED",   NA_real_)
STUDY_SAMPLE_FILE <- env_chr("STUDY_SAMPLE_FILE", "")

# Output columns, declared once so the file writer and the schema check on an
# existing file can never drift apart. No Query_Name: a row is a whole study.
RESULT_COLUMNS <- c(
  "Study",
  "Before_Time_ms",  "After_Time_ms",  "Saved_Time_ms",  "Saved_Time_Pct",
  "Before_Cost_CHF", "After_Cost_CHF", "Saved_Cost_CHF", "Saved_Cost_Pct",
  "Before_CO2_kg",   "After_CO2_kg",   "Saved_CO2_kg",   "Saved_CO2_Pct",
  "Credits_Per_Hour", "Cost_Per_Credit", "CO2_Factor",
  "Timestamp"
)

# Same schema, plus the query name. Derived rather than retyped so the two
# files cannot drift apart.
QUERY_RESULT_COLUMNS <- append(RESULT_COLUMNS, "Query_Name", after = 1)

# The rollup: the same metric columns again, but keyed on the query instead of
# the study, and with the number of studies behind each sum — without it a row
# reading 25000 ms says nothing about whether that is two studies or twenty.
QUERY_TOTAL_COLUMNS <- c("Query_Name", "Studies_Counted",
                         setdiff(RESULT_COLUMNS, "Study"))

REQUIRED_DEF_COLUMNS <- c("query_name", "query_old", "query_new")
TIMESTAMP_FORMAT     <- "%Y-%m-%d %H:%M:%S"
MS_PER_HOUR          <- 3600000


# ══════════════════════════════════════════════════════════════════════════════
# SMALL HELPERS
# ══════════════════════════════════════════════════════════════════════════════

rule       <- function() cat(strrep("=", 78), "\n", sep = "")
is_filled  <- function(x) !is.na(x) & nzchar(trimws(x))

# "BO42353*" -> "BO42353". The star is a display marker; the bare id is the key
# used for matching against Snowflake and for de-duplicating rows.
base_study <- function(x) sub("\\*+$", "", trimws(x))

# Cost and CO2 are both linear in runtime, which is why the averaged study
# figures below can be derived from the averaged runtimes.
cost_chf <- function(ms) (ms / MS_PER_HOUR) * CREDITS_PER_HOUR * COST_PER_CREDIT
co2_kg   <- function(ms) (ms / MS_PER_HOUR) * CREDITS_PER_HOUR * CO2_FACTOR

# Guarded so a zero or non-finite baseline gives NA rather than NaN/Inf.
pct_saved <- function(before, after) {
  if (!is.finite(before) || before == 0) return(NA_real_)
  (before - after) / before * 100
}


# ══════════════════════════════════════════════════════════════════════════════
# CONNECTION
# ══════════════════════════════════════════════════════════════════════════════
# `con` is reassigned by reconnect(), so it lives at the top level.

con <- NULL

open_connection <- function() {
  connect_snowflake(
    server    = Sys.getenv("SNOWFLAKE_SERVER"),
    user      = Sys.getenv("SNOWFLAKE_USER"),
    password  = Sys.getenv("SNOWFLAKE_PASSWORD"),
    db        = Sys.getenv("SNOWFLAKE_DATABASE"),
    warehouse = env_chr("BENCHMARK_WAREHOUSE", "DCH_PROD_DIS_5"),
    role      = Sys.getenv("SNOWFLAKE_ROLE")
  )
}

# Snowflake serves a repeated identical query straight from its result cache,
# which would make every "after" run look instant. The setting lives for the
# life of the session, so it is applied once per connection — NOT inside the
# timing loop — and must be re-applied after every reconnect.
disable_result_cache <- function() {
  tryCatch(
    query_snowflake(
      "ALTER SESSION SET USE_CACHED_RESULT = FALSE", custom_connection = con),
    error = function(e) {
      cat("    WARNING: could not disable the result cache — timings may be ",
          "optimistic: ", conditionMessage(e), "\n", sep = "")
    }
  )
}

# Throws if a fresh connection cannot be opened; the caller turns that into a
# starred study rather than letting it end the run.
reconnect <- function() {
  try(disconnect_snowflake(con), silent = TRUE)
  con <<- open_connection()
  disable_result_cache()
  invisible(NULL)
}

close_connection <- function() {
  try(disconnect_snowflake(con), silent = TRUE)
  invisible(NULL)
}


# ══════════════════════════════════════════════════════════════════════════════
# TIMING
# ══════════════════════════════════════════════════════════════════════════════

# Run the query once and return how long it took, in ms. Throws on failure.
time_once <- function(sql) {
  started <- Sys.time()
  query_snowflake(sql, custom_connection = con)
  as.numeric(difftime(Sys.time(), started, units = "secs")) * 1000
}

# Mean of NUM_RUNS timed executions.
#
# A run that fails is retried once on a fresh connection and the failed attempt
# is discarded, so a dropped VPN costs one run rather than the whole study — and
# the recorded time never includes the reconnect. If the retry also fails this
# throws, and the study is starred.
time_query_ms <- function(sql) {
  times <- numeric(NUM_RUNS)
  for (i in seq_len(NUM_RUNS)) {
    times[i] <- tryCatch(time_once(sql), error = function(e) {
      cat("      run ", i, " failed (", conditionMessage(e),
          ") — reconnecting and retrying\n", sep = "")
      reconnect()
      time_once(sql)
    })
    cat(sprintf("      run %d/%d  %10.1f ms\n", i, NUM_RUNS, times[i]))
  }
  mean(times)
}


# ══════════════════════════════════════════════════════════════════════════════
# RESULTS FILE
# ══════════════════════════════════════════════════════════════════════════════
# The file is APPENDED to: each finished study adds exactly one line, so a run
# only ever costs the studies it actually measures. Nothing already recorded is
# recalculated or rewritten.
#
# There is one deliberate exception, done once at startup: if a previous run
# left starred (incomplete) rows for studies this run is about to retry, those
# stale lines are removed first — otherwise the retry would append a second row
# for the same study.

read_existing <- function() {
  if (!file.exists(RESULTS_CSV) || file.size(RESULTS_CSV) == 0) return(NULL)
  d <- read.csv(RESULTS_CSV, stringsAsFactors = FALSE, check.names = FALSE)

  # A file written before Query_Name was dropped has a different column set.
  # Mixing the two would misalign every field, so refuse rather than corrupt it.
  if (!identical(names(d), RESULT_COLUMNS)) {
    stop(
      RESULTS_CSV, " has a different set of columns.\n",
      "  found   : ", paste(names(d), collapse = ", "), "\n",
      "  expected: ", paste(RESULT_COLUMNS, collapse = ", "), "\n",
      "Rename or delete the old file and re-run to start a fresh one.",
      call. = FALSE
    )
  }
  d
}

# R does not add a trailing newline after the last row it writes, and a run
# killed mid-write may leave none either. Without this the next appended row
# would be glued onto the end of the previous one.
ensure_trailing_newline <- function(path) {
  if (!file.exists(path) || file.size(path) == 0) return(invisible(NULL))
  con_r <- file(path, "rb")
  seek(con_r, where = file.size(path) - 1)
  last <- readBin(con_r, "raw", n = 1)
  close(con_r)
  if (!identical(last, as.raw(0x0a))) cat("\n", file = path, append = TRUE)
  invisible(NULL)
}

# Used only for the one-off startup purge described above. Takes the path and
# column set so the same code serves RESULTS_CSV and QUERY_RESULTS_CSV.
rewrite_all <- function(df, path = RESULTS_CSV, cols = RESULT_COLUMNS) {
  tmp <- paste0(path, ".tmp")
  write.csv(df[, cols, drop = FALSE], tmp, row.names = FALSE, na = "")
  if (!suppressWarnings(file.rename(tmp, path))) {          # can refuse on Windows
    file.copy(tmp, path, overwrite = TRUE)
    unlink(tmp)
  }
  invisible(NULL)
}

# Append one study. write.table's defaults here match write.csv's, so appended
# lines are quoted exactly like the header written on the first call.
append_row <- function(row, path = RESULTS_CSV, cols = RESULT_COLUMNS) {
  fresh <- !file.exists(path) || file.size(path) == 0
  if (!fresh) ensure_trailing_newline(path)
  write.table(
    row[, cols, drop = FALSE], path,
    sep = ",", na = "", qmethod = "double",
    row.names = FALSE, col.names = fresh, append = !fresh
  )
  invisible(NULL)
}

# One study's row. `incomplete` appends the star.
build_row <- function(study, before_ms, after_ms, incomplete) {
  saved_ms <- before_ms - after_ms
  data.frame(
    Study = paste0(study, if (incomplete) "*" else ""),

    Before_Time_ms = round(before_ms, 2),
    After_Time_ms  = round(after_ms,  2),
    Saved_Time_ms  = round(saved_ms,  2),
    Saved_Time_Pct = round(pct_saved(before_ms, after_ms), 2),

    Before_Cost_CHF = round(cost_chf(before_ms), 6),
    After_Cost_CHF  = round(cost_chf(after_ms),  6),
    Saved_Cost_CHF  = round(cost_chf(saved_ms),  6),
    Saved_Cost_Pct  = round(pct_saved(cost_chf(before_ms), cost_chf(after_ms)), 2),

    Before_CO2_kg = round(co2_kg(before_ms), 6),
    After_CO2_kg  = round(co2_kg(after_ms),  6),
    Saved_CO2_kg  = round(co2_kg(saved_ms),  6),
    Saved_CO2_Pct = round(pct_saved(co2_kg(before_ms), co2_kg(after_ms)), 2),

    Credits_Per_Hour = CREDITS_PER_HOUR,
    Cost_Per_Credit  = COST_PER_CREDIT,
    CO2_Factor       = CO2_FACTOR,

    Timestamp = format(Sys.time(), TIMESTAMP_FORMAT),
    stringsAsFactors = FALSE
  )
}

# A study where nothing at all could be measured. Still recorded, so the run is
# a complete account of every study it attempted. build_row() already yields
# NA for every measured column when handed NA runtimes — blanking them again by
# hand would turn the numeric columns logical and upset the later rbind.
empty_row <- function(study) build_row(study, NA_real_, NA_real_, incomplete = TRUE)

# One query pair's row for QUERY_RESULTS_CSV. Wraps build_row() rather than
# repeating its sixteen metric expressions, so a change to the cost or CO2 maths
# lands in both files at once. incomplete = FALSE deliberately: the star means
# "some of this study's query pairs failed", which says nothing about a single
# query, and a starred name here would not match the study it belongs to.
build_query_row <- function(study, query_name, before_ms, after_ms) {
  row <- build_row(study, before_ms, after_ms, incomplete = FALSE)
  cbind(row[1], Query_Name = query_name, row[-1], stringsAsFactors = FALSE)
}

# One query's running total for QUERY_TOTALS_CSV. build_row() again, so the cost
# and CO2 maths is written once for all three files — handing it the SUMMED
# runtimes rather than one study's gives the summed cost and CO2, both being
# linear in time. The percentages come out recomputed from the sums, which is
# the right figure: the mean of per-study percentages is not the percentage of
# their totals, and a slow study should weigh more than a fast one.
build_query_total_row <- function(query_name, before_ms, after_ms, n_studies) {
  row <- build_row(query_name, before_ms, after_ms, incomplete = FALSE)
  names(row)[1] <- "Query_Name"
  cbind(row[1], Studies_Counted = n_studies, row[-1], stringsAsFactors = FALSE)
}

# Recompute QUERY_TOTALS_CSV from QUERY_RESULTS_CSV in full and overwrite it.
#
# Rebuilding rather than incrementing is deliberate. A file read and a few dozen
# sums cost nothing next to the minutes of Snowflake time either side of them,
# and in exchange the totals are always exactly the rollup of the detail rows on
# disk — after a crash, after a starred study is re-run and its old query rows
# purged, or after the file is deleted by hand. Nothing to resync.
#
# Returns TRUE if a file was written. Throws if the ledger is unreadable; the
# caller treats that as a warning, like the other two writes.
write_query_totals <- function() {
  if (!nzchar(QUERY_TOTALS_CSV) || !nzchar(QUERY_RESULTS_CSV)) return(invisible(FALSE))
  if (!file.exists(QUERY_RESULTS_CSV) || file.size(QUERY_RESULTS_CSV) == 0) {
    return(invisible(FALSE))
  }

  d <- read.csv(QUERY_RESULTS_CSV, stringsAsFactors = FALSE, check.names = FALSE)
  if (!identical(names(d), QUERY_RESULT_COLUMNS)) {
    stop(QUERY_RESULTS_CSV, " has a different set of columns, so it cannot be ",
         "rolled up:\n  found   : ", paste(names(d), collapse = ", "),
         "\n  expected: ", paste(QUERY_RESULT_COLUMNS, collapse = ", "),
         call. = FALSE)
  }

  # Only measured rows contribute. A blank runtime would poison the whole sum
  # with NA, and na.rm would instead silently total a different set of studies
  # for each metric.
  d$Before_Time_ms <- suppressWarnings(as.numeric(d$Before_Time_ms))
  d$After_Time_ms  <- suppressWarnings(as.numeric(d$After_Time_ms))
  d <- d[is.finite(d$Before_Time_ms) & is.finite(d$After_Time_ms), , drop = FALSE]
  if (nrow(d) == 0) return(invisible(FALSE))

  # Config order first, so the file lists queries the way the dashboard and
  # new_query_definitions.csv do; anything else found in the ledger — a renamed
  # or retired query from an earlier run — follows rather than being dropped.
  ordered_names <- c(intersect(query_defs$query_name, d$Query_Name),
                     setdiff(unique(d$Query_Name), query_defs$query_name))

  totals <- lapply(ordered_names, function(query_name) {
    hit <- d[d$Query_Name == query_name, , drop = FALSE]
    build_query_total_row(
      query_name = query_name,
      before_ms  = sum(hit$Before_Time_ms),
      after_ms   = sum(hit$After_Time_ms),
      n_studies  = length(unique(base_study(hit$Study)))
    )
  })

  rewrite_all(do.call(rbind, totals), QUERY_TOTALS_CSV, QUERY_TOTAL_COLUMNS)
  invisible(TRUE)
}


# ══════════════════════════════════════════════════════════════════════════════
# LOAD QUERY DEFINITIONS
# ══════════════════════════════════════════════════════════════════════════════

rule()
cat("TOTAL ALL STUDIES — average runtime / cost / CO2 per study\n")
rule()

if (!file.exists(QUERY_DEFS_CSV)) {
  stop("Query definitions not found: ", QUERY_DEFS_CSV, call. = FALSE)
}

query_defs <- read.csv(QUERY_DEFS_CSV, stringsAsFactors = FALSE)

missing_columns <- setdiff(REQUIRED_DEF_COLUMNS, names(query_defs))
if (length(missing_columns) > 0) {
  stop(QUERY_DEFS_CSV, " is missing required columns: ",
       paste(missing_columns, collapse = ", "), call. = FALSE)
}

# Keep only complete definitions, so sprintf() below never receives an NA.
query_defs <- query_defs[REQUIRED_DEF_COLUMNS]
query_defs <- query_defs[
  is_filled(query_defs$query_name) &
  is_filled(query_defs$query_old) &
  is_filled(query_defs$query_new), , drop = FALSE]

if (nrow(query_defs) == 0) {
  stop("No usable query pairs in ", QUERY_DEFS_CSV, call. = FALSE)
}

cat("Query pairs   : ", nrow(query_defs), " (from ", QUERY_DEFS_CSV, ")\n", sep = "")
cat("Runs per query: ", NUM_RUNS, " old + ", NUM_RUNS, " new\n", sep = "")
cat("Results file  : ", RESULTS_CSV, "\n", sep = "")
cat("Query detail  : ",
    if (nzchar(QUERY_RESULTS_CSV)) QUERY_RESULTS_CSV else "not written",
    "\n", sep = "")
cat("Query totals  : ",
    if (!nzchar(QUERY_TOTALS_CSV)) "not written"
    else if (!nzchar(QUERY_RESULTS_CSV)) "not written (needs QUERY_RESULTS_CSV)"
    else QUERY_TOTALS_CSV,
    "\n", sep = "")

if (nzchar(QUERY_TOTALS_CSV) && !nzchar(QUERY_RESULTS_CSV)) {
  cat("  WARNING: the per-query totals are rolled up from the per-query detail\n",
      "  file, so QUERY_TOTALS_CSV does nothing while QUERY_RESULTS_CSV is\n",
      "  empty. Set QUERY_RESULTS_CSV to a filename to get both.\n", sep = "")
}


# ══════════════════════════════════════════════════════════════════════════════
# SCAN THE EXISTING RESULTS — this is what makes the run resume
# ══════════════════════════════════════════════════════════════════════════════
# A study counts as done only if its row carries no star. Starred rows are
# incomplete, so those studies go back into the queue and are measured again.

existing  <- read_existing()
completed <- character(0)

if (!is.null(existing)) {
  starred   <- grepl("\\*$", trimws(existing$Study))
  completed <- unique(base_study(existing$Study[!starred]))
  cat("Existing rows : ", nrow(existing), " (", length(completed), " complete, ",
      sum(starred), " incomplete)\n", sep = "")
}


# ══════════════════════════════════════════════════════════════════════════════
# CONNECT AND PICK THE STUDIES TO RUN
# ══════════════════════════════════════════════════════════════════════════════

cat("\nConnecting to Snowflake...\n")
con <- open_connection()
disable_result_cache()
cat("Connected.\n")

studies_result <- query_snowflake(STUDIES_SQL, custom_connection = con)
all_studies    <- trimws(as.character(studies_result[[1]]))
all_studies    <- unique(all_studies[is_filled(all_studies)])

# ── Narrow to a fixed random cohort, if one was asked for ────────────────────
# Done before the completed studies are subtracted, so the cohort is a property
# of the experiment rather than of how far the last batch happened to get.
if (nzchar(STUDY_SAMPLE_FILE) && file.exists(STUDY_SAMPLE_FILE)) {

  cohort   <- trimws(readLines(STUDY_SAMPLE_FILE, warn = FALSE))
  cohort   <- unique(cohort[is_filled(cohort)])
  vanished <- setdiff(cohort, all_studies)

  cat("\nCohort        : ", length(cohort), " studies read from ",
      STUDY_SAMPLE_FILE, " (delete it to draw a new one)\n", sep = "")
  if (length(vanished) > 0) {
    cat("  WARNING: ", length(vanished), " no longer returned by STUDIES_SQL",
        " and will be skipped: ", paste(vanished, collapse = ", "), "\n", sep = "")
  }
  all_studies <- intersect(cohort, all_studies)

} else if (!is.na(STUDY_SAMPLE) && STUDY_SAMPLE >= 1) {

  wanted <- min(as.integer(STUDY_SAMPLE), length(all_studies))
  if (!is.na(STUDY_SEED)) set.seed(as.integer(STUDY_SEED))
  all_studies <- sort(sample(all_studies, wanted))

  cat("\nCohort        : ", wanted, " studies sampled at random", sep = "")
  if (!is.na(STUDY_SEED)) cat(" (seed ", as.integer(STUDY_SEED), ")", sep = "")
  cat("\n")

  if (nzchar(STUDY_SAMPLE_FILE)) {
    writeLines(all_studies, STUDY_SAMPLE_FILE)
    cat("  cohort written to ", STUDY_SAMPLE_FILE,
        " — later runs reuse it\n", sep = "")
  } else {
    cat("  WARNING: STUDY_SAMPLE_FILE is unset, so an interrupted run will\n",
        "  draw a different cohort when it resumes.\n", sep = "")
  }
}

studies_to_run <- setdiff(all_studies, completed)

if (!is.na(STUDY_LIMIT) && STUDY_LIMIT >= 1) {
  studies_to_run <- head(studies_to_run, as.integer(STUDY_LIMIT))
  cat("STUDY_LIMIT set — capping this batch at ", length(studies_to_run),
      " studies.\n", sep = "")
}

# Drop the stale incomplete rows for the studies this batch is about to redo,
# so their fresh row replaces the old one instead of sitting beside it. Only
# these rows are touched — everything already complete is left exactly as it is,
# and if there is nothing to purge the file is not rewritten at all.
retrying <- character(0)
if (!is.null(existing)) {
  stale <- grepl("\\*$", trimws(existing$Study)) &
           base_study(existing$Study) %in% studies_to_run
  if (any(stale)) {
    retrying <- base_study(existing$Study[stale])
    cat("\nRemoving ", sum(stale), " incomplete row(s) to be re-run: ",
        paste(existing$Study[stale], collapse = ", "), "\n", sep = "")
    rewrite_all(existing[!stale, , drop = FALSE])
  }
}

# Same idea for the per-query file, but keyed on every study in this batch, not
# just the starred ones. A study can reach QUERY_RESULTS_CSV and still be absent
# from RESULTS_CSV — the study row is written first, so a crash in between
# leaves query rows with no study row, and the study gets re-run. Without this
# purge that re-run would append a second set of query rows beside the first.
if (length(studies_to_run) > 0 &&
    file.exists(QUERY_RESULTS_CSV) && file.size(QUERY_RESULTS_CSV) > 0) {
  q_existing <- tryCatch(
    read.csv(QUERY_RESULTS_CSV, stringsAsFactors = FALSE, check.names = FALSE),
    error = function(e) NULL
  )
  if (!is.null(q_existing) && identical(names(q_existing), QUERY_RESULT_COLUMNS)) {
    q_stale <- base_study(q_existing$Study) %in% studies_to_run
    if (any(q_stale)) {
      cat("\nRemoving ", sum(q_stale), " query row(s) for studies being re-run.\n",
          sep = "")
      rewrite_all(q_existing[!q_stale, , drop = FALSE],
                  QUERY_RESULTS_CSV, QUERY_RESULT_COLUMNS)
    }
  } else if (!is.null(q_existing)) {
    cat("\nWARNING: ", QUERY_RESULTS_CSV, " has unexpected columns — leaving it\n",
        "  alone. Rename or delete it to start a clean one.\n", sep = "")
  }
}

# Roll the ledger up once before any benchmarking. Three jobs: it reflects the
# purge above, it brings the totals in line with a detail file that was edited
# or extended by hand, and it is the only write that happens on a batch with
# nothing left to measure — so a re-run with every study already complete still
# rebuilds the totals from the ledger instead of leaving a stale or missing file.
tryCatch({
  if (write_query_totals()) {
    cat("\nPer-query totals refreshed in ", QUERY_TOTALS_CSV,
        " from the existing detail rows.\n", sep = "")
  }
}, error = function(e) {
  cat("\nWARNING: could not refresh ", QUERY_TOTALS_CSV, ": ",
      conditionMessage(e), "\n", sep = "")
})

cat("\nStudies found       : ", length(all_studies),  "\n", sep = "")
cat("Already complete    : ", length(completed), " (skipped, not recalculated)\n", sep = "")
cat("To run now          : ", length(studies_to_run), "\n", sep = "")
if (length(retrying) > 0) {
  cat("  re-running        : ", paste(retrying, collapse = ", "), "\n", sep = "")
}

if (length(all_studies) == 0) {
  cat("\nSTUDIES_SQL returned no studies — nothing to benchmark.\n")
} else if (length(studies_to_run) == 0) {
  cat("\nNothing new to do — every study already has a completed row.\n")
} else {
  cat("\nResuming at: ", studies_to_run[1], "\n", sep = "")
}


# ══════════════════════════════════════════════════════════════════════════════
# BENCHMARK EACH STUDY
# ══════════════════════════════════════════════════════════════════════════════

ok_studies      <- character(0)
starred_studies <- character(0)

for (study_index in seq_along(studies_to_run)) {

  study <- studies_to_run[study_index]

  cat("\n")
  rule()
  cat("Study ", study_index, " of ", length(studies_to_run), ": ", study, "\n", sep = "")
  rule()

  before_times <- numeric(0)   # one mean per successful query pair
  after_times  <- numeric(0)
  query_rows   <- list()       # the same numbers, kept per query for the detail file
  incomplete   <- FALSE        # any failure at all stars the study

  for (def_index in seq_len(nrow(query_defs))) {

    query_name <- query_defs$query_name[def_index]
    cat("\n  [", def_index, "/", nrow(query_defs), "] ", query_name, "\n", sep = "")

    pair <- tryCatch({
      cat("    old query\n")
      before_ms <- time_query_ms(sprintf(query_defs$query_old[def_index], study))
      cat("    new query\n")
      after_ms  <- time_query_ms(sprintf(query_defs$query_new[def_index], study))
      c(before_ms, after_ms)
    }, error = function(e) {
      cat("    FAILED: ", conditionMessage(e), "\n", sep = "")
      NULL
    })

    if (is.null(pair)) {
      incomplete <- TRUE
    } else {
      before_times <- c(before_times, pair[1])
      after_times  <- c(after_times,  pair[2])
      query_rows[[length(query_rows) + 1L]] <-
        build_query_row(study, query_name, pair[1], pair[2])
    }
  }

  # ── The study row: the AVERAGE across the query pairs that ran ──────────────
  # Cost and CO2 are linear in runtime, so converting the averaged runtimes is
  # identical to averaging the per-query cost and CO2 figures.
  if (length(before_times) == 0) {
    cat("\n  Every query failed — recording ", study, "* with no metrics.\n", sep = "")
    row <- empty_row(study)
  } else {
    if (incomplete) {
      cat("\n  WARNING: only ", length(before_times), " of ", nrow(query_defs),
          " query pairs succeeded — recording as ", study, "*.\n", sep = "")
    }
    before_ms <- mean(before_times)
    after_ms  <- mean(after_times)
    row <- build_row(study, before_ms, after_ms, incomplete)

    cat("\n  Averaged over ", length(before_times), " query pairs: ",
        round(before_ms, 2), " ms -> ", round(after_ms, 2), " ms (",
        round(pct_saved(before_ms, after_ms), 2), "% faster)\n", sep = "")
  }

  if (incomplete) starred_studies <- c(starred_studies, study)
  else            ok_studies      <- c(ok_studies, study)

  # Appended the moment the study finishes, so stopping the run at any point
  # keeps every study measured so far and the next run picks up from here.
  # Guarded: a write failure must not end the run.
  tryCatch({
    append_row(row)
    cat("  Appended to ", RESULTS_CSV, "\n", sep = "")
  }, error = function(e) {
    cat("  WARNING: could not write ", RESULTS_CSV, ": ",
        conditionMessage(e), "\n", sep = "")
  })

  # The per-query detail, written after the study row and in one batch. Order
  # matters: resume keys on RESULTS_CSV, so a crash between the two writes must
  # leave a study with no query detail (a gap the dashboard handles) rather than
  # query detail with no study row (which the next run would duplicate).
  # Equally guarded — losing the detail file must not end the run. Skipped
  # entirely when QUERY_RESULTS_CSV is empty, which is the default.
  if (nzchar(QUERY_RESULTS_CSV) && length(query_rows) > 0) {
    tryCatch({
      append_row(do.call(rbind, query_rows), QUERY_RESULTS_CSV, QUERY_RESULT_COLUMNS)
      cat("  Appended ", length(query_rows), " query row(s) to ",
          QUERY_RESULTS_CSV, "\n", sep = "")
    }, error = function(e) {
      cat("  WARNING: could not write ", QUERY_RESULTS_CSV, ": ",
          conditionMessage(e), "\n", sep = "")
    })

    # Restate every query's running total now that this study is in the ledger,
    # so the file is up to date after each study rather than only at the end.
    # Last of the three writes, and equally guarded: it is derived data, and the
    # next study rebuilds it anyway.
    tryCatch({
      if (write_query_totals()) {
        cat("  Rewrote per-query totals in ", QUERY_TOTALS_CSV, "\n", sep = "")
      }
    }, error = function(e) {
      cat("  WARNING: could not write ", QUERY_TOTALS_CSV, ": ",
          conditionMessage(e), "\n", sep = "")
    })
  }
}


# ══════════════════════════════════════════════════════════════════════════════
# SUMMARY
# ══════════════════════════════════════════════════════════════════════════════

final <- tryCatch(read_existing(), error = function(e) NULL)

cat("\n")
rule()
cat("Done. This run added ", length(ok_studies), " complete and ",
    length(starred_studies), " starred.", sep = "")
if (!is.null(final)) cat(" ", nrow(final), " rows now in ", RESULTS_CSV, ".", sep = "")
cat("\n")

# The totals file is small enough to print, and it is the one output that is a
# whole-estate answer rather than a log: which query still costs the most, and
# how much the rewrite took off it.
if (nzchar(QUERY_TOTALS_CSV) && file.exists(QUERY_TOTALS_CSV) &&
    file.size(QUERY_TOTALS_CSV) > 0) {
  totals_final <- tryCatch(
    read.csv(QUERY_TOTALS_CSV, stringsAsFactors = FALSE, check.names = FALSE),
    error = function(e) NULL
  )
  if (!is.null(totals_final) && nrow(totals_final) > 0) {
    cat("\nPer-query totals across every study measured so far (",
        QUERY_TOTALS_CSV, "):\n", sep = "")
    print(totals_final[, c("Query_Name", "Studies_Counted", "Before_Time_ms",
                           "After_Time_ms", "Saved_Time_ms", "Saved_Time_Pct")],
          row.names = FALSE)
  }
}

if (length(starred_studies) > 0) {
  cat("\nStarred (incomplete — re-run automatically next time):\n  ",
      paste0(starred_studies, "*", collapse = ", "), "\n", sep = "")
}
rule()

close_connection()
cat("Disconnected from Snowflake.\n")
