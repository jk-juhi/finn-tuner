# Query Logs Runs.R
#
# Reads the real user load times from DOLPHIN_QUERY_SOURCE_LOG and keeps ONE ROW
# PER STUDY up to date in QUERY_OPTIMIZER_STUDY_SAVINGS. Safe to run every
# 6 hours, or twice in a row.
#
# What one row looks like (study ABC123, baseline 20 s):
#
#   STUDY   BEFORE_SECS  LOAD_1_ACCESSED_AT    LOAD_1_SECS  LOAD_1_SAVED  LOAD_2_ACCESSED_AT   ...  TOTAL_SAVED_SECS
#   ABC123  20           23 Nov 12:00  8           12           25 Nov 18:00 ...  17
#
#   - LOAD_n_ACCESSED_AT  : when the study was loaded
#   - LOAD_n_SECS  : how long that load took
#   - LOAD_n_SAVED : BEFORE_SECS - LOAD_n_SECS   (negative = that load was slower)
#   - TOTAL_SAVED_SECS = LOAD_1_SAVED + LOAD_2_SAVED + ... (can be negative)
#
# Only the LATEST 50 loads of a study are kept. LOAD_1 is the oldest of those 50
# and LOAD_50 is the newest. When a study passes 50 loads, the oldest one drops
# out and every column moves up by one. LOADS_SINCE_START still counts all of
# them, so the dashboard can say how many loads are no longer in the total.
#
# A study's row is overwritten on every run (that is how the columns move up),
# but rows are never deleted.
#
# Run from the project root, with the Snowflake credentials in .Renviron:
#   Rscript --no-init-file "scripts/Query Logs Runs.R"

source("scripts/snowflake_helpers.R")
library(DBI)

# ── SETTINGS: change these here, nowhere else ────────────────────────────────

# Where the result is kept. R/8_Live_Impact.R reads this same table.
TARGET_TABLE <- "PDIL_DEV_DCH04.DIS_CORE_DCHADDONS_DOLPHIN_DATA.QUERY_OPTIMIZER_STUDY_SAVINGS"

# Where the load times come from.
LOG_TABLE <- "PDIL_PROD.DIS_CORE_DCHADDONS_DOLPHIN_DATA.DOLPHIN_QUERY_SOURCE_LOG"

# The BEFORE baseline: runs up to the END of 22 Nov (22 Nov is included).
# Written as "before 23 Nov 00:00:00", which is the same moment as 22 Nov 23:59:59.999.
BEFORE_CUTOFF <- "2026-11-23"

# How many of the latest runs before the cutoff make the baseline.
BASELINE_RUNS <- 50

# The AFTER runs: from 23 Nov 00:00:00 onward, no end date.
# This is the same moment as BEFORE_CUTOFF, so no load falls in both or in neither.
AFTER_START <- "2026-11-23"

# The CSV the dashboard's Live Impact page reads. Written after every refresh.
OUTPUT_CSV <- "data/live_savings.csv"

# How many after-runs a study keeps (LOAD_1 ... LOAD_50).
# R/8_Live_Impact.R has the same number in RUNS_KEPT - change both together.
RUNS_KEPT <- 50

# ── CONNECT TO SNOWFLAKE ─────────────────────────────────────────────────────

con <- connect_snowflake(
  server    = Sys.getenv("SNOWFLAKE_SERVER"),
  user      = Sys.getenv("SNOWFLAKE_USER"),
  password  = Sys.getenv("SNOWFLAKE_PASSWORD"),
  db        = Sys.getenv("SNOWFLAKE_DATABASE"),
  warehouse = Sys.getenv("SNOWFLAKE_WAREHOUSE"),
  role      = Sys.getenv("SNOWFLAKE_ROLE"),
  schema    = "DIS_CORE_DCHADDONS_DOLPHIN_DATA"   # the package default is DIS_DCH_FINAL_LIVE_VIEWS
)
cat("Connected to Snowflake at", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")

# ── THE COLUMNS ──────────────────────────────────────────────────────────────
# Three columns for every load: load_1_accessed_at, load_1_secs, load_1_saved, load_2_accessed_at ...
# They are built in a loop, so changing RUNS_KEPT is all it takes to change them.

run_columns <- character(0)       # just the names, in order
run_pivot   <- character(0)       # the SQL that fills them
run_types   <- character(0)       # the CREATE TABLE lines

for (n in 1:RUNS_KEPT) {
  time_col  <- paste0("load_", n, "_accessed_at")
  secs_col  <- paste0("load_", n, "_secs")
  saved_col <- paste0("load_", n, "_saved")

  run_columns <- c(run_columns, time_col, secs_col, saved_col)

  # "The value of run number n, or NULL if the study has no run number n."
  run_pivot <- c(run_pivot,
    paste0("MAX(CASE WHEN run_no = ", n, " THEN run_time   END) AS ", time_col),
    paste0("MAX(CASE WHEN run_no = ", n, " THEN after_secs END) AS ", secs_col),
    paste0("MAX(CASE WHEN run_no = ", n, " THEN saved_secs END) AS ", saved_col))

  run_types <- c(run_types,
    paste0(time_col,  " TIMESTAMP_NTZ"),
    paste0(secs_col,  " NUMBER(14,2)"),
    paste0(saved_col, " NUMBER(14,2)"))
}

# The columns that are not runs.
study_columns <- c("runs_before", "before_secs", "loads_since_start", "total_saved_secs")
all_columns   <- c(study_columns, run_columns)

# ── CREATE THE TABLE IF IT IS NOT THERE YET ──────────────────────────────────

create_sql <- paste0("
CREATE TABLE IF NOT EXISTS ", TARGET_TABLE, " (
  study             VARCHAR,
  runs_before       NUMBER,
  before_secs       NUMBER(14,2),
  loads_since_start NUMBER,
  total_saved_secs  NUMBER(16,2),
  refreshed_at      TIMESTAMP_NTZ,
  ", paste(run_types, collapse = ",\n  "), "
)")

# ── THE MERGE STATEMENT ──────────────────────────────────────────────────────
# Read it from the inside out:
#
#   baseline   For each study, number its runs from the newest (1) to the
#              oldest, keep the numbers up to BASELINE_RUNS, and average them.
#              A study with 38 runs has numbers 1 to 38, so all 38 are kept.
#   all_after  Every live load from AFTER_START. QUALIFY keeps ONE row per
#              (study, timestamp). The timestamp has nanoseconds, so this
#              almost never removes anything - but without it, two loads with the
#              same key could land in the same RUN column.
#   ranked     Number each study's loads from the newest (1) backwards, and count
#              how many loads the study has in total.
#   kept       Keep the newest RUNS_KEPT loads of each study. run_no turns the
#              newest-first number around, so that 1 is the OLDEST kept load:
#                 run_no = (loads kept) - newest_rank + 1
#              Saved = baseline - load time.
#   last SELECT  One row per study. MAX(CASE WHEN run_no = 3 ...) picks out the
#              value of run 3 and puts it in its own column.
#              TOTAL_SAVED_SECS adds up the saved seconds of the kept runs.
#
# UPPER(TRIM(study)) makes "ab123" and "AB123 " the same study.
# Rows with no study, no timestamp or no load time are left out.
# ROUND(..., 2) is applied BEFORE the subtraction, so the numbers in the table
# add up exactly as they are shown (before - after = saved).
#
# A study with no baseline (no loads before the cutoff) still gets a row, with
# empty BEFORE_SECS and SAVED columns. The dashboard leaves those out.

select_sql <- paste0("
  WITH baseline AS (
    SELECT study_key,
           COUNT(*)                      AS runs_before,
           ROUND(AVG(load_time_secs), 2) AS before_secs
    FROM (
      SELECT UPPER(TRIM(study)) AS study_key,
             load_time_secs,
             ROW_NUMBER() OVER (PARTITION BY UPPER(TRIM(study))
                                ORDER BY timestamp DESC, load_time_secs) AS run_rank
      FROM ", LOG_TABLE, "
      WHERE from_lite = FALSE
        AND query_source = 'live'
        AND study IS NOT NULL
        AND timestamp IS NOT NULL
        AND load_time_secs IS NOT NULL
        AND timestamp < '", BEFORE_CUTOFF, "'
    )
    WHERE run_rank <= ", BASELINE_RUNS, "
    GROUP BY study_key
  ),

  all_after AS (
    SELECT UPPER(TRIM(study))       AS study_key,
           timestamp                AS run_time,
           ROUND(load_time_secs, 2) AS after_secs
    FROM ", LOG_TABLE, "
    WHERE from_lite = FALSE
      AND query_source = 'live'
      AND study IS NOT NULL
      AND timestamp IS NOT NULL
      AND load_time_secs IS NOT NULL
      AND timestamp >= '", AFTER_START, "'
    QUALIFY ROW_NUMBER() OVER (PARTITION BY UPPER(TRIM(study)), timestamp
                               ORDER BY load_time_secs) = 1
  ),

  ranked AS (
    SELECT study_key, run_time, after_secs,
           ROW_NUMBER() OVER (PARTITION BY study_key ORDER BY run_time DESC) AS newest_rank,
           COUNT(*)     OVER (PARTITION BY study_key)                        AS loads_total
    FROM all_after
  ),

  kept AS (
    SELECT r.study_key, r.run_time, r.after_secs, r.loads_total,
           LEAST(r.loads_total, ", RUNS_KEPT, ") - r.newest_rank + 1 AS run_no,
           b.runs_before,
           b.before_secs,
           ROUND(b.before_secs - r.after_secs, 2)                    AS saved_secs
    FROM ranked r
    LEFT JOIN baseline b ON b.study_key = r.study_key
    WHERE r.newest_rank <= ", RUNS_KEPT, "
  )

  SELECT study_key         AS study,
         MAX(runs_before)  AS runs_before,
         MAX(before_secs)  AS before_secs,
         MAX(loads_total)  AS loads_since_start,
         SUM(saved_secs)   AS total_saved_secs,
         ", paste(run_pivot, collapse = ",\n         "), "
  FROM kept
  GROUP BY study_key
")

# One row per study. A study already in the table is overwritten with the new
# numbers; a study that is not there yet is inserted.
set_list    <- paste0(all_columns, " = s.", all_columns, collapse = ",\n  ")
insert_cols <- paste(c("study", all_columns, "refreshed_at"), collapse = ", ")
insert_vals <- paste(c("s.study", paste0("s.", all_columns), "SYSDATE()"), collapse = ", ")

merge_sql <- paste0("
MERGE INTO ", TARGET_TABLE, " AS t
USING (", select_sql, ") AS s
ON t.study = s.study

WHEN MATCHED THEN UPDATE SET
  ", set_list, ",
  refreshed_at = SYSDATE()

WHEN NOT MATCHED THEN INSERT (", insert_cols, ")
VALUES (", insert_vals, ")
")

# The same filters as all_after, but only counting. After the MERGE, the
# LOADS_SINCE_START column of the whole table must add up to exactly this -
# that is the "nothing skipped" check.
log_count_sql <- paste0("
SELECT COUNT(*) FROM (
  SELECT DISTINCT UPPER(TRIM(study)), timestamp
  FROM ", LOG_TABLE, "
  WHERE from_lite = FALSE
    AND query_source = 'live'
    AND study IS NOT NULL
    AND timestamp IS NOT NULL
    AND load_time_secs IS NOT NULL
    AND timestamp >= '", AFTER_START, "'
)")

loads_in_table_sql <- paste0("SELECT COALESCE(SUM(loads_since_start), 0) FROM ", TARGET_TABLE)

# ── RUN IT ───────────────────────────────────────────────────────────────────
# If anything goes wrong we still close the connection, then stop with an
# error so the scheduler marks this run as FAILED instead of showing success.

studies_before <- NA
studies_after  <- NA
loads_in_table <- NA
loads_in_log   <- NA

run_ok <- tryCatch({

  DBI::dbExecute(con, create_sql)

  # Snowflake hands the column back in upper case, so take the first column
  # by position instead of asking for it by name.
  studies_before <- as.numeric(DBI::dbGetQuery(con, paste0("SELECT COUNT(*) FROM ", TARGET_TABLE))[[1]])

  cat("Refreshing", TARGET_TABLE, "...\n")
  DBI::dbExecute(con, merge_sql)

  studies_after  <- as.numeric(DBI::dbGetQuery(con, paste0("SELECT COUNT(*) FROM ", TARGET_TABLE))[[1]])
  loads_in_table <- as.numeric(DBI::dbGetQuery(con, loads_in_table_sql)[[1]])
  loads_in_log   <- as.numeric(DBI::dbGetQuery(con, log_count_sql)[[1]])
  # The dashboard reads this file; it no longer talks to Snowflake itself.
  dir.create(dirname(OUTPUT_CSV), showWarnings = FALSE, recursive = TRUE)
  write.csv(DBI::dbGetQuery(con, paste('SELECT * FROM', TARGET_TABLE)), OUTPUT_CSV, row.names = FALSE)
  cat('Wrote', OUTPUT_CSV, '\n')
  TRUE

}, error = function(e) {
  cat("REFRESH FAILED:", conditionMessage(e), "\n")
  FALSE
})

disconnect_snowflake(con)
cat("Disconnected from Snowflake\n")

if (!run_ok) {
  stop("The refresh failed - see the message above.", call. = FALSE)
}

# ── SHORT SUMMARY ────────────────────────────────────────────────────────────
cat("Studies in the table before:", studies_before, "\n")
cat("Studies in the table after: ", studies_after,  "\n")
cat("New studies added:          ", studies_after - studies_before, "\n")
cat("Loads counted in the table: ", loads_in_table, "\n")
cat("Qualifying loads in the log:", loads_in_log,   "\n")

# If these two differ, something was skipped or counted twice.
if (loads_in_table != loads_in_log) {
  warning("The table counts ", loads_in_table, " loads but the log has ", loads_in_log,
          " qualifying loads from ", AFTER_START, ". Check for skipped or duplicated rows.",
          call. = FALSE)
} else {
  cat("Check passed: the table matches the log.\n")
}
