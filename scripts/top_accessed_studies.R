# ══════════════════════════════════════════════════════════════════════════════
# top_accessed_studies.R — benchmark the most-used studies first
#
# A thin driver around total_all_studies.R. It does two things:
#
#   1. Ranks every study in study_access_counts.csv by how often study_metrics
#      was opened for it, writes that rank back into the file as ACCESS_RANK,
#      and drops the top TOP_N study ids into a cohort file, most-accessed
#      first.
#
#   2. Points total_all_studies.R at that cohort and runs it. The cohort is
#      applied with intersect(), which keeps the order of its first argument,
#      so the benchmark works through the studies most-accessed first — and
#      stopping the run at any point leaves the studies that matter most
#      already measured.
#
# total_all_studies.R is neither modified nor duplicated. Resume, starred-retry,
# reconnect-on-dropped-VPN and STUDY_LIMIT batching all behave exactly as they
# do when it is run directly.
#
# Three outputs, all written by total_all_studies.R:
#
#   top_accessed_studies.csv    one row per study — before vs after
#   top_study_query_level.csv   one row per study AND query pair
#   optimized_query_total.csv   one row per query, summed over every study
#                               measured so far: a query taking 10 s in one
#                               study and 5 s in the next reads 15 s
#
#   Rscript --no-init-file top_accessed_studies.R                 # the lot
#   RANK_ONLY=1 Rscript --no-init-file top_accessed_studies.R     # rank only
#   STUDY_LIMIT=25 Rscript --no-init-file top_accessed_studies.R  # one batch
#
# 200 studies is a run measured in days, not hours. It is meant to be done in
# batches with STUDY_LIMIT; every batch resumes where the last one stopped.
#
# --no-init-file skips .Rprofile so renv does not repoint the library path at
# the (empty) project library. .Renviron is still read, so the Snowflake
# credentials total_all_studies.R needs are picked up.
# ══════════════════════════════════════════════════════════════════════════════

options(scipen = 999)


# ══════════════════════════════════════════════════════════════════════════════
# CONFIGURATION
# ══════════════════════════════════════════════════════════════════════════════
# Same env-var convention as total_all_studies.R, so nothing here has to be
# edited to run it somewhere else.

env_chr <- function(name, default) {
  value <- trimws(Sys.getenv(name, ""))
  if (nzchar(value)) value else default
}
env_num <- function(name, default) {
  value <- suppressWarnings(as.numeric(env_chr(name, NA_character_)))
  if (length(value) == 1L && !is.na(value)) value else default
}
# Unset, "0", "false", "no" and "off" all mean off, so RANK_ONLY=0 does what it
# looks like rather than the opposite.
env_flag <- function(name) {
  value <- tolower(env_chr(name, ""))
  nzchar(value) && !value %in% c("0", "false", "no", "off")
}

# All paths are relative to the PROJECT ROOT, so run this from there:
#     Rscript --no-init-file scripts/top_accessed_studies.R
ACCESS_COUNTS_CSV <- env_chr("ACCESS_COUNTS_CSV", "data/study_access_counts.csv")
COHORT_FILE       <- env_chr("COHORT_FILE",       "data/top_studies_cohort.txt")
BENCHMARK_SCRIPT  <- env_chr("BENCHMARK_SCRIPT",  "scripts/total_all_studies.R")

# How many studies off the top of the leaderboard.
TOP_N <- max(1L, as.integer(env_num("TOP_N", 200)))

RANK_ONLY <- env_flag("RANK_ONLY")   # stop after ranking; no Snowflake, no VPN
RERANK    <- env_flag("RERANK")      # recompute ACCESS_RANK even if it is there

# The three outputs. Named here so the filenames the dashboard work depends on
# live in one place; they are handed to total_all_studies.R as env vars below.
OUT_STUDY  <- env_chr("RESULTS_CSV",       "data/top_accessed_studies.csv")
OUT_QUERY  <- env_chr("QUERY_RESULTS_CSV", "data/top_study_query_level.csv")
OUT_TOTALS <- env_chr("QUERY_TOTALS_CSV",  "data/optimized_query_total.csv")

STUDY_COL <- "STUDY_NUMBER"
COUNT_COL <- "NO_OF_TIME_FILE_ACCESSED"
RANK_COL  <- "ACCESS_RANK"


# ══════════════════════════════════════════════════════════════════════════════
# SMALL HELPERS
# ══════════════════════════════════════════════════════════════════════════════

rule <- function() cat(strrep("=", 78), "\n", sep = "")

# read.csv already turns a bare NA into NA_character_, but the counts file has
# carried a literal "NA" study id before, so both are rejected.
is_filled <- function(x) {
  !is.na(x) & nzchar(trimws(x)) & toupper(trimws(x)) != "NA"
}

# Write via a temp file so an interrupted run cannot leave the access-counts
# file half-written. file.rename can refuse on Windows, hence the fallback —
# the same approach rewrite_all() takes in total_all_studies.R.
write_csv_atomic <- function(df, path) {
  tmp <- paste0(path, ".tmp")
  write.csv(df, tmp, row.names = FALSE, na = "")
  if (!suppressWarnings(file.rename(tmp, path))) {
    file.copy(tmp, path, overwrite = TRUE)
    unlink(tmp)
  }
  invisible(NULL)
}


# ══════════════════════════════════════════════════════════════════════════════
# PART 1 — RANK THE STUDIES BY USAGE
# ══════════════════════════════════════════════════════════════════════════════
# Reads study_access_counts.csv as produced by live_study_data.R. No Snowflake
# connection of its own, so this half runs without VPN.

rule()
cat("TOP ACCESSED STUDIES — rank by usage, then benchmark most-used first\n")
rule()

if (!file.exists(ACCESS_COUNTS_CSV)) {
  stop("Access counts not found: ", ACCESS_COUNTS_CSV,
       "\n  Run live_study_data.R to produce it.", call. = FALSE)
}

access <- read.csv(ACCESS_COUNTS_CSV, stringsAsFactors = FALSE, check.names = FALSE)

# Snowflake has handed this file back with upper- and lower-case headers at
# different times; live_study_data.R normalises the same way.
names(access) <- toupper(trimws(names(access)))

missing_columns <- setdiff(c(STUDY_COL, COUNT_COL), names(access))
if (length(missing_columns) > 0) {
  stop(ACCESS_COUNTS_CSV, " is missing required columns: ",
       paste(missing_columns, collapse = ", "),
       "\n  found: ", paste(names(access), collapse = ", "), call. = FALSE)
}

access[[STUDY_COL]] <- trimws(as.character(access[[STUDY_COL]]))
access[[COUNT_COL]] <- suppressWarnings(as.numeric(access[[COUNT_COL]]))
access[[COUNT_COL]][is.na(access[[COUNT_COL]])] <- 0

cat("Access counts : ", nrow(access), " rows in ", ACCESS_COUNTS_CSV,
    " (", sum(is_filled(access[[STUDY_COL]])), " with a usable study id)\n", sep = "")

# ── ACCESS_RANK ───────────────────────────────────────────────────────────────
# The rank is written back into the access-counts file rather than kept in a
# side file, so the leaderboard and the numbers behind it stay in one place.
#
# Once written it is left alone. 200 studies is days of benchmarking across many
# batches, and re-deriving the rank every time would let a refreshed
# study_access_counts.csv quietly reshuffle the cohort halfway through. RERANK=1
# forces a recompute when that is actually what you want.
#
# live_study_data.R deletes and rewrites this file, which drops the column;
# running this script again puts it back.

existing_rank <- if (RANK_COL %in% names(access)) {
  suppressWarnings(as.numeric(access[[RANK_COL]]))
} else {
  numeric(0)
}

if (length(existing_rank) > 0 && any(is.finite(existing_rank)) && !RERANK) {

  access[[RANK_COL]] <- existing_rank
  cat("Ranking       : reusing the ", RANK_COL, " already in the file",
      " (RERANK=1 to recompute)\n", sep = "")

} else {

  # Ties broken on study id, so two runs over the same counts agree on the
  # cohort rather than shuffling the studies that share an access count.
  access <- access[order(-access[[COUNT_COL]], access[[STUDY_COL]],
                         na.last = TRUE), , drop = FALSE]

  # Rows without a usable study id keep their data but get no rank, which is
  # what keeps them out of the cohort below.
  usable <- is_filled(access[[STUDY_COL]])
  access[[RANK_COL]] <- NA_real_
  access[[RANK_COL]][usable] <- seq_len(sum(usable))

  access <- access[, c(STUDY_COL, COUNT_COL, RANK_COL,
                       setdiff(names(access), c(STUDY_COL, COUNT_COL, RANK_COL))),
                   drop = FALSE]

  write_csv_atomic(access, ACCESS_COUNTS_CSV)
  cat("Ranking       : ", RANK_COL, " written to ", ACCESS_COUNTS_CSV,
      ", rows sorted most-accessed first\n", sep = "")
}

# ── The cohort ────────────────────────────────────────────────────────────────
# Regenerated from the frozen rank on every run, so it is reproducible rather
# than something to protect. total_all_studies.R wants one id per line.

ranked <- access[is_filled(access[[STUDY_COL]]) &
                 is.finite(access[[RANK_COL]]), , drop = FALSE]
ranked <- ranked[order(ranked[[RANK_COL]]), , drop = FALSE]

if (nrow(ranked) == 0) {
  stop("No ranked studies in ", ACCESS_COUNTS_CSV, " — nothing to benchmark.",
       call. = FALSE)
}

wanted <- min(TOP_N, nrow(ranked))
if (wanted < TOP_N) {
  cat("  WARNING: TOP_N is ", TOP_N, " but only ", wanted,
      " ranked studies exist.\n", sep = "")
}

top_studies <- ranked[seq_len(wanted), , drop = FALSE]
cohort_ids  <- top_studies[[STUDY_COL]]

never_used <- sum(top_studies[[COUNT_COL]] == 0)
if (never_used > 0) {
  cat("  WARNING: ", never_used, " of the top ", wanted,
      " have never been accessed — a smaller TOP_N would skip them.\n", sep = "")
}

writeLines(cohort_ids, COHORT_FILE)
cat("Cohort        : top ", wanted, " studies written to ", COHORT_FILE, "\n", sep = "")

cat("\nMost accessed:\n")
print(data.frame(Rank     = top_studies[[RANK_COL]][seq_len(min(10L, wanted))],
                 Study    = top_studies[[STUDY_COL]][seq_len(min(10L, wanted))],
                 Accesses = top_studies[[COUNT_COL]][seq_len(min(10L, wanted))],
                 stringsAsFactors = FALSE),
      row.names = FALSE)
cat("  ...\n  cutoff at rank ", wanted, ": ", cohort_ids[wanted], " with ",
    top_studies[[COUNT_COL]][wanted], " accesses\n", sep = "")


# ══════════════════════════════════════════════════════════════════════════════
# PART 2 — BENCHMARK, MOST-ACCESSED FIRST
# ══════════════════════════════════════════════════════════════════════════════

if (RANK_ONLY) {

  cat("\nRANK_ONLY set — stopping before the benchmark. Review ", COHORT_FILE,
      " and re-run without it.\n", sep = "")
  rule()

} else {

  if (!file.exists(BENCHMARK_SCRIPT)) {
    stop("Benchmark script not found: ", BENCHMARK_SCRIPT, call. = FALSE)
  }

  # Everything total_all_studies.R needs, handed over as environment variables
  # so that script itself stays untouched.
  #
  # STUDIES_SQL is deliberately left at its default. It returns every study with
  # app_name = 'study_metrics', a superset of this cohort, so the intersect is a
  # no-op and no "no longer returned by STUDIES_SQL" warnings appear.
  #
  # STUDY_LIMIT, NUM_RUNS and the cost constants are deliberately NOT set, so
  # they still pass through from the caller's environment — which is what makes
  # STUDY_LIMIT=25 work on the command line that launched this script.
  Sys.setenv(
    STUDY_SAMPLE_FILE = COHORT_FILE,
    RESULTS_CSV       = OUT_STUDY,
    QUERY_RESULTS_CSV = OUT_QUERY,
    QUERY_TOTALS_CSV  = OUT_TOTALS
  )

  cat("\nHanding over to ", BENCHMARK_SCRIPT, "\n\n", sep = "")

  # source() evaluates in the global environment, which is where that script's
  # top-level code expects to be. It redefines env_chr(), env_num(), rule() and
  # several other names used above, so nothing from part 1 is read after this
  # point — the summary below goes back to the files on disk.
  benchmark_error <- NULL
  tryCatch(
    source(BENCHMARK_SCRIPT),
    error = function(e) benchmark_error <<- conditionMessage(e)
  )

  # ── Summary ─────────────────────────────────────────────────────────────────
  # total_all_studies.R prints its own; this adds where the three files ended up,
  # which is the bit worth seeing after a batch.

  cat("\n")
  cat(strrep("=", 78), "\n", sep = "")

  if (!is.null(benchmark_error)) {
    cat("Benchmark stopped with an error: ", benchmark_error, "\n", sep = "")
    cat("Everything measured before it is still on disk; the next run resumes ",
        "from there.\n", sep = "")
  }

  # None of these files contain embedded newlines, so a line count is a row
  # count.
  for (path in c(OUT_STUDY, OUT_QUERY, OUT_TOTALS)) {
    if (!nzchar(path)) next
    if (file.exists(path)) {
      rows <- max(0L, length(readLines(path, warn = FALSE)) - 1L)
      cat(sprintf("  %-28s %5d row(s)\n", path, rows))
    } else {
      cat(sprintf("  %-28s not written\n", path))
    }
  }

  cat("  access counts and ranks stay in ", ACCESS_COUNTS_CSV,
      ", joinable on study id\n", sep = "")
  cat(strrep("=", 78), "\n", sep = "")

  # Non-zero exit so a scheduler or CI job can tell a failed batch from a clean
  # one. Guarded, so sourcing this interactively does not kill the session.
  if (!is.null(benchmark_error) && !interactive()) quit(save = "no", status = 1)
}
