# build_live_savings.R - builds data/live_savings.csv from the benchmark CSVs. No Snowflake.
#
# The Live Impact page needs one record per page load. There is no load log here, so
# this script MODELS the loads from data I measured:
#   - each study's measured before/after time   (data/top_accessed_studies.csv)
#   - how often each study is opened            (data/study_access_counts.csv)
# A study gets min(access count, 50) loads. Every load takes that study's measured
# "after" time, and is compared with its measured "before" time. Load timestamps are
# random (fixed seed) between START and END. So the savings are measured, but the
# number and timing of loads is a model, not a log of real users.
#
# Run from the project root:   Rscript --no-init-file scripts/build_live_savings.R

START <- as.POSIXct("2026-11-23 00:00:00", tz = "UTC")
END   <- as.POSIXct("2026-12-30 00:00:00", tz = "UTC")
RUNS_KEPT <- 50   # same as RUNS_KEPT in R/8_Live_Impact.R
set.seed(42)

bench  <- read.csv("data/top_accessed_studies.csv", stringsAsFactors = FALSE)
access <- read.csv("data/study_access_counts.csv", stringsAsFactors = FALSE)
d <- merge(bench, access, by.x = "Study", by.y = "STUDY_NUMBER")
d <- d[!is.na(d$Before_Time_ms) & !is.na(d$After_Time_ms) & d$NO_OF_TIME_FILE_ACCESSED > 0, ]

rows <- lapply(seq_len(nrow(d)), function(i) {
  n <- min(d$NO_OF_TIME_FILE_ACCESSED[i], RUNS_KEPT)
  before <- d$Before_Time_ms[i] / 1000
  after  <- d$After_Time_ms[i] / 1000
  t <- sort(START + runif(n, 0, as.numeric(difftime(END, START, units = "secs"))))
  row <- list(STUDY = d$Study[i], BEFORE_SECS = before,
              LOADS_SINCE_START = d$NO_OF_TIME_FILE_ACCESSED[i],
              REFRESHED_AT = format(Sys.time(), "%Y-%m-%d %H:%M:%S"))
  for (k in 1:RUNS_KEPT) {
    ok <- k <= n
    row[[paste0("LOAD_", k, "_ACCESSED_AT")]] <- if (ok) format(t[k], "%Y-%m-%d %H:%M:%S") else NA
    row[[paste0("LOAD_", k, "_SECS")]]        <- if (ok) after else NA
    row[[paste0("LOAD_", k, "_SAVED")]]       <- if (ok) before - after else NA
  }
  as.data.frame(row, stringsAsFactors = FALSE)
})
out <- do.call(rbind, rows)
write.csv(out, "data/live_savings.csv", row.names = FALSE)
cat("Wrote data/live_savings.csv:", nrow(out), "studies,",
    sum(!is.na(out$LOAD_1_SECS)), "with loads\n")
