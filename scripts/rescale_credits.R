# =============================================================================
# scripts/rescale_credits.R  -  bring old benchmark rows to the current rate
# =============================================================================
# Cost and CO2 are time x credits per hour x a rate, so a row measured at 4
# credits per hour is exactly 4 times too small for a 16 credit warehouse.
# This script multiplies the six cost and CO2 columns of every row by
# (new rate / the row's own Credits_Per_Hour), then writes the new rate into
# the row. The time and the percentage columns do not change.
#
# It is safe to run twice: a row already at the new rate is left alone.
#
# Run it when the benchmark is NOT running, because the benchmark appends to
# these files and would write rows at the old rate behind your back:
#   Rscript --no-init-file scripts/rescale_credits.R
#
# A copy of every file is saved in logs/ before it is changed.
# Run from the project root. No packages, no Snowflake, no VPN.

NEW_RATE <- 16

DATA_DIR <- Sys.getenv("RESCALE_DATA_DIR", "data")
FILES <- c("top_accessed_studies.csv",
           "top_study_query_level.csv",
           "optimized_query_total.csv")

SCALED_COLUMNS <- c("Before_Cost_CHF", "After_Cost_CHF", "Saved_Cost_CHF",
                    "Before_CO2_kg",  "After_CO2_kg",  "Saved_CO2_kg")

dir.create("logs", showWarnings = FALSE)

for (name in FILES) {

  path <- file.path(DATA_DIR, name)
  if (!file.exists(path)) {
    cat(sprintf("%-28s not found, skipped\n", name))
    next
  }

  d <- read.csv(path, stringsAsFactors = FALSE, check.names = FALSE)

  if (!"Credits_Per_Hour" %in% names(d)) {
    cat(sprintf("%-28s has no Credits_Per_Hour column, skipped\n", name))
    next
  }

  old_rate <- suppressWarnings(as.numeric(d$Credits_Per_Hour))
  needs    <- !is.na(old_rate) & old_rate > 0 & old_rate != NEW_RATE

  if (!any(needs)) {
    cat(sprintf("%-28s already at %g, nothing to do (%d rows)\n", name, NEW_RATE, nrow(d)))
    next
  }

  file.copy(path, file.path("logs", paste0(name, ".before_rescale")), overwrite = TRUE)

  factor <- NEW_RATE / old_rate[needs]

  for (column in intersect(SCALED_COLUMNS, names(d))) {
    values <- suppressWarnings(as.numeric(d[[column]]))
    values[needs] <- round(values[needs] * factor, 6)
    d[[column]] <- values
  }
  d$Credits_Per_Hour[needs] <- NEW_RATE

  # Write to a temporary file first, then swap it in, so a crash cannot leave
  # a half-written file behind.
  tmp <- paste0(path, ".tmp")
  write.csv(d, tmp, row.names = FALSE, na = "")
  file.rename(tmp, path)

  cat(sprintf("%-28s %d of %d rows rescaled to %g credits per hour\n",
              name, sum(needs), nrow(d), NEW_RATE))
}
