#By Tanuj

# ══════════════════════════════════════════════════════════════════════════════
# COMBINED SCRIPT: Fetch count of Study Access Data + Multiply Metrics fetched from running all studies
# ══════════════════════════════════════════════════════════════════════════════

source("scripts/snowflake_helpers.R")
library(readr)
library(dplyr)
library(tidyr)

# Define string-concatenation operator (not a base R function — must be defined
# before use, since this script relies on it throughout for banner printing)
`%+%` <- function(a, b) paste0(a, b)

# All paths below are relative to the PROJECT ROOT, so run this from there:
#     Rscript --no-init-file scripts/live_study_data.R

cat("\n" %+% strrep("=", 80) %+% "\n")
cat("COMBINED WORKFLOW: FETCH DATA + MULTIPLY METRICS\n")
cat(strrep("=", 80) %+% "\n")

# ══════════════════════════════════════════════════════════════════════════════
# PART 1: FETCH STUDY ACCESS DATA FROM SNOWFLAKE
# ══════════════════════════════════════════════════════════════════════════════

cat("\n[PART 1] FETCHING STUDY ACCESS DATA FROM SNOWFLAKE\n")
cat(strrep("-", 80) %+% "\n\n")

# CONFIG
cost_per_credit <- 2.64
co2_factor <- 0.4665

# CONNECT TO SNOWFLAKE
tryCatch({
  con <- connect_snowflake(
    server    = Sys.getenv("SNOWFLAKE_SERVER"),
    user      = Sys.getenv("SNOWFLAKE_USER"),
    password  = Sys.getenv("SNOWFLAKE_PASSWORD"),
    db        = Sys.getenv("SNOWFLAKE_DATABASE"),
    warehouse = Sys.getenv("SNOWFLAKE_WAREHOUSE"),
    role      = Sys.getenv("SNOWFLAKE_ROLE")
  )
  cat("✓ Connected to Snowflake\n\n")
}, error = function(e) {
  cat("✗ Failed to connect to Snowflake:", e$message, "\n")
  stop("Connection failed. Check your credentials.")
})

# FETCH STUDY ACCESS DATA
query <- "
select s1.study_number, 
       CASE WHEN s2.no_of_time_file_accessed IS NULL THEN 0 
            else s2.no_of_time_file_accessed  
       END as no_of_time_file_accessed  
from (select distinct study_number 
      from PDIL_PROD.DIS_CORE_DCHADDONS_DOLPHIN_DATA.DOLPHIN_USER_TRACKER_PROD) s1 
left join 
(select study_number, count(study_number) as no_of_time_file_accessed 
 from PDIL_PROD.DIS_CORE_DCHADDONS_DOLPHIN_DATA.DOLPHIN_USER_TRACKER_PROD 
 where app_name = 'study_metrics' and timestamp >= '2024-01-01' 
 group by study_number) s2 
on s1.STUDY_NUMBER = s2.STUDY_NUMBER
order by s1.study_number;
"

cat("Executing Snowflake query...\n")
tryCatch({
  results <- query_snowflake(query, custom_connection = con)
  cat("✓ Fetched", nrow(results), "study access records\n\n")
}, error = function(e) {
  cat("✗ Query failed:", e$message, "\n")
  stop("Snowflake query execution failed.")
})

# ══════════════════════════════════════════════════════════════════════════════
# CHECK AND DISPLAY ACTUAL COLUMN NAMES
# ══════════════════════════════════════════════════════════════════════════════

cat("=== SNOWFLAKE RESULT STRUCTURE ===\n")
cat("Column names returned from Snowflake:\n")
print(colnames(results))
cat("\nFirst few rows:\n")
print(head(results, 3))
cat("\n")

# ══════════════════════════════════════════════════════════════════════════════
# RENAME COLUMNS - HANDLES BOTH UPPERCASE AND LOWERCASE
# ══════════════════════════════════════════════════════════════════════════════

# Normalize column names to lowercase
colnames(results) <- tolower(colnames(results))

# Now rename to the standard format
results <- results %>%
  rename(
    STUDY_NUMBER = study_number,
    NO_OF_TIME_FILE_ACCESSED = no_of_time_file_accessed
  )

cat("Column names after standardization:\n")
print(colnames(results))
cat("\n")

# ══════════════════════════════════════════════════════════════════════════════
# SAVE STUDY ACCESS DATA
# ══════════════════════════════════════════════════════════════════════════════

access_file <- "data/study_access_counts.csv"

if (file.exists(access_file)) {
  cat("⚠️  Existing file found:", access_file, "\n")
  tryCatch({
    file.remove(access_file)
    cat("✓ Old file deleted\n\n")
  }, error = function(e) {
    cat("✗ Error deleting old file:", e$message, "\n\n")
  })
}

tryCatch({
  write.csv(results, access_file, row.names = FALSE)
  cat("✓ Study access data saved to:", access_file, "\n")
  cat("  Rows:", nrow(results), "| Columns:", ncol(results), "\n\n")
}, error = function(e) {
  cat("✗ Error saving file:", e$message, "\n")
  stop("File save failed.")
})

# DISPLAY SUMMARY
cat("Access Data Summary:\n")
summary_stats <- results %>%
  summarise(
    total_studies = n(),
    total_accesses = sum(NO_OF_TIME_FILE_ACCESSED, na.rm = TRUE),
    avg_accesses_per_study = mean(NO_OF_TIME_FILE_ACCESSED, na.rm = TRUE),
    max_accesses = max(NO_OF_TIME_FILE_ACCESSED, na.rm = TRUE),
    min_accesses = min(NO_OF_TIME_FILE_ACCESSED, na.rm = TRUE)
  )
print(summary_stats)

cat("\nSample Records (First 10):\n")
print(head(results, 10))

# DISCONNECT FROM SNOWFLAKE
disconnect_snowflake(con)
cat("\n✓ Disconnected from Snowflake\n")

# ══════════════════════════════════════════════════════════════════════════════
# PART 2: MULTIPLY QUERY METRICS BY ACCESS COUNT
# ══════════════════════════════════════════════════════════════════════════════

cat("\n" %+% strrep("=", 80) %+% "\n")
cat("[PART 2] MULTIPLYING METRICS BY ACCESS COUNT\n")
cat(strrep("-", 80) %+% "\n\n")

# STEP 1: READ CSV FILES
cat("Reading input files...\n")

metrics <- read.csv("data/total_all_studies.csv", stringsAsFactors = FALSE)
access_counts <- read.csv(access_file, stringsAsFactors = FALSE)

cat("\n=== METRICS FILE STRUCTURE ===\n")
print(head(metrics, 3))
cat("Dimensions:", nrow(metrics), "rows x", ncol(metrics), "columns\n")

cat("\n=== ACCESS COUNTS FILE STRUCTURE ===\n")
print(head(access_counts, 3))
cat("Dimensions:", nrow(access_counts), "rows x", ncol(access_counts), "columns\n")

# STEP 2: MERGE DATASETS BY STUDY NUMBER
cat("\n=== MERGING DATASETS ===\n")

# ACCESS_RANK is added to study_access_counts.csv by top_accessed_studies.R and
# is not wanted here — joining it would add a stray column to live_study_data.csv
# carrying NA on the TOTAL row. any_of() tolerates it being absent, so this works
# whether or not that script has been run.
result <- metrics %>%
  left_join(dplyr::select(access_counts, -dplyr::any_of("ACCESS_RANK")),
            by = c("Study" = "STUDY_NUMBER"))

cat("✓ Merge complete\n")
cat("Result rows:", nrow(result), "\n")
print(head(result, 3))

# RENAME THE ACCESS COUNT COLUMN
result <- result %>%
  rename(access_count = NO_OF_TIME_FILE_ACCESSED)

# STEP 3: MULTIPLY ONLY THE ABSOLUTE-VALUE METRICS BY ACCESS COUNT
# ------------------------------------------------------------------------------
# Only columns that represent an actual per-run AMOUNT (ms, CHF, kg) are scaled
# by access_count. Percentages, rates, and fixed constants are intentionally
# excluded below because multiplying them by access_count is not meaningful:
#   - Saved_Time_Pct / Saved_Cost_Pct / Saved_CO2_Pct  -> percentages don't scale
#   - Credits_Per_Hour                                  -> a rate, not a total
#   - Cost_Per_Credit / CO2_Factor                       -> fixed constants
# ------------------------------------------------------------------------------
cat("\n=== MULTIPLYING METRICS (scaled columns only) ===\n")

scaled_columns <- c(
  "Before_Time_ms",
  "After_Time_ms",
  "Saved_Time_ms",
  "Before_Cost_CHF",
  "After_Cost_CHF",
  "Saved_Cost_CHF",
  "Before_CO2_kg",
  "After_CO2_kg",
  "Saved_CO2_kg"
)

# Columns deliberately left untouched (kept as-is, not multiplied):
unscaled_columns <- c(
  "Saved_Time_Pct",
  "Saved_Cost_Pct",
  "Saved_CO2_Pct",
  "Credits_Per_Hour",
  "Cost_Per_Credit",
  "CO2_Factor"
)

result <- result %>%
  mutate(across(
    all_of(scaled_columns),
    ~ . * access_count,
    .names = "{.col}"
  ))

cat("✓ Scaled columns multiplied by access count:\n")
cat("   ", paste(scaled_columns, collapse = ", "), "\n\n")
cat("✓ Columns left unscaled (percentages/rates/constants):\n")
cat("   ", paste(unscaled_columns, collapse = ", "), "\n\n")

# STEP 4: SUMMARY STATISTICS
cat("=== MULTIPLICATION SUMMARY ===\n")
cat("Total studies processed:", nrow(result), "\n")
cat("Total access count sum:", sum(result$access_count, na.rm = TRUE), "\n")
cat("Total cost saved (weighted):", round(sum(result$Saved_Cost_CHF, na.rm = TRUE), 2), "CHF\n")
cat("Total CO2 avoided (weighted):", round(sum(result$Saved_CO2_kg, na.rm = TRUE), 2), "kg\n\n")

# STEP 5: ADD TOTAL ROW
# For the TOTAL row: scaled columns are SUMMED (they're now cumulative amounts).
# Percentage columns are averaged instead of summed, since summing percentages
# across studies isn't meaningful. Rate/constant columns keep their first value.
cat("=== ADDING TOTAL ROW ===\n")

total_row <- result %>%
  summarise(
    Study = "TOTAL",
    across(all_of(scaled_columns), ~ sum(., na.rm = TRUE), .names = "{.col}"),
    across(c("Saved_Time_Pct", "Saved_Cost_Pct", "Saved_CO2_Pct"),
           ~ mean(., na.rm = TRUE), .names = "{.col}"),
    Credits_Per_Hour = dplyr::first(Credits_Per_Hour),
    Cost_Per_Credit = dplyr::first(Cost_Per_Credit),
    CO2_Factor = dplyr::first(CO2_Factor),
    access_count = sum(access_count, na.rm = TRUE),
    Timestamp = NA_character_
  )

result_with_total <- bind_rows(result, total_row)

cat("✓ TOTAL row added\n")
cat("Sample of results with TOTAL:\n")
print(tail(result_with_total, 3))
cat("\n")

# STEP 6: SAVE FINAL RESULTS
cat("=== SAVING RESULTS ===\n")

output_filename <- "data/live_study_data.csv"

if (file.exists(output_filename)) {
  cat("⚠️  Existing file found:", output_filename, "\n")
  tryCatch({
    file.remove(output_filename)
    cat("✓ Old file deleted successfully\n")
  }, error = function(e) {
    cat("✗ Error deleting old file:", e$message, "\n")
  })
}

tryCatch({
  write.csv(result_with_total, output_filename, row.names = FALSE)
  cat("✓ Final results saved to:", output_filename, "\n")
  cat("  Rows:", nrow(result_with_total), "| Columns:", ncol(result_with_total), "\n\n")
}, error = function(e) {
  cat("✗ Error saving file:", e$message, "\n")
})

# STEP 7: FILE VERIFICATION
cat("=== FILE VERIFICATION ===\n")

if (file.exists(output_filename)) {
  file_info <- file.info(output_filename)
  cat("✓ File name:", output_filename, "\n")
  cat("✓ File size:", format(file_info$size, units = "bytes"), "\n")
  cat("✓ Rows:", nrow(result_with_total), "\n")
  cat("✓ Columns:", ncol(result_with_total), "\n")
  cat("✓ Last modified:", as.character(file_info$mtime), "\n")
  cat("✓ File successfully saved and verified!\n\n")
} else {
  cat("✗ ERROR: File was not created!\n\n")
}

# ══════════════════════════════════════════════════════════════════════════════
# COMPLETION SUMMARY
# ══════════════════════════════════════════════════════════════════════════════

cat(strrep("=", 80) %+% "\n")
cat("✓✓✓ WORKFLOW COMPLETED SUCCESSFULLY ✓✓✓\n")
cat(strrep("=", 80) %+% "\n\n")

cat("Generated Files:\n")
cat("  1. study_access_counts.csv (", nrow(results), "records)\n", sep = "")
cat("  2. total_all_studies.csv (", nrow(result_with_total), "records with TOTAL)\n\n", sep = "")

cat("Next Step: Run your Shiny app\n")
cat("  shiny::runApp()\n\n")