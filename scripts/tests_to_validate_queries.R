#BY OM JAISWAL

source("scripts/snowflake_helpers.R")
library(readr)

# All paths below are relative to the PROJECT ROOT, so run this from there:
#     Rscript --no-init-file scripts/tests_to_validate_queries.R

# ============================================================================
# CONFIGURATION
# ============================================================================

# Every old/new query pair is read from this one CSV (query_name, query_old,
# query_new).
query_definitions_file <- "data/new_query_definitions.csv"
output_file <- "data/tests_validate_queries.csv"
max_diff_rows <- 50

# ============================================================================
# HELPER FUNCTIONS
# ============================================================================

normalize_value <- function(x) {
  if (is.na(x)) {
    return("<NULL>")
  }

  if (inherits(x, "POSIXct") || inherits(x, "POSIXt")) {
    return(format(x, "%Y-%m-%d %H:%M:%OS6"))
  }

  if (inherits(x, "Date")) {
    return(format(x, "%Y-%m-%d"))
  }

  return(as.character(x))
}

normalize_dataframe <- function(df) {
  if (nrow(df) == 0) {
    return(data.frame())
  }

  normalized <- as.data.frame(df, stringsAsFactors = FALSE)

  for (col in names(normalized)) {
    normalized[[col]] <- sapply(normalized[[col]], normalize_value)
  }

  return(normalized)
}

create_row_signature <- function(df) {
  if (nrow(df) == 0) {
    return(character(0))
  }

  normalized <- normalize_dataframe(df)

  apply(
    normalized,
    1,
    function(row) {
      paste(row, collapse = " || ")
    }
  )
}

add_result_row <- function(
  results,
  study,
  query_name,
  check_type,
  status,
  detail = "",
  old_value = "",
  new_value = "",
  difference = "",
  sample_difference = "",
  old_execution_time_seconds = "",
  new_execution_time_seconds = ""
) {
  new_row <- data.frame(
    Study = as.character(study),
    Query_Name = as.character(query_name),
    Check_Type = as.character(check_type),
    Status = as.character(status),
    Detail = as.character(detail),
    Old_Value = as.character(old_value),
    New_Value = as.character(new_value),
    Difference = as.character(difference),
    Sample_Difference = as.character(sample_difference),
    Old_Execution_Time_Seconds = as.character(old_execution_time_seconds),
    New_Execution_Time_Seconds = as.character(new_execution_time_seconds),
    Timestamp = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    stringsAsFactors = FALSE
  )

  rbind(results, new_row)
}

replace_study_placeholder <- function(query_text, selected_study) {
  # Supports two styles:
  # 1. sprintf style: WHERE study_number = '%s'
  # 2. placeholder style: WHERE study_number = '{study_id}'

  if (grepl("%s", query_text, fixed = TRUE)) {
    return(sprintf(query_text, selected_study))
  }

  query_text <- gsub("\\{study_id\\}", selected_study, query_text)
  query_text <- gsub("\\{STUDY_ID\\}", selected_study, query_text)
  query_text <- gsub("\\{study\\}", selected_study, query_text)

  return(query_text)
}

execute_query <- function(con, query_text, query_label) {
  start_time <- Sys.time()

  result <- tryCatch({
    data <- query_snowflake(
      query_text,
      custom_connection = con
    )

    end_time <- Sys.time()

    list(
      success = TRUE,
      data = as.data.frame(data, stringsAsFactors = FALSE),
      error = "",
      execution_time_seconds = round(
        as.numeric(difftime(end_time, start_time, units = "secs")),
        4
      )
    )
  }, error = function(e) {
    end_time <- Sys.time()

    list(
      success = FALSE,
      data = NULL,
      error = e$message,
      execution_time_seconds = round(
        as.numeric(difftime(end_time, start_time, units = "secs")),
        4
      )
    )
  })

  return(result)
}


compare_queries <- function(
  con,
  old_query,
  new_query,
  query_name,
  selected_study,
  max_diff_rows = 50
) {
  results <- data.frame()

  # ==========================================================================
  # EXECUTE OLD QUERY
  # ==========================================================================

  old_result <- execute_query(
    con = con,
    query_text = old_query,
    query_label = "old"
  )

  # ==========================================================================
  # EXECUTE NEW QUERY
  # ==========================================================================

  new_result <- execute_query(
    con = con,
    query_text = new_query,
    query_label = "new"
  )

  # ==========================================================================
  # EXECUTION STATUS CHECK
  # ==========================================================================

  create_signature_count_table <- function(signatures, count_col_name) {
    if (length(signatures) == 0) {
      df <- data.frame(
        row_signature = character(0),
        stringsAsFactors = FALSE
      )
      df[[count_col_name]] <- integer(0)
      return(df)
    }

    df <- as.data.frame(table(signatures), stringsAsFactors = FALSE)
    names(df) <- c("row_signature", count_col_name)
    df[[count_col_name]] <- as.integer(df[[count_col_name]])

    return(df)
  }

  if (!old_result$success) {
    results <- add_result_row(
      results = results,
      study = selected_study,
      query_name = query_name,
      check_type = "OLD_QUERY_EXECUTION",
      status = "ERROR",
      detail = "Old query failed to execute",
      old_value = old_result$error,
      old_execution_time_seconds = old_result$execution_time_seconds
    )
  } else {
    results <- add_result_row(
      results = results,
      study = selected_study,
      query_name = query_name,
      check_type = "OLD_QUERY_EXECUTION",
      status = "PASS",
      detail = "Old query executed successfully",
      old_execution_time_seconds = old_result$execution_time_seconds
    )
  }

  if (!new_result$success) {
    results <- add_result_row(
      results = results,
      study = selected_study,
      query_name = query_name,
      check_type = "NEW_QUERY_EXECUTION",
      status = "ERROR",
      detail = "New query failed to execute",
      new_value = new_result$error,
      new_execution_time_seconds = new_result$execution_time_seconds
    )
  } else {
    results <- add_result_row(
      results = results,
      study = selected_study,
      query_name = query_name,
      check_type = "NEW_QUERY_EXECUTION",
      status = "PASS",
      detail = "New query executed successfully",
      new_execution_time_seconds = new_result$execution_time_seconds
    )
  }

  if (!old_result$success || !new_result$success) {
    results <- add_result_row(
      results = results,
      study = selected_study,
      query_name = query_name,
      check_type = "OVERALL_RESULT",
      status = "FAIL",
      detail = "Comparison skipped because one or both queries failed"
    )

    return(results)
  }

  old_df <- old_result$data
  new_df <- new_result$data

  # ==========================================================================
  # PERFORMANCE CHECK
  # ==========================================================================

  old_time <- old_result$execution_time_seconds
  new_time <- new_result$execution_time_seconds

  improvement_pct <- ""

  if (!is.na(old_time) && old_time > 0) {
    improvement_pct <- round(((old_time - new_time) / old_time) * 100, 2)
  }

  results <- add_result_row(
    results = results,
    study = selected_study,
    query_name = query_name,
    check_type = "EXECUTION_TIME",
    status = "INFO",
    detail = paste0("Improvement percentage: ", improvement_pct, "%"),
    old_value = old_time,
    new_value = new_time,
    difference = ifelse(
      improvement_pct == "",
      "",
      paste0(improvement_pct, "%")
    ),
    old_execution_time_seconds = old_time,
    new_execution_time_seconds = new_time
  )

  # ==========================================================================
  # ROW COUNT CHECK
  # ==========================================================================

  old_rows <- nrow(old_df)
  new_rows <- nrow(new_df)

  results <- add_result_row(
    results = results,
    study = selected_study,
    query_name = query_name,
    check_type = "ROW_COUNT_CHECK",
    status = ifelse(old_rows == new_rows, "PASS", "FAIL"),
    detail = ifelse(old_rows == new_rows, "Row counts match", "Row counts do not match"),
    old_value = old_rows,
    new_value = new_rows,
    difference = new_rows - old_rows
  )

  # ==========================================================================
  # COLUMN COUNT CHECK
  # ==========================================================================

  old_cols_count <- ncol(old_df)
  new_cols_count <- ncol(new_df)

  results <- add_result_row(
    results = results,
    study = selected_study,
    query_name = query_name,
    check_type = "COLUMN_COUNT_CHECK",
    status = ifelse(old_cols_count == new_cols_count, "PASS", "FAIL"),
    detail = ifelse(old_cols_count == new_cols_count, "Column counts match", "Column counts do not match"),
    old_value = old_cols_count,
    new_value = new_cols_count,
    difference = new_cols_count - old_cols_count
  )

  # ==========================================================================
  # COLUMN NAME CHECK
  # ==========================================================================

  old_col_names <- names(old_df)
  new_col_names <- names(new_df)

  same_column_order <- identical(old_col_names, new_col_names)
  same_column_set <- setequal(old_col_names, new_col_names)

  if (same_column_order) {
    results <- add_result_row(
      results = results,
      study = selected_study,
      query_name = query_name,
      check_type = "COLUMN_NAME_CHECK",
      status = "PASS",
      detail = "Column names and order match",
      old_value = paste(old_col_names, collapse = ", "),
      new_value = paste(new_col_names, collapse = ", ")
    )
  } else if (same_column_set) {
    results <- add_result_row(
      results = results,
      study = selected_study,
      query_name = query_name,
      check_type = "COLUMN_NAME_CHECK",
      status = "WARNING",
      detail = "Column names match but order is different. New result reordered for comparison.",
      old_value = paste(old_col_names, collapse = ", "),
      new_value = paste(new_col_names, collapse = ", ")
    )

    new_df <- new_df[, old_col_names, drop = FALSE]
  } else {
    missing_in_new <- setdiff(old_col_names, new_col_names)
    extra_in_new <- setdiff(new_col_names, old_col_names)

    results <- add_result_row(
      results = results,
      study = selected_study,
      query_name = query_name,
      check_type = "COLUMN_NAME_CHECK",
      status = "FAIL",
      detail = "Column names do not match",
      old_value = paste(old_col_names, collapse = ", "),
      new_value = paste(new_col_names, collapse = ", "),
      sample_difference = paste(
        "Missing in new:",
        paste(missing_in_new, collapse = ", "),
        "| Extra in new:",
        paste(extra_in_new, collapse = ", ")
      )
    )

    results <- add_result_row(
      results = results,
      study = selected_study,
      query_name = query_name,
      check_type = "OVERALL_RESULT",
      status = "FAIL",
      detail = "Failed because schema does not match"
    )

    return(results)
  }

  # ==========================================================================
  # FULL DATA COMPARISON INCLUDING DUPLICATES
  # ==========================================================================

  old_signatures <- create_row_signature(old_df)
  new_signatures <- create_row_signature(new_df)

  old_table <- create_signature_count_table(
    signatures = old_signatures,
    count_col_name = "old_count"
  )

  new_table <- create_signature_count_table(
    signatures = new_signatures,
    count_col_name = "new_count"
  )

  row_comparison <- merge(
    old_table,
    new_table,
    by = "row_signature",
    all = TRUE
  )

  row_comparison$old_count[is.na(row_comparison$old_count)] <- 0
  row_comparison$new_count[is.na(row_comparison$new_count)] <- 0

  row_differences <- row_comparison[
    row_comparison$old_count != row_comparison$new_count,
  ]

  if (nrow(row_differences) == 0) {
    results <- add_result_row(
      results = results,
      study = selected_study,
      query_name = query_name,
      check_type = "FULL_DATA_CHECK",
      status = "PASS",
      detail = "Full row values and duplicate counts match"
    )
  } else {
    results <- add_result_row(
      results = results,
      study = selected_study,
      query_name = query_name,
      check_type = "FULL_DATA_CHECK",
      status = "FAIL",
      detail = paste("Found", nrow(row_differences), "row-level differences"),
      old_value = paste("Old distinct row signatures:", nrow(old_table)),
      new_value = paste("New distinct row signatures:", nrow(new_table))
    )

    rows_to_write <- head(row_differences, max_diff_rows)

    for (j in 1:nrow(rows_to_write)) {
      results <- add_result_row(
        results = results,
        study = selected_study,
        query_name = query_name,
        check_type = "ROW_DIFFERENCE",
        status = "FAIL",
        detail = "Row appears different number of times",
        old_value = rows_to_write$old_count[j],
        new_value = rows_to_write$new_count[j],
        difference = rows_to_write$new_count[j] - rows_to_write$old_count[j],
        sample_difference = rows_to_write$row_signature[j]
      )
    }

    if (nrow(row_differences) > max_diff_rows) {
      results <- add_result_row(
        results = results,
        study = selected_study,
        query_name = query_name,
        check_type = "ROW_DIFFERENCE",
        status = "INFO",
        detail = paste("Only first", max_diff_rows, "differences written to CSV")
      )
    }
  }

  # ==========================================================================
  # OVERALL RESULT
  # ==========================================================================

  failed_checks <- results[
    results$Status %in% c("FAIL", "ERROR") &
      results$Check_Type != "OVERALL_RESULT",
  ]

  overall_status <- ifelse(nrow(failed_checks) == 0, "PASS", "FAIL")

  results <- add_result_row(
    results = results,
    study = selected_study,
    query_name = query_name,
    check_type = "OVERALL_RESULT",
    status = overall_status,
    detail = ifelse(
      overall_status == "PASS",
      "Old and new query results match",
      "Old and new query results do not match"
    )
  )

  return(results)
}

# ============================================================================
# SNOWFLAKE CONNECTION
# ============================================================================

con <- connect_snowflake(
  server    = Sys.getenv("SNOWFLAKE_SERVER"),
  user      = Sys.getenv("SNOWFLAKE_USER"),
  password  = Sys.getenv("SNOWFLAKE_PASSWORD"),
  db        = Sys.getenv("SNOWFLAKE_DATABASE"),
  warehouse = Sys.getenv("BENCHMARK_WAREHOUSE", "DCH_PROD_DIS_5"),
  role      = Sys.getenv("SNOWFLAKE_ROLE")
)

print("✓ Connected successfully")

# ============================================================================
# LOAD QUERY DEFINITIONS FROM CSV
# ============================================================================

# query_definitions_file was set at the top of this script, so it resolves
# from the project root.
if (!file.exists(query_definitions_file)) {
  stop(paste("Query definitions file not found:", query_definitions_file))
}

query_defs <- read.csv(
  query_definitions_file,
  stringsAsFactors = FALSE
)

required_columns <- c("query_name", "query_old", "query_new")
missing_columns <- setdiff(required_columns, names(query_defs))

if (length(missing_columns) > 0) {
  stop(
    paste(
      "new_query_definitions.csv is missing required columns:",
      paste(missing_columns, collapse = ", ")
    )
  )
}

query_defs <- query_defs[
  !is.na(query_defs$query_name) &
    !is.na(query_defs$query_old) &
    !is.na(query_defs$query_new) &
    trimws(query_defs$query_name) != "" &
    trimws(query_defs$query_old) != "" &
    trimws(query_defs$query_new) != "",
]

print(paste("✓ Loaded", nrow(query_defs), "query definitions"))

# ============================================================================
# FETCH STUDIES FROM SNOWFLAKE
# ============================================================================

studies <- query_snowflake(
  "SELECT DISTINCT study_number
   FROM PDIL_PROD.DIS_CORE_DCHADDONS_DOLPHIN_DATA.DOLPHIN_USER_TRACKER_PROD
   WHERE app_name = 'study_metrics'
   ORDER BY study_number DESC",
  custom_connection = con
)$STUDY_NUMBER

print(paste("✓ Fetched", length(studies), "studies"))

# ============================================================================
# PROMPT USER TO SELECT STUDY
# ============================================================================

print("\nAvailable studies:")

for (i in 1:min(20, length(studies))) {
  print(paste("  ", i, "-", studies[i]))
}

if (length(studies) > 20) {
  print(paste("  ... and", length(studies) - 20, "more"))
}

cat("\nEnter study ID, for example BO42353: ")
selected_study <- readLines(n = 1)

if (!(selected_study %in% studies)) {
  print("ERROR: Study not found!")
  disconnect_snowflake(con)
  stop()
}

print(paste("✓ Selected study:", selected_study))

# ============================================================================
# RUN COMPARISONS FOR ALL QUERIES
# ============================================================================

all_results <- data.frame()

for (i in 1:nrow(query_defs)) {
  query_name <- query_defs$query_name[i]

  old_q <- replace_study_placeholder(
    query_text = query_defs$query_old[i],
    selected_study = selected_study
  )

  new_q <- replace_study_placeholder(
    query_text = query_defs$query_new[i],
    selected_study = selected_study
  )

  print(paste0("\n[", i, "/", nrow(query_defs), "] Testing: ", query_name))

  query_results <- tryCatch({
    compare_queries(
      con = con,
      old_query = old_q,
      new_query = new_q,
      query_name = query_name,
      selected_study = selected_study,
      max_diff_rows = max_diff_rows
    )
  }, error = function(e) {
    data.frame(
      Study = selected_study,
      Query_Name = query_name,
      Check_Type = "SCRIPT_ERROR",
      Status = "ERROR",
      Detail = e$message,
      Old_Value = "",
      New_Value = "",
      Difference = "",
      Sample_Difference = "",
      Old_Execution_Time_Seconds = "",
      New_Execution_Time_Seconds = "",
      Timestamp = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
      stringsAsFactors = FALSE
    )
  })

  all_results <- rbind(all_results, query_results)

  overall <- query_results[
    query_results$Check_Type == "OVERALL_RESULT",
  ]

  if (nrow(overall) > 0 && overall$Status[1] == "PASS") {
    print(paste("✅ PASS -", query_name))
  } else {
    print(paste("❌ FAIL -", query_name))
  }
}

# ============================================================================
# SAVE COMPARISON RESULTS
# ============================================================================

if (file.exists(output_file)) {
  existing <- read.csv(output_file, stringsAsFactors = FALSE)
  final_results <- rbind(existing, all_results)
  print(paste("\n✓ Appended to", output_file))
} else {
  final_results <- all_results
  print(paste("\n✓ Created new", output_file))
}

write.csv(final_results, output_file, row.names = FALSE)

# ============================================================================
# SUMMARY
# ============================================================================

summary_results <- all_results[
  all_results$Check_Type == "OVERALL_RESULT",
]

print(paste0("\n", strrep("=", 70)))
print("SUMMARY")
print(strrep("=", 70))
print(paste("Study:", selected_study))
print(paste("Total queries tested:", nrow(summary_results)))
print(paste("Passed:", sum(summary_results$Status == "PASS")))
print(paste("Failed:", sum(summary_results$Status == "FAIL")))
print(paste("Results saved to:", output_file))
print(strrep("=", 70))

# ============================================================================
# DISCONNECT
# ============================================================================

disconnect_snowflake(con)

print("✓ Disconnected")