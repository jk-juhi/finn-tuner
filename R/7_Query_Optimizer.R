#By Vedant (original page). Rebuilt in Dec 2026 around the built-in analyzer.

# ══════════════════════════════════════════════════════════════════════════════
# 7_Query_Optimizer.R — the Query Optimizer page (what the user sees)
# ══════════════════════════════════════════════════════════════════════════════
#
# WHAT IT DOES
#   The user pastes a SQL query, says what they need (same output / output may
#   change / shrink the result / only check), and gets back: what is wrong or
#   slow, a revised query with the safe edits made, a side-by-side view of what
#   changed, and SQL they can run in Snowflake to prove the output is the same.
#
# WHERE THE WORK HAPPENS
#   All the analysis is in R/7_SQL_Analyzer.R (analyze_sql). This file only
#   builds the page and shows what that returns.
#
# WHAT LEAVES THE APP
#   Nothing. The SQL is analysed inside this R process. There is no call to an
#   AI service or to Snowflake, and the SQL is not written to any file or log.
#   The "Earlier in this session" list lives in memory for this browser tab only.
#
# WHAT IT READS
#   df (df_query_summary) only to quote our own Dolphin benchmark in one note.


# ── Constants ────────────────────────────────────────────────────────────────
# A sample that trips several rules: SELECT *, a LEFT JOIN that the WHERE turns
# into an INNER JOIN, a function around a column, and a NOT IN subquery.
QO_SAMPLE_SQL <- paste(
  "SELECT *",
  "FROM study_events e",
  "LEFT JOIN sites s ON s.site_id = e.site_id",
  "WHERE s.status = 'ACTIVE'",
  "  AND DATE(e.created_at) = '2026-01-15'",
  "  AND e.subject_id NOT IN (SELECT subject_id FROM withdrawn_subjects);",
  sep = "\n"
)

# The goal names the analyzer understands, and how the page words them.
QO_GOAL_LABELS <- c(
  identical  = "Make it faster, output stays identical",
  may_change = "Make it faster, output may change",
  shrink     = "Shrink the result (fewer rows or columns)",
  check_only = "Only check for mistakes"
)


# ── The page ─────────────────────────────────────────────────────────────────
query_optimizer_page <- function() {

  # One radio button: a bold name and a grey line of explanation.
  goal_choice <- function(label, hint) {
    tagList(span(class = "qo-goal-title", label), span(class = "qo-goal-hint", hint))
  }

  div(
    class = "dashboard-content qo-page",

    # Title row: name on the left, "nothing leaves the app" badge on the right
    div(
      class = "page-intro-card qo-hero",
      div(
        div(class = "section-eyebrow", "SQL Optimization Assistant"),
        h3("Query Optimizer"),
        p(class = "qo-subtitle",
          "Paste a Snowflake query. It is checked for mistakes and slow patterns, and ",
          "improved only in the ways you allow.")
      ),
      uiOutput("qo_mode_badge", inline = TRUE)
    ),

    # What the user needs
    div(
      class = "panel-card qo-options",
      div(class = "panel-header", "What do you need?"),
      radioButtons(
        "qo_goal", label = NULL, selected = "identical",
        choiceValues = names(QO_GOAL_LABELS),
        choiceNames  = list(
          goal_choice(QO_GOAL_LABELS[["identical"]],
                      "Only edits that cannot change the rows you get."),
          goal_choice(QO_GOAL_LABELS[["may_change"]],
                      "Also fixes mistakes and uses cheaper forms such as UNION ALL."),
          goal_choice(QO_GOAL_LABELS[["shrink"]],
                      "You choose the columns, a row limit or a date range."),
          goal_choice(QO_GOAL_LABELS[["check_only"]],
                      "Lists problems and changes none of your SQL.")
        )
      ),
      checkboxInput("qo_check_bugs",
                    "Also check for errors and bugs (always on for \"Only check\")",
                    value = TRUE),

      # These four boxes only appear for the shrink goal.
      conditionalPanel(
        condition = "input.qo_goal == 'shrink'",
        div(
          class = "qo-shrink-grid",
          textInput("qo_shrink_columns", "Columns I need", placeholder = "id, name, status"),
          textInput("qo_shrink_rows", "Maximum rows", placeholder = "100"),
          textInput("qo_shrink_date_column", "Date column", placeholder = "created_at"),
          textInput("qo_shrink_days", "Only the last ... days", placeholder = "30")
        ),
        div(class = "qo-hint",
            "Columns replace a plain SELECT *. Rows and days are added to the outermost query.")
      )
    ),

    # The SQL box
    div(
      class = "panel-card",
      div(class = "panel-header", "Your SQL"),
      div(class = "qo-editor", uiOutput("qo_editor_box")),
      div(
        class = "qo-actions-row",
        actionButton("qo_analyze", "\U1F50D Analyze query",
                     class = "finn-topbar-btn qo-analyze-btn"),
        actionButton("qo_sample", "Load sample", class = "qo-ghost-btn"),
        actionButton("qo_clear",  "Clear",       class = "qo-ghost-btn")
      ),
      div(class = "qo-hint",
          "\U1F512 Your SQL stays in this app: it is not sent anywhere, not run on ",
          "Snowflake, and not saved. Please still avoid pasting real patient data.")
    ),

    uiOutput("qo_results"),
    uiOutput("qo_history_box")
  )
}


# ── The server ───────────────────────────────────────────────────────────────
query_optimizer_server <- function(input, output, session, df) {

  qo_result   <- reactiveVal(NULL)    # what analyze_sql() last returned
  qo_history  <- reactiveVal(list())  # earlier analyses, newest first (max 5)
  qo_last_sql <- reactiveVal("")      # so the box refills when you come back to the page

  # The SQL box is drawn by the server so it can start with the last SQL used.
  # isolate() means it is only redrawn when the page itself is redrawn, not on
  # every change to qo_last_sql (which would reset the cursor while typing).
  output$qo_editor_box <- renderUI({
    textAreaInput(
      "qo_sql_input", label = NULL, rows = 10, width = "100%",
      value = isolate(qo_last_sql()),
      placeholder = "Paste your SQL query here..."
    )
  })

  observeEvent(input$qo_sample, {
    updateTextAreaInput(session, "qo_sql_input", value = QO_SAMPLE_SQL)
    qo_last_sql(QO_SAMPLE_SQL)
  })

  observeEvent(input$qo_clear, {
    updateTextAreaInput(session, "qo_sql_input", value = "")
    qo_last_sql("")
    qo_result(NULL)
  })

  observeEvent(input$qo_analyze, {

    sql  <- input$qo_sql_input
    goal <- input$qo_goal
    if (is.null(sql))  sql  <- ""
    if (is.null(goal)) goal <- "identical"

    check_bugs <- isTRUE(input$qo_check_bugs) || goal == "check_only"
    shrink <- list(
      columns     = input$qo_shrink_columns,
      max_rows    = input$qo_shrink_rows,
      date_column = input$qo_shrink_date_column,
      days        = input$qo_shrink_days
    )

    result <- analyze_sql(sql, goal = goal, check_bugs = check_bugs, shrink = shrink)
    qo_result(result)
    qo_last_sql(sql)

    # The log gets sizes and counts only. The SQL itself is never written down.
    qo_log(sprintf("Analysed a query: %d characters, goal %s, %d findings, %d edits.",
                   nchar(sql), goal, length(result$findings), result$n_applied))

    if (!isTRUE(result$is_empty)) qo_remember(sql, goal, result)
  })

  # Adds an analysis to the session history: newest first, five at most, and
  # the same SQL with the same goal is not listed twice in a row.
  qo_remember <- function(sql, goal, result) {
    history <- qo_history()
    if (length(history) > 0 && identical(history[[1]]$sql, sql) &&
        identical(history[[1]]$goal, goal)) {
      return(invisible(NULL))
    }
    entry <- list(sql = sql, goal = goal, n_findings = length(result$findings),
                  n_applied = result$n_applied, time = format(Sys.time(), "%H:%M"))
    history <- c(list(entry), history)
    if (length(history) > 5) history <- history[1:5]
    qo_history(history)
  }

  # Clicking an item in the history puts its SQL and goal back in the form.
  observeEvent(input$qo_history_pick, {
    history <- qo_history()
    index <- input$qo_history_pick
    if (is.null(index) || index < 1 || index > length(history)) return()
    updateTextAreaInput(session, "qo_sql_input", value = history[[index]]$sql)
    updateRadioButtons(session, "qo_goal", selected = history[[index]]$goal)
    qo_last_sql(history[[index]]$sql)
  })

  output$qo_mode_badge <- renderUI({
    span(class = "qo-ai-badge qo-badge-rule",
         "\U1F512 Built-in analyzer \u00b7 your SQL stays in this app")
  })

  # ── The results ───────────────────────────────────────────────────────────
  output$qo_results <- renderUI({

    result <- qo_result()
    if (is.null(result)) return(NULL)

    if (isTRUE(result$is_empty)) {
      return(div(class = "panel-card",
                 div(class = "qo-info-banner", "Paste a SQL query above and click Analyze.")))
    }

    findings <- result$findings

    # How many of each kind?
    n_bug <- 0L; n_speed <- 0L
    for (finding in findings) {
      if (finding$kind == "bug")   n_bug   <- n_bug + 1L
      if (finding$kind == "speed") n_speed <- n_speed + 1L
    }

    # Did any applied edit possibly change the rows?
    output_text <- "Not changed"
    if (result$n_applied > 0) output_text <- "Expected identical"
    for (finding in findings) {
      if (finding$applied && finding$changes_output %in% c("maybe", "yes")) {
        output_text <- "May change"
      }
    }

    # Things the user should know about how their text was read.
    notes <- list()
    if (!result$parse_ok) {
      notes[[length(notes) + 1L]] <- div(
        class = "qo-warning-banner",
        "The SQL is not well formed (see the first findings). The other checks were skipped.")
    }
    if (result$parse_ok && result$block_count == 0L) {
      notes[[length(notes) + 1L]] <- div(
        class = "qo-warning-banner",
        "No SELECT query was found, so nothing was analysed. This page checks SELECT ",
        "queries, including the SQL inside CREATE FUNCTION ... AS '...'.")
    }
    if (nzchar(result$body_quote)) {
      notes[[length(notes) + 1L]] <- div(
        class = "qo-info-banner",
        "This is a function definition. The SQL inside its body was analysed.")
    }
    if (isTRUE(result$extra_statements)) {
      notes[[length(notes) + 1L]] <- div(
        class = "qo-info-banner",
        "Your text has more than one statement. Only the first was analysed; the rest is unchanged.")
    }

    tagList(

      # The summary strip
      div(
        class = "qo-stat-row",
        qo_stat_tile("Possible bugs", n_bug),
        qo_stat_tile("Speed tips",    n_speed),
        qo_stat_tile("Edits made",    result$n_applied),
        qo_stat_tile("Output",        output_text)
      ),

      div(
        class = "panel-card",
        div(class = "panel-header", "Before you rely on this"),
        div(class = "qo-info-banner",
            tags$strong("Nothing here was run on Snowflake, so nothing is measured. "),
            "Goal used: ", QO_GOAL_LABELS[[result$goal]], ". ",
            qo_benchmark_note(df))
      ),

      notes,

      # The findings
      div(
        class = "panel-card",
        div(class = "panel-header", "What was found"),
        if (length(findings) == 0L && result$parse_ok && result$block_count > 0L) {
          div(class = "qo-info-banner",
              "Nothing found. That means none of our checks fired, not that the query is perfect.")
        } else {
          div(class = "qo-finding-list",
              lapply(seq_along(findings), function(i) qo_finding_card(findings[[i]], i)))
        }
      ),

      # The revised SQL, or why there is none
      qo_revised_card(result),

      # How to prove it
      qo_verify_card(result)
    )
  })

  # ── Earlier in this session ───────────────────────────────────────────────
  output$qo_history_box <- renderUI({
    history <- qo_history()
    if (length(history) == 0L) return(NULL)

    rows <- lapply(seq_along(history), function(i) {
      entry <- history[[i]]
      first_line <- trimws(strsplit(entry$sql, "\n", fixed = TRUE)[[1]][1])
      if (nchar(first_line) > 70) first_line <- paste0(substr(first_line, 1, 67), "...")
      tags$button(
        class = "qo-history-item",
        onclick = sprintf("Shiny.setInputValue('qo_history_pick', %d, {priority: 'event'})", i),
        span(class = "qo-history-time", entry$time),
        span(class = "qo-history-sql", first_line),
        span(class = "qo-history-goal", QO_GOAL_LABELS[[entry$goal]]),
        span(class = "qo-history-count",
             entry$n_findings, " finding(s), ", entry$n_applied, " edit(s)")
      )
    })

    div(
      class = "panel-card",
      div(class = "panel-header", "Earlier in this session"),
      div(class = "qo-hint",
          "Kept in memory for this browser tab only. It disappears when you close or reload the page."),
      div(class = "qo-history-list", rows)
    )
  })
}


# ── Pieces of the results ────────────────────────────────────────────────────

# One number in the summary strip.
qo_stat_tile <- function(label, value) {
  div(class = "qo-stat",
      div(class = "qo-stat-label", label),
      div(class = "qo-stat-value", value))
}

# Turns text into HTML. Text between `backticks` becomes <code>.
# strsplit() on the backtick gives: plain, code, plain, code, ... so the
# even-numbered pieces are code and the odd-numbered ones are plain text.
qo_inline_code <- function(text) {
  pieces <- strsplit(text, "`", fixed = TRUE)[[1]]
  parts  <- list()
  for (i in seq_along(pieces)) {
    if (i %% 2 == 0) {
      parts[[i]] <- tags$code(pieces[i])
    } else {
      parts[[i]] <- pieces[i]
    }
  }
  tagList(parts)
}

# A small coloured label such as "Possible bug" or "Applied".
qo_tag <- function(text, kind) {
  span(class = paste("qo-tag", paste0("qo-tag-", kind)), text)
}

# One finding: its tags, title, where it is, why it matters and what to do.
qo_finding_card <- function(finding, number) {

  kind_tag <- switch(finding$kind,
    bug   = qo_tag("Possible bug", "bug"),
    speed = qo_tag("Speed", "speed"),
    qo_tag("Note", "tidy"))

  # Could acting on this change the rows you get?
  safety_tag <- NULL
  if (finding$kind != "tidy") {
    safety_tag <- switch(finding$changes_output,
      no    = qo_tag("Output unchanged", "safe"),
      maybe = qo_tag("May change output", "risk"),
      yes   = qo_tag("Changes output", "risk"),
      NULL)
  }

  # Was the edit made?
  status_tag <- NULL
  if (isTRUE(finding$applied)) {
    status_tag <- qo_tag("Edit applied", "applied")
  } else if (!is.null(finding$edit)) {
    status_tag <- qo_tag("Edit not applied for this goal", "muted")
  }

  div(
    class = "qo-finding",
    div(class = "qo-finding-num", number),
    div(
      class = "qo-finding-body",
      div(class = "qo-tags", kind_tag, safety_tag, status_tag),
      div(class = "qo-finding-title", qo_inline_code(finding$title)),
      if (nzchar(finding$snippet)) div(
        class = "qo-finding-where",
        span(class = "qo-where-line", paste("Line", finding$line)),
        tags$code(finding$snippet)
      ),
      p(class = "qo-finding-why", qo_inline_code(finding$why)),
      p(class = "qo-finding-fix", tags$strong("What to do: "), qo_inline_code(finding$fix))
    )
  )
}

# A copy button for the <pre> block whose id is `target_id`.
qo_copy_button <- function(target_id, label = "\U1F4CB Copy SQL") {
  tags$button(
    class = "finn-topbar-btn qo-copy-btn",
    onclick = paste0(
      "navigator.clipboard.writeText(",
      "document.getElementById('", target_id, "').innerText",
      ").then(() => { this.textContent = '\u2713 Copied'; ",
      "setTimeout(() => this.textContent = '", label, "', 1500); });"
    ),
    label
  )
}

# A block of SQL with its copy button.
qo_code_block <- function(id, sql) {
  tagList(tags$pre(id = id, class = "qo-code", sql), qo_copy_button(id))
}

# The "show what changed" table: old line number, new line number, the line.
qo_diff_view <- function(rows) {
  lines <- lapply(seq_len(nrow(rows)), function(i) {
    sign <- switch(rows$tag[i], added = "+", removed = "-", "")
    div(
      class = paste("qo-diff-row", paste0("qo-diff-", rows$tag[i])),
      span(class = "qo-diff-num", if (is.na(rows$old_line[i])) "" else rows$old_line[i]),
      span(class = "qo-diff-num", if (is.na(rows$new_line[i])) "" else rows$new_line[i]),
      span(class = "qo-diff-sign", sign),
      span(class = "qo-diff-text", rows$text[i])
    )
  })
  div(class = "qo-diff", div(class = "qo-diff-inner", lines))
}

# The revised SQL, with the diff; or the reason there is none.
qo_revised_card <- function(result) {

  if (result$n_applied == 0L) {
    reason <- "No edit was made. Anything above that needs a decision is listed under \"What was found\"."
    if (result$goal == "check_only") {
      reason <- "This goal never changes your SQL. The fixes are described in the findings above."
    }
    return(div(class = "panel-card",
               div(class = "panel-header", "Revised SQL"),
               div(class = "qo-info-banner", reason)))
  }

  rows <- sql_diff_rows(result$original_sql, result$revised_sql)

  div(
    class = "panel-card",
    div(class = "panel-header", "Revised SQL"),
    qo_code_block("qo_revised_sql_pre", result$revised_sql),
    tags$details(
      class = "qo-details", open = NA,
      tags$summary("Show what changed"),
      if (nrow(rows) > 0L) qo_diff_view(rows)
    )
  )
}

# The "check it yourself" steps. We cannot run anything, so this is where "same
# output" gets proven by the user, in Snowflake.
qo_verify_card <- function(result) {

  if (result$n_applied == 0L) return(NULL)

  timing_step <- tags$li(
    "Run the original and the revised query a few times each, then compare the run ",
    "times and \"Partitions scanned\" in the Query Profile.")
  cache_step <- tags$li(
    "Turn the result cache off so a repeat run cannot look fast for free: ",
    tags$code("ALTER SESSION SET USE_CACHED_RESULT = FALSE;"))

  if (is.null(result$compare_sql)) {
    why <- "The revised SQL is a function definition, so it cannot be wrapped in a comparison query."
    if (result$goal == "shrink") {
      why <- "The result is smaller on purpose, so a row-for-row comparison does not apply."
    }
    return(div(
      class = "panel-card",
      div(class = "panel-header", "Check it yourself in Snowflake"),
      div(class = "qo-hint", why),
      tags$ol(class = "qo-steps", cache_step, timing_step)
    ))
  }

  div(
    class = "panel-card",
    div(class = "panel-header", "Check it yourself in Snowflake"),
    div(class = "qo-hint",
        "Nothing was run here, so \"same output\" is not proven yet. Do this once before you rely on the revised query."),
    tags$ol(
      class = "qo-steps",
      cache_step,
      tags$li("Run the row counts. Both rows must show the same number.",
              qo_code_block("qo_compare_counts_pre", result$compare_sql$row_counts)),
      tags$li("Run the differences. It must return no rows (a row means the two queries disagree on it).",
              qo_code_block("qo_compare_diff_pre", result$compare_sql$differences)),
      timing_step
    )
  )
}

# One sentence from our own benchmark, so the page does not oversell. It is
# worked out from the loaded CSV, so it stays true when the benchmark is re-run.
qo_benchmark_note <- function(df) {

  if (is.null(df) || !("Saved_Time_ms" %in% names(df))) return(NULL)
  saved <- df$Saved_Time_ms[!is.na(df$Saved_Time_ms)]
  if (length(saved) == 0L) return(NULL)

  faster <- sum(saved > 0)
  slower <- sum(saved < 0)
  paste0("In our own Dolphin benchmark, ", faster, " of ", length(saved),
         " rewritten queries ran faster and ", slower, " ran slower. ",
         "Fewer warnings does not guarantee a faster query, so time the old and new ",
         "versions on your own data.")
}


# ── Logging ──────────────────────────────────────────────────────────────────
# Writes to the R console AND appends a timestamped line to
# logs/query_optimizer.log (the folder is created on first use and is already in
# .gitignore). Callers pass sizes and counts only, never the SQL.
qo_log <- function(msg, level = "INFO") {
  line <- sprintf("[%s] %s  %s",
                  format(Sys.time(), "%Y-%m-%d %H:%M:%S"), level, msg)
  message(line)
  tryCatch({
    if (!dir.exists("logs")) dir.create("logs", showWarnings = FALSE)
    cat(line, "\n", file = "logs/query_optimizer.log", append = TRUE)
  }, error = function(e) {
    # Never let a logging failure break the page.
    message("[qo_log] failed to write file log: ", conditionMessage(e))
  })
  invisible(NULL)
}
