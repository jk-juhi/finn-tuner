# ══════════════════════════════════════════════════════════════════════════════
# R/2_Query Details.R — Query Details page UI + server
#
# Grain: the table is one row per STUDY, from data/top_accessed_studies.csv
# (STUDY_LEVEL_FILE in R/0_utils.R). The query-by-query breakdown behind a study
# comes from data/top_study_query_level.csv (QUERY_DETAIL_FILE). Both are written
# by scripts/top_accessed_studies.R. Every path here has to survive those files
# being missing, empty, or partial (a benchmark run adds studies as it goes).
#
# Note on the study figures: total_all_studies.R records a study as the MEAN
# across its query pairs, not the sum (see its own header line). So the
# breakdown rows average to the study row above them rather than adding up to
# it. The grain note under the table says so, because otherwise it reads as a
# bug.
# ══════════════════════════════════════════════════════════════════════════════

# Study names carry a trailing "*" when some of their query pairs failed. The
# query CSV never stars, so strip it before matching the two files against
# each other.
p2_base_study <- function(x) sub("\\*+$", "", trimws(as.character(x)))

# Both tables show the same twelve metric columns and only differ in their
# leading label column, so format them in one place and the two stay in step.
p2_format_metrics <- function(d) {
  data.frame(
    Before_Time = fmt_ms(d$Before_Time_ms),
    After_Time  = fmt_ms(d$After_Time_ms),
    Time_Saved  = fmt_ms(d$Saved_Time_ms),
    Time_Pct    = paste0(round(d$Saved_Time_Pct, 2), "%"),
    Before_Cost = fmt_chf(d$Before_Cost_CHF, 6),
    After_Cost  = fmt_chf(d$After_Cost_CHF,  6),
    Cost_Saved  = fmt_chf(d$Saved_Cost_CHF,  6),
    Cost_Pct    = paste0(round(d$Saved_Cost_Pct, 2), "%"),
    Before_CO2  = fmt_kg(d$Before_CO2_kg, 6),
    After_CO2   = fmt_kg(d$After_CO2_kg,  6),
    CO2_Saved   = fmt_kg(d$Saved_CO2_kg,  6),
    CO2_Pct     = paste0(round(d$Saved_CO2_Pct, 2), "%"),
    stringsAsFactors = FALSE,
    check.names      = FALSE
  )
}

P2_METRIC_HEADERS <- c(
  "Runtime Before", "Runtime After", "Time Saved", "Time Reduction %",
  "Cost Before", "Cost After", "Cost Saved", "Cost Reduction %",
  "CO2 Before", "CO2 After", "CO2 Saved", "CO2 Reduction %"
)

# An empty table that still has all its columns.
#
# WHY THIS EXISTS: DT::datatable() is given a list of column headings, and it
# stops with an error if that list is longer than the number of columns in the
# data.  A bare data.frame() has NO columns, so handing one over along with
# thirteen headings crashed the panel before the user had clicked anything.
# This builds the same shape with no rows in it, so the "nothing to show here"
# message can actually appear.
p2_empty_table <- function(first_column_name) {

  empty <- data.frame(placeholder = character(0), stringsAsFactors = FALSE)
  names(empty) <- first_column_name

  for (column_name in c("Before_Time", "After_Time", "Time_Saved", "Time_Pct",
                        "Before_Cost", "After_Cost", "Cost_Saved", "Cost_Pct",
                        "Before_CO2",  "After_CO2",  "CO2_Saved",  "CO2_Pct")) {
    empty[[column_name]] <- character(0)
  }

  empty
}


# ── UI ────────────────────────────────────────────────────────────────────────
query_details_page <- function() {
  div(
    class = "dashboard-content",

    div(
      class = "page-intro-card",
      div(class = "section-eyebrow", "Study-Level Evidence"),
      h3("Optimisation Details"),
      p("Runtime, cost, and CO2 impact per study, before and after optimisation.
         Ranked by cost before optimisation. Select a study to see the
         query-by-query breakdown behind its figures.")
    ),

    div(
      class = "panel-card",
      div(
        class = "panel-header-row",
        div(class = "panel-header", "Study-Level Optimisation"),
        downloadButton("p2_download", label = "Export CSV",
                       class = "download-btn")
      ),
      uiOutput("p2_grain_note"),
      DTOutput("p2_table")
    ),

    div(
      class = "panel-card",
      div(class = "panel-header", textOutput("p2_breakdown_header", inline = TRUE)),
      uiOutput("p2_breakdown_note"),
      DTOutput("p2_query_table")
    )
  )
}


# ── Server ────────────────────────────────────────────────────────────────────
# df_study : one row per study  (top_accessed_studies.csv)
# df_query : one row per study x query (top_study_query_level.csv); NULL until
#            the benchmark has been run at least once.
query_details_server <- function(input, output, session, df_study, df_query = NULL) {

  # ── Normalise the two inputs ────────────────────────────────────────────────
  studies_df <- local({
    d <- as.data.frame(df_study, stringsAsFactors = FALSE)
    d$Study_Key <- p2_base_study(d$Study)
    d <- d[nzchar(d$Study_Key) & toupper(d$Study_Key) != "TOTAL", , drop = FALSE]
    d[order(-d$Before_Cost_CHF, na.last = TRUE), , drop = FALSE]
  })

  queries_df <- local({
    if (is.null(df_query) || nrow(df_query) == 0) return(NULL)
    d <- as.data.frame(df_query, stringsAsFactors = FALSE)
    d$Study_Key <- p2_base_study(d$Study)
    d <- d[nzchar(d$Study_Key) & toupper(d$Query_Name) != "TOTAL", , drop = FALSE]
    if (nrow(d) == 0) NULL else d
  })

  # How many queries were captured for each study — drives the "Queries" column
  # and the "not yet captured" messaging.
  # A named integer vector, not the table() object it comes from: indexing a
  # table with an absent name throws rather than returning NA, and most studies
  # will be absent until the benchmark has worked through them.
  query_counts <- if (is.null(queries_df)) {
    integer(0)
  } else {
    tb <- table(queries_df$Study_Key)
    stats::setNames(as.integer(tb), names(tb))
  }

  captured_for <- function(study_key) {
    if (length(query_counts) == 0) return(0L)
    n <- query_counts[study_key]
    if (length(n) == 0 || is.na(n)) 0L else as.integer(n)
  }

  # ── The study table's underlying rows ───────────────────────────────────────
  # One row per study, ranked as in the file, with how many query details were
  # captured for it.
  table_rows <- reactive({
    out <- studies_df
    out$Queries <- vapply(out$Study_Key, function(k) {
      n <- captured_for(k)
      if (n == 0L) "–" else as.character(n)
    }, character(1))
    out
  })

  # What actually goes on screen, and into the export.
  table_display <- reactive({
    d <- table_rows()
    # Still hand back all the columns when there are no rows, so the table can
    # draw its "no studies match" message instead of erroring.  See
    # p2_empty_table() at the top of this file.
    if (nrow(d) == 0) {
      return(p2_empty_table("Study"))
    }
    out <- cbind(
      data.frame(Study = d$Study, stringsAsFactors = FALSE),
      p2_format_metrics(d)
    )
    if (!is.null(d$Queries)) out$Queries <- d$Queries
    out
  })

  output$p2_grain_note <- renderUI({
    div(class = "grain-note",
        paste0("Each figure is the average across that study's query pairs, as ",
               "recorded by total_all_studies.R — the breakdown below averages ",
               "to the row above it rather than summing to it."))
  })

  output$p2_table <- renderDT({
    d <- table_display()
    cols <- c("Study", P2_METRIC_HEADERS)
    if (!is.null(d$Queries)) cols <- c(cols, "Queries")

    datatable(
      d,
      rownames  = FALSE,
      filter    = "top",
      selection = list(mode = "single", target = "row"),
      options   = list(
        pageLength = 15,
        scrollX    = TRUE,
        autoWidth  = FALSE,
        order      = list(),          # already sorted by cost before optimisation
        dom        = "frtip",
        language   = list(emptyTable = "No studies match this filter.")
      ),
      class    = "stripe hover compact",
      colnames = cols
    )
  }, server = FALSE)   # whole table is sent to the browser, so paging needs no round trip

  # ── Breakdown panel, driven by the selected row ─────────────────────────────
  selected_study <- reactive({
    i <- input$p2_table_rows_selected
    d <- table_rows()
    if (is.null(i) || length(i) == 0 || is.na(i[1]) || nrow(d) == 0) return(NULL)
    k <- d$Study_Key[i[1]]
    if (is.na(k)) NULL else k
  })

  breakdown_rows <- reactive({
    k <- selected_study()
    if (is.null(k) || is.null(queries_df)) return(NULL)
    d <- queries_df[queries_df$Study_Key %in% k, , drop = FALSE]
    if (nrow(d) == 0) return(NULL)
    d[order(-d$Before_Cost_CHF, na.last = TRUE), , drop = FALSE]
  })

  output$p2_breakdown_header <- renderText({
    k <- selected_study()
    if (is.null(k)) "Query Breakdown" else paste0("Query Breakdown — ", k)
  })

  output$p2_breakdown_note <- renderUI({
    k <- selected_study()
    if (is.null(k)) {
      return(div(class = "grain-note",
                 "Select a study in the table above to see its query breakdown."))
    }
    if (is.null(breakdown_rows())) {
      return(div(
        class = "grain-note grain-note-warn",
        paste0("Query detail has not been captured for ", k, ". Only studies ",
               "benchmarked after per-query recording was added to ",
               "total_all_studies.R have a breakdown.")
      ))
    }
    NULL
  })

  output$p2_query_table <- renderDT({
    d <- breakdown_rows()

    # No study picked yet is the NORMAL state when the page first opens, so
    # this has to be an empty table with the right columns - not a bare
    # data.frame(), which would make DT stop with a column-count error.
    disp <- if (is.null(d)) {
      p2_empty_table("Query")
    } else {
      cbind(data.frame(Query = gsub("_", " ", d$Query_Name), stringsAsFactors = FALSE),
            p2_format_metrics(d))
    }

    datatable(
      disp,
      rownames  = FALSE,
      selection = "none",
      options   = list(
        pageLength = 15,
        scrollX    = TRUE,
        autoWidth  = FALSE,
        order      = list(),
        dom        = "tip",
        language   = list(emptyTable = "No query breakdown to show.")
      ),
      class    = "stripe hover compact",
      colnames = c("Query", P2_METRIC_HEADERS)
    )
  })

  output$p2_download <- downloadHandler(
    filename = function() {
      paste0("query_details_studies_", Sys.Date(), ".csv")
    },
    content = function(file) readr::write_csv(table_display(), file)
  )
}
