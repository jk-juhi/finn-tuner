# ══════════════════════════════════════════════════════════════════════════════
# page5.R — FINN chatbot widget UI + response engine
# ══════════════════════════════════════════════════════════════════════════════

# ── Floating widget UI (called once in app.R ui) ──────────────────────────────
finn_widget <- function() {
  div(
    class = "finn-widget",

    div(
      id    = "finn-panel",
      class = "finn-panel finn-panel-closed",

      div(
        class = "finn-panel-header",
        div(
          class = "finn-header-left",
          span(class = "finn-header-icon", finn_logo("chat-logo")),
          div(
            div(class = "finn-header-name",    "FINN"),
            div(class = "finn-header-tagline", "Your query optimizer")
          )
        ),
        div(class = "finn-close-btn", onclick = "toggleFinn()", "✕")
      ),

      div(
        id    = "finn-messages",
        class = "finn-messages",
        div(
          class = "finn-bubble finn-bubble-assistant",
          "👋 Hi! I'm FINN. Ask me about query savings, CO2, runtime, or paste a SQL query and I'll suggest optimizations."
        )
      ),

      div(class = "finn-suggested-wrap", uiOutput("finn_prompts")),

      div(
        class = "finn-input-row",
        tags$input(
          type        = "text",
          id          = "finn_input_box",
          class       = "finn-input",
          placeholder = "Ask FINN something\u2026",
          onkeydown   = "if(event.key==='Enter'){ finnAsk(); }"
        ),
        div(class = "finn-send-btn", onclick = "finnAsk()", "\u27a4")
      )
    ),

    div(
      id      = "finn-toggle",
      class   = "finn-toggle",
      onclick = "toggleFinn()",
      div(class = "finn-fish-icon", finn_logo("toggle-logo")),
      div(class = "finn-label",     "FINN")
    )
  )
}


# ── Response engine (OpenRouter-backed LLM) ────────────────────────────────────

FINN_FALLBACK <- paste(
  "I can currently help with cost, time, CO2, total savings, recommendations,",
  "and simple SQL optimization."
)

# Builds a compact, up-to-date text summary of the loaded dashboard data and
# known SQL before/after pairs, so the LLM's answers stay grounded in the
# CSVs actually loaded for this session (re-built on every call).
finn_build_context <- function(df, query_defs = NULL) {
  if (is.null(df) || nrow(df) == 0) return("No dashboard data is currently loaded.")

  # drop_total_rows() (R/0_utils.R) also copes with a missing query name, which
  # a plain  df[df$Query_Name != "TOTAL", ]  does not - that version turns such
  # a row into a row full of NAs instead of dropping it.
  data <- drop_total_rows(df, "Query_Name")
  if (is.null(data) || nrow(data) == 0) {
    return("No dashboard data is currently loaded.")
  }

  fchf <- function(x) paste0("CHF ", formatC(round(x, 4), format = "f", digits = 4))
  fkg  <- function(x) paste0(formatC(round(x, 6), format = "f", digits = 6), " kg CO2e")
  fms  <- function(x) paste0(round(x, 1), " ms")
  fpct <- function(x) paste0(round(x, 2), "%")

  # Pull each column out once, as numbers. (apply() would turn the whole table
  # into text first and then convert every value back again.)
  column_or_na <- function(name) {
    if (name %in% names(data)) suppressWarnings(as.numeric(data[[name]]))
    else rep(NA_real_, nrow(data))
  }

  before_ms   <- column_or_na("Before_Time_ms")
  after_ms    <- column_or_na("After_Time_ms")
  saved_ms    <- column_or_na("Saved_Time_ms")
  saved_pct   <- column_or_na("Saved_Time_Pct")
  before_chf  <- column_or_na("Before_Cost_CHF")
  after_chf   <- column_or_na("After_Cost_CHF")
  saved_chf   <- column_or_na("Saved_Cost_CHF")
  before_co2  <- column_or_na("Before_CO2_kg")
  after_co2   <- column_or_na("After_CO2_kg")
  saved_co2   <- column_or_na("Saved_CO2_kg")

  # Say plainly which way each query went, so the model never describes a
  # regression as a saving.
  direction <- ifelse(is.na(saved_ms), "unknown",
                      ifelse(saved_ms < 0, "SLOWER after the rewrite",
                             "faster after the rewrite"))

  rows <- paste0(
    "- ", trimws(as.character(data$Query_Name)), ": ", direction, "; ",
    "time ", fms(before_ms), " -> ", fms(after_ms),
    " (", fpct(saved_pct), "), ",
    "cost ", fchf(before_chf), " -> ", fchf(after_chf),
    " (", fchf(saved_chf), "), ",
    "CO2 ", fkg(before_co2), " -> ", fkg(after_co2),
    " (", fkg(saved_co2), ")"
  )

  n_slower <- sum(!is.na(saved_ms) & saved_ms < 0)

  summary_block <- paste0(
    "Totals across ", nrow(data), " queries: ",
    "cost saved ", fchf(sum(saved_chf, na.rm = TRUE)), ", ",
    "CO2 avoided ", fkg(sum(saved_co2, na.rm = TRUE)), ", ",
    "time saved ", fms(sum(saved_ms, na.rm = TRUE)), ", ",
    "overall time reduction ", fpct(weighted_pct(saved_ms, before_ms)), ". ",
    n_slower, " of ", nrow(data), " queries got SLOWER after the rewrite. ",
    "A negative saving means the rewritten query performs worse than the ",
    "original; report that honestly if asked."
  )

  methodology <- paste0(
    "Methodology: Cost(CHF) = (exec_ms / 3,600,000) * credits_per_hour * CHF_per_credit; ",
    "CO2(kg) = (exec_ms / 3,600,000) * credits_per_hour * CO2_factor; ",
    "credits_per_hour = ", unique(data$Credits_Per_Hour)[1], ", ",
    "CHF_per_credit = ", unique(data$Cost_Per_Credit)[1], ", ",
    "CO2_factor = ", unique(data$CO2_Factor)[1], " kgCO2e/credit."
  )

  sql_block <- ""
  if (!is.null(query_defs) && nrow(query_defs) > 0) {
    pairs <- apply(query_defs, 1, function(r) {
      paste0(
        "Query '", trimws(r[["query_name"]]), "':\n",
        "  BEFORE: ", trimws(r[["query_old"]]), "\n",
        "  AFTER:  ", trimws(r[["query_new"]])
      )
    })
    sql_block <- paste0(
      "\n\nKnown before/after SQL optimization examples from this project ",
      "(use these as reference patterns when suggesting optimizations):\n\n",
      paste(pairs, collapse = "\n\n")
    )
  }

  # How many studies these figures cover, when the file records that.
  coverage <- if ("Studies_Counted" %in% names(data)) {
    paste0("Figures are added up over ",
           max(suppressWarnings(as.numeric(data$Studies_Counted)), na.rm = TRUE),
           " studies.")
  } else if ("Study" %in% names(data) &&
             !identical(as.character(data$Study), as.character(data$Query_Name))) {
    paste0("Studies covered: ", paste(unique(data$Study), collapse = ", "), ".")
  } else {
    "Figures are added up over every study in the current benchmark run."
  }

  paste0(
    coverage, "\n\n",
    "Per-query metrics:\n", paste(rows, collapse = "\n"), "\n\n",
    summary_block, "\n\n",
    methodology,
    sql_block
  )
}

finn_system_prompt <- function(context) {
  paste0(
    "You are Finn, a lightweight assistant embedded in an R Shiny dashboard ",
    "that tracks SQL query optimization results (runtime, cost, and CO2 savings) ",
    "for clinical study data queries.\n\n",
    "Your scope is limited to: query cost, runtime, CO2 savings, total savings, ",
    "optimization recommendations, and simple SQL optimization suggestions. ",
    "Do not answer questions outside this scope, and do not invent numbers that ",
    "are not present in the dashboard context below.\n\n",
    "When asked a question about the dashboard, answer using ONLY the data in ",
    "the context below. Reference actual query names and metric values from it.\n\n",
    "When given a SQL query to optimize:\n",
    "  - Replace SELECT * with explicit columns where possible.\n",
    "  - Push filters (WHERE conditions) earlier / before joins where possible.\n",
    "  - Remove unnecessary nested subqueries.\n",
    "  - Suggest better joins or filtering logic.\n",
    "  - If the query is too complex to safely rewrite automatically, say so ",
    "plainly and ask the user to request a manual review instead of guessing.\n",
    "  - If one of the known before/after examples in the context matches or is ",
    "similar to the user's query, prefer that real optimized version.\n\n",
    "If the question is unclear, unsupported, or outside your scope, respond ",
    "with exactly this line and nothing else:\n",
    "\"", FINN_FALLBACK, "\"\n\n",
    "Keep answers concise and use the dashboard's own units (CHF, kg CO2e, ms/s).\n\n",
    "Formatting rules — this is a plain-text chat bubble, not a markdown renderer:\n",
    "  - Do not use markdown at all: no **bold**, no italics, no # headers, no backtick code fences.\n",
    "  - For lists, start each line with a plain dash and a space (\"- \"), nothing else.\n",
    "  - Use short lines and blank lines between sections instead of headers.\n\n",
    "=== DASHBOARD CONTEXT ===\n", context, "\n=== END CONTEXT ==="
  )
}

# Safety net in case the model ignores the plain-text instruction above —
# strips common markdown markers so the chat bubble (plain textContent, no
# markdown rendering) never shows literal *, #, or ` characters.
finn_clean_markdown <- function(text) {

  if (is.null(text) || length(text) == 0 || nchar(text) == 0) {
    return(text)
  }

  # WHAT TO WATCH FOR
  # A pattern that R cannot compile makes every call throw. The caller wraps this
  # in tryCatch, so the error is swallowed and the user gets the canned fallback
  # line EVERY time, even when the API call worked perfectly.
  #
  # The patterns below deliberately avoid look-around syntax. They are longer
  # but readable, and a mistake in one is obvious.

  # ORDER MATTERS HERE.  Code is unwrapped first, so that an asterisk inside a
  # SQL snippet (SELECT * FROM t) is just a character by the time the emphasis
  # rules below run, instead of being mistaken for the start of *italic*.

  # Fenced code blocks: ```sql ... ``` -> keep the code, drop the fence lines.
  text <- gsub("```[A-Za-z]*\n?", "", text)

  # Inline code: `SELECT 1` -> SELECT 1
  text <- gsub("`([^`]+)`", "\\1", text)

  # Any leftover stray backticks.
  text <- gsub("`", "", text)

  # Bold and italic.  Two notes on the patterns:
  #
  #   * "[^\n]" rather than "." - in R's default regular expressions a dot
  #     DOES match a newline, so ".+?" happily ran from one line to the next
  #     and deleted everything in between.
  #   * the two-character markers are handled before the one-character ones,
  #     otherwise the single-asterisk rule would eat half of a **bold** pair.
  text <- gsub("\\*\\*([^\n]+?)\\*\\*", "\\1", text)   # **bold**
  text <- gsub("__([^_\n]+?)__",        "\\1", text)   # __bold__
  text <- gsub("\\*([^*\n]+?)\\*",      "\\1", text)   # *italic*

  # There is deliberately NO rule for _italic_.  Almost every name in this
  # project is snake_case (DOLPHIN_QUERIES, Saved_Time_ms), and a single
  # underscore rule would quietly strip the underscores out of all of them.

  # Horizontal rules on their own line: --- or *** or ___
  text <- gsub("(?m)^[ \t]*([-*_])\\1{2,}[ \t]*$", "", text, perl = TRUE)

  # Headers: ## Heading -> Heading
  text <- gsub("(?m)^[ \t]*#{1,6}[ \t]*", "", text, perl = TRUE)

  # Bullets written with * or + become plain dashes.
  text <- gsub("(?m)^[ \t]*[*+][ \t]+", "- ", text, perl = TRUE)

  # Three or more blank lines collapse to one blank line.
  text <- gsub("\n{3,}", "\n\n", text)

  trimws(text)
}

# Calls the OpenRouter chat-completions API. Never throws — any failure
# (missing key, network error, timeout, malformed response) degrades to the
# fixed FINN_FALLBACK line instead of surfacing an error to the user.
finn_llm_reply <- function(question, df, query_defs = NULL) {
  message("Finn [input]: ", question)

  api_key <- Sys.getenv("OPENROUTER_API_KEY")
  if (nchar(trimws(api_key)) == 0) {
    message("Finn [output]: (fallback — OPENROUTER_API_KEY not set)")
    return(FINN_FALLBACK)
  }

  model <- Sys.getenv("OPENROUTER_MODEL")
  if (nchar(trimws(model)) == 0) model <- "openrouter/free"
  message("Finn [model]: ", model)

  system_prompt <- finn_system_prompt(finn_build_context(df, query_defs))

  reply <- tryCatch({
    resp <- httr::POST(
      url = "https://openrouter.ai/api/v1/chat/completions",
      httr::add_headers(Authorization = paste("Bearer", api_key)),
      httr::timeout(20),
      body = list(
        model    = model,
        messages = list(
          list(role = "system", content = system_prompt),
          list(role = "user",   content = question)
        )
      ),
      encode = "json"
    )

    if (httr::http_error(resp))
      stop("OpenRouter HTTP ", httr::status_code(resp), ": ",
           httr::content(resp, as = "text", encoding = "UTF-8"))

    parsed <- jsonlite::fromJSON(
      httr::content(resp, as = "text", encoding = "UTF-8"),
      simplifyVector = FALSE
    )
    answer <- parsed$choices[[1]]$message$content
    if (is.null(answer) || nchar(trimws(answer)) == 0) stop("Empty response from OpenRouter")

    finn_clean_markdown(answer)
  }, error = function(e) {
    message("Finn OpenRouter call failed: ", conditionMessage(e))
    FINN_FALLBACK
  })

  message("Finn [output]: ", reply)
  reply
}

finn_response <- function(question, df, query_defs = NULL) {
  if (is.null(question) || nchar(trimws(question)) == 0)
    return("Ask me anything about the queries — cost, CO2, runtime, savings, or paste a SQL query to optimize.")

  finn_llm_reply(trimws(question), df, query_defs)
}


# ── Server logic (called from app.R server) ───────────────────────────────────
finn_server <- function(input, output, session, df, query_defs = NULL) {

  output$finn_prompts <- renderUI({
    prompts <- list(
      list(id = "fp_summary", label = "📊 Summary"),
      list(id = "fp_cost",    label = "💰 Top cost"),
      list(id = "fp_co2",     label = "🌱 Top CO2"),
      list(id = "fp_runtime", label = "⚡ Top runtime"),
      list(id = "fp_sql",     label = "🛠 Optimize a query"),
      list(id = "fp_method",  label = "📘 How calculated?"),
      list(id = "fp_help",    label = "🐟 Help")
    )
    lapply(prompts, function(p)
      actionButton(p$id, label = p$label, class = "finn-prompt-btn"))
  })

  prompt_map <- list(
    fp_summary = "Give me an executive summary.",
    fp_cost    = "Which query saved the most cost?",
    fp_co2     = "Which query avoided the most CO2?",
    fp_runtime = "Which query saved the most runtime?",
    fp_sql     = "Can you optimize this query: SELECT * FROM DOLPHIN_QUERIES WHERE STUDY = 'BO42353'?",
    fp_method  = "How is cost calculated?",
    fp_help    = "Help"
  )

  lapply(names(prompt_map), function(pid) {
    observeEvent(input[[pid]], {
      session$sendCustomMessage("finnSetInput", prompt_map[[pid]])
    }, ignoreInit = TRUE)
  })

  observeEvent(input$finn_question, {
    req(nchar(trimws(input$finn_question)) > 0)
    q <- trimws(input$finn_question)

    session$sendCustomMessage("finnAppendBubble",
      list(cls = "finn-bubble-user", text = q))
    session$sendCustomMessage("finnTyping", TRUE)

    ans <- finn_response(q, df, query_defs)

    session$sendCustomMessage("finnAppendBubble",
      list(cls = "finn-bubble-assistant", text = ans))
  })
}