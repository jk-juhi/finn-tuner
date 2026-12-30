# =============================================================================
# app.R - FINN-Tuner dashboard
# =============================================================================
#
# What this file does:
#   Builds the page (the "ui" part) and wires up everything that reacts to a
#   click (the "server" part).
#
# What it reads:
#   Nothing directly.  All the CSV reading happens in R/1_data.R.
#
# How to run it - either of these works:
#   shiny::runApp(".")                 the normal way
#   source("app.R")                    also fine, see below
#
# HOW THE FILES FIT TOGETHER
#   Everything the dashboard needs lives in the R/ folder, loaded in filename
#   order:
#
#     R/0_utils.R  the five data file paths, formatters, colours, chart style
#     R/1_data.R   reads the CSVs: df_dashboard, df_study_runs, df_query_detail,
#                  df_query_summary, df_query_defs
#     R/2 .. R/7   one page-building function each
#
#   Shiny loads that folder for you, but ONLY when the app is started with
#   runApp(). If you source() this file by hand nothing gets loaded, so the
#   block below loads it instead. It checks first, so the files are never
#   loaded twice.
# =============================================================================

library(shiny)
library(bslib)
library(dplyr)
library(tidyr)
library(ggplot2)
library(DT)
library(scales)
library(readr)

# plotly is not optional - the main chart cannot be drawn without it - so stop
# with a helpful message rather than a confusing one further down.
if (!requireNamespace("plotly", quietly = TRUE)) {
  stop("FINN-Tuner needs plotly. Run:  install.packages('plotly')")
}
library(plotly)

# httr is used by the FINN chatbot and the Query Optimizer page.  Both of those
# cope on their own if it is missing, so this is a warning and not an error.
if (!requireNamespace("httr", quietly = TRUE)) {
  message("httr is not installed - the chatbot and Query Optimizer will use ",
          "their offline fallbacks. Run:  install.packages('httr')")
}


# -----------------------------------------------------------------------------
# 1. MAKE SURE R IS SITTING IN THE PROJECT FOLDER
# -----------------------------------------------------------------------------
# Every path in this project is relative to the project folder - "data/..." ,
# "R/..." , "www/..." - so R has to be in that folder for any of them to work.
#
# Optional: set PROJECT_FOLDER to the path of this project if you want the app
# to switch to it automatically. Leave it NULL and just start R in the project folder.
PROJECT_FOLDER <- NULL

# How we tell whether R is already in the right place.
#
# This checks for a specific FILE, not for the R/ folder. Plenty of machines
# have a folder called "R" in the home directory - this one does - so
# dir.exists("R") said "yes, you are in the project" while sitting in
# your home folder, and the switch below never happened.
in_project_folder <- function() {
  file.exists("app.R") && file.exists("R/0_utils.R")
}

if (!in_project_folder() && !is.null(PROJECT_FOLDER) && dir.exists(PROJECT_FOLDER)) {
  setwd(PROJECT_FOLDER)
  message("Switched to the project folder: ", PROJECT_FOLDER)
}

# If we still cannot see the project, say so in plain words rather than
# failing later with a confusing "file not found".
if (!in_project_folder()) {
  stop(
    "FINN-Tuner must be run from the project folder.\n",
    "R is currently in: ", getwd(), "\n",
    "There is no app.R and R/0_utils.R here.\n\n",
    "Either start R in the project folder, or edit PROJECT_FOLDER at the top\n",
    "of app.R to point at wherever you keep the project.",
    call. = FALSE
  )
}


# -----------------------------------------------------------------------------
# 2. LOAD THE R/ FOLDER
# -----------------------------------------------------------------------------
# Shiny loads R/ by itself when the app is started with runApp(). It does NOT
# when you source("app.R") by hand (that fails with
# 'could not find function "finn_logo"').
#
# So: load it here if it has not been loaded already. read_csv_file() comes
# from R/0_utils.R, so its absence is what tells us nothing has run yet.
if (!exists("read_csv_file")) {
  for (one_file in sort(list.files("R", pattern = "[.]R$", full.names = TRUE))) {
    source(one_file)
  }
}


# -----------------------------------------------------------------------------
# SAFETY CHECK: DID THE R/ FOLDER ACTUALLY LOAD?
# -----------------------------------------------------------------------------
# Shiny loads every file in R/ before this one runs, so by now the functions
# and data frames listed below should all exist.
#
# WHY THIS CHECK IS HERE: on 10 Nov 2026 a deployment went out with
# R/0_utils.R and R/1_data.R missing, because they had been created but never
# added to git. The app failed with
#
#     Error in finn_logo("chat-logo") : could not find function "finn_logo"
#
# which gives no hint that the real problem is a file that was never shipped.
# The loop below turns that into a message naming the file, so the next person
# does not have to work it out from a stack trace.
required_from_r_folder <- list(
  "R/0_utils.R" = c("read_csv_file", "STUDY_LEVEL_FILE", "read_css", "fmt_ms",
                    "finn_logo", "PAL", "TOP_N", "impact_header"),
  "R/1_data.R"  = c("df_dashboard", "df_query_summary", "df_query_detail"),
  "R/2_Query Details.R"         = c("query_details_page", "query_details_server"),
  "R/3_Sustainability Impact.R" = c("sustainability_page", "sustainability_server"),
  "R/4_Methodology.R"           = c("methodology_page"),
  "R/5_Finn Chatbot.R"          = c("finn_widget", "finn_server"),
  "R/7_Query_Optimizer.R"       = c("query_optimizer_page", "query_optimizer_server"),
  "R/7_SQL_Analyzer.R"          = c("analyze_sql", "sql_tokenize"),
  "R/8_Live_Impact.R"           = c("live_impact_page", "live_impact_server"),
  "R/9_Documentation.R"         = c("documentation_page")
)

# The environment app.R itself is running in. Shiny does not always evaluate
# app.R in the global environment - under runApp() and testServer() it uses a
# dedicated one whose parents include the R/ files - so the lookup below has
# to start HERE and search upwards. Calling exists() without saying where
# starts the search inside the loop instead, which finds nothing at all and
# reports every file as missing.
app_env <- environment()

symbol_is_loaded <- function(symbol_name) {
  exists(symbol_name, envir = app_env, inherits = TRUE)
}

missing_report <- character(0)
for (file_name in names(required_from_r_folder)) {
  wanted  <- required_from_r_folder[[file_name]]
  missing <- wanted[!vapply(wanted, symbol_is_loaded, logical(1))]
  if (length(missing) > 0) {
    missing_report <- c(
      missing_report,
      paste0("  ", file_name, " did not load (missing: ",
             paste(missing, collapse = ", "), ")")
    )
  }
}

if (length(missing_report) > 0) {
  stop(
    "FINN-Tuner cannot start - part of the R/ folder did not load.\n",
    paste(missing_report, collapse = "\n"), "\n\n",
    "Working directory: ", getwd(), "\n",
    "Files found in R/: ", length(list.files("R", pattern = "[.]R$")), "\n\n",
    "Two things cause this:\n",
    "  1. The file really is missing - check it is committed to git and\n",
    "     included in the deployment.\n",
    "  2. R is not in the project folder, so R/ was never found. Start R in\n",
    "     the project folder, or set PROJECT_FOLDER at the top of this file.\n",
    call. = FALSE
  )
}


# -----------------------------------------------------------------------------
# STYLESHEETS
# -----------------------------------------------------------------------------
# read_css() comes from R/0_utils.R and returns nothing if the file is absent.
custom_css <- paste(
  c(read_css("www/custom.css"), read_css("www/custom-dashboard.css"),
    read_css("www/query-optimizer.css"), read_css("www/methodology.css"),
    read_css("www/dark-theme.css")),
  collapse = "\n"
)

# www/app.js carries all the browser-side behaviour (nav highlighting, the
# toast, the chat panel). A missing file here is silent - the page renders but
# nothing responds - so say something rather than leave it to be discovered.
if (!file.exists("www/app.js")) {
  warning("www/app.js is missing. Navigation, toasts and the FINN chat panel ",
          "will not work. Check that it was deployed.", call. = FALSE)
}


# =============================================================================
# UI - what the page looks like
# =============================================================================
ui <- fluidPage(

  # Bootstrap's own semantic colours.  These are the dark "ink" steps of the
  # pastel palette, not the pastels themselves: anything Bootstrap paints with
  # `primary` and then writes white text on has to stay dark enough to carry it.
  #
  # There is deliberately no base_font = font_google("Inter") here.  That call
  # fetches the font from Google's servers while the page is being built, which
  # hangs or fails outright on a network that blocks them.  custom.css already
  # falls back to "Inter, system-ui, sans-serif", so nothing is lost.
  theme = bs_theme(
    version = 5,
    primary = "#0A4A42",
    success = "#166534",
    info    = "#0B5E74"
  ),

  tags$head(
    tags$link(rel = "icon", type = "image/png", href = "favicon.png"),
    tags$style(HTML(custom_css)),
    tags$script(src = "app.js")      # the file www/app.js
  ),

  div(id = "finn-toast", class = "finn-toast"),

  div(
    class = "app-shell",

    # ---- Sidebar ------------------------------------------------------------
    div(
      class = "sidebar",
      div(
        class = "brand-box",
        div(class = "brand-icon", finn_logo("brand-logo")),
        div(
          div(class = "brand-title",    "FINN-TUNER"),
          div(class = "brand-subtitle", "Query Optimizer")
        )
      ),
      div(class = "sidebar-section-title", "Navigation"),

      actionLink("nav_dashboard",
                 tagList(span(class = "nav-icon", "\U0001F4E1"), span("Live Impact")),
                 class = "sidebar-link"),
      actionLink("nav_query_details",
                 tagList(span(class = "nav-icon", "\U0001F9FE"), span("Query Details")),
                 class = "sidebar-link"),
      actionLink("nav_sustainability",
                 tagList(span(class = "nav-icon", "\U0001F331"), span("Sustainability")),
                 class = "sidebar-link"),
      actionLink("nav_query_optimizer",
                 tagList(span(class = "nav-icon", "\U0001F527"), span("Query Optimizer")),
                 class = "sidebar-link"),
      actionLink("nav_methodology",
                 tagList(span(class = "nav-icon", "\U0001F4D8"), span("Methodology")),
                 class = "sidebar-link"),

      div(class = "sidebar-spacer")
    ),

    # ---- Main area ----------------------------------------------------------
    div(
      class = "main-area",
      div(
        class = "topbar",
        div(uiOutput("page_title")),
        div(
          class = "topbar-right",
          actionButton("open_docs", label = "i", class = "docs-btn",
                       title = "Documentation: where the numbers come from"),
          uiOutput("theme_switch")
        )
      ),
      uiOutput("main_content")
    )
  ),

  finn_widget()
)


# =============================================================================
# SERVER - what happens when you click things
# =============================================================================
server <- function(input, output, session) {

  # ---------------------------------------------------------------------------
  # 1. THINGS THAT CHANGE WHILE THE APP IS OPEN
  # ---------------------------------------------------------------------------
  current_page <- reactiveVal("dashboard")
  theme_name   <- reactiveVal("green")    # matches the CSS default


  # ---------------------------------------------------------------------------
  # 3. NAVIGATION
  # ---------------------------------------------------------------------------
  # Switch to a page, highlight its sidebar link, and show a toast.
  nav_to <- function(page, nav_id, label) {
    current_page(page)
    session$sendCustomMessage("activateNav", nav_id)
    session$sendCustomMessage("showToast",   paste0("\U0001F4C4 ", label))
    session$sendCustomMessage("animateKPIs", TRUE)
  }

  observeEvent(input$nav_dashboard,
               nav_to("dashboard", "nav_dashboard", "Live Impact"))
  observeEvent(input$nav_query_details,
               nav_to("query_details", "nav_query_details", "Query Details"))
  observeEvent(input$nav_sustainability,
               nav_to("sustainability", "nav_sustainability", "Sustainability"))
  observeEvent(input$nav_query_optimizer,
               nav_to("query_optimizer", "nav_query_optimizer", "Query Optimizer"))
  observeEvent(input$nav_methodology,
               nav_to("methodology", "nav_methodology", "Methodology"))
  # The "i" button in the topbar. It has no sidebar link, so "nav_docs" matches
  # nothing and every sidebar link is simply un-highlighted.
  observeEvent(input$open_docs,
               nav_to("documentation", "nav_docs", "Documentation"))

  # Highlight "Live Impact" once, when the app first appears.
  session$onFlushed(function() {
    session$sendCustomMessage("activateNav", "nav_dashboard")
    session$sendCustomMessage("animateKPIs", TRUE)
  }, once = TRUE)


  # ---------------------------------------------------------------------------
  # 4. THEME SWITCHER
  # ---------------------------------------------------------------------------
  # One circle in the topbar.  It wears the current theme's colour and moves to
  # the next theme when clicked.
  output$theme_switch <- renderUI({
    now  <- THEME_CHOICES[[theme_index(theme_name())]]
    next_theme <- THEME_CHOICES[[theme_next(theme_name())]]

    actionButton(
      "theme_cycle", label = "",
      class = paste("theme-cycle", now$cls),
      title = paste0(now$label, " — click for ", next_theme$label)
    )
  })

  observeEvent(input$theme_cycle, {
    key <- THEME_KEYS[theme_next(theme_name())]
    theme_name(key)
    session$sendCustomMessage("setTheme", key)
  }, ignoreInit = TRUE)


  # ---------------------------------------------------------------------------
  # 5. WHICH PAGE TO SHOW
  # ---------------------------------------------------------------------------
  output$page_title <- renderUI({
    title <- switch(
      current_page(),
      dashboard       = "Live Impact",
      query_details   = "Query Details",
      sustainability  = "Sustainability Impact",
      query_optimizer = "Query Optimizer",
      methodology     = "Methodology",
      documentation   = "Documentation",
      "Live Impact"
    )
    div(class = "page-title", title)
  })

  output$main_content <- renderUI({
    switch(
      current_page(),
      dashboard       = live_impact_page(),
      query_details   = query_details_page(),
      sustainability  = sustainability_page(),
      query_optimizer = query_optimizer_page(),
      methodology     = methodology_page(),
      documentation   = documentation_page(),
      live_impact_page()
    )
  })


  # ---------------------------------------------------------------------------
  # 6. THE OTHER PAGES
  # ---------------------------------------------------------------------------
  # Each page file defines its own server function.  They all share this one
  # input/output namespace, which is why their output ids are prefixed (p2_,
  # p3_, qo_ and so on).
  #
  # df_study_runs and df_query_detail are the UNSCALED per-run figures - the
  # Query Details page compares one run against another, so it must not use the
  # scaled-up dashboard numbers.
  query_details_server(input, output, session, df_study_runs, df_query_detail)

  # df_query_summary is one row per query, added up over every study in the run.
  sustainability_server(input, output, session, df_query_summary)

  # The fifth argument is what was missing before: without it FINN never saw
  # the before/after SQL pairs and could not answer questions about them.
  finn_server(input, output, session, df_query_summary, df_query_defs)

  query_optimizer_server(input, output, session, df_query_summary)

  live_impact_server(input, output, session)
}

shinyApp(ui, server)
