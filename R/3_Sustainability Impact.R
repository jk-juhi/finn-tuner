# =============================================================================
# 3_Sustainability Impact.R - the Sustainability page
# =============================================================================
#
# What this page shows:
#   The CO2, cost and time effect of the rewrite, one row per query.
#
# What it reads:
#   Nothing.  app.R hands it df_query_summary, which R/1_data.R prepared.
#
# A NOTE ON NEGATIVE NUMBERS
#   Not every rewritten query came out faster.  Where one got worse, the bar
#   goes to the LEFT of zero and turns red.  Nothing is filtered out and no
#   axis is clipped - if a result is bad, the chart says so.
# =============================================================================


# -----------------------------------------------------------------------------
# THE PAGE LAYOUT
# -----------------------------------------------------------------------------
sustainability_page <- function() {
  div(
    class = "dashboard-content",

    # ---- The three cards along the top ----
    div(
      class = "kpi-grid three-col",
      sust_kpi("\U0001F30D", "metric-card-aqua",  "Net CO2 avoided",
               "p3_co2_total",   "kg CO2e, every query added together"),
      sust_kpi("\U0001F4C9", "metric-card-green", "Overall CO2 reduction",
               "p3_co2_avg_pct", "Total avoided \U00F7 total before"),
      sust_kpi("\U0001F3C6", "metric-card-blue sust-best",  "Best query",
               "p3_co2_best",    "Largest single-query reduction")
    ),

    # ---- A card that only appears when something got worse ----
    uiOutput("p3_regression_note"),

    # ---- The four charts: two rows of two cards, all the same size ----
    div(
      class = "equal-grid",
      div(
        class = "panel-card",
        div(class = "panel-header", "Before vs after CO2 (kg CO2e)"),
        plotOutput("p3_co2_grouped", height = "380px")
      ),
      div(
        class = "panel-card",
        div(class = "panel-header", "CO2 reduction % per query"),
        plotOutput("p3_co2_pct_bar", height = "380px")
      ),
      div(
        class = "panel-card",
        div(class = "panel-header", "Cost change per query (CHF)"),
        plotOutput("p3_cost_bar", height = "380px")
      ),
      div(
        class = "panel-card",
        div(class = "panel-header", "Time change per query"),
        plotOutput("p3_time_bar", height = "380px")
      )
    ),

    # ---- The real-world comparisons, one full-width card at the bottom ----
    div(
      class = "panel-card sust-note-card",
      div(class = "panel-header", "What does this equal?"),
      div(
        class = "equal-grid",
        div(
          class = "equiv-block",
          div(class = "equiv-title", "\U0001F30D Real-world equivalences"),
          uiOutput("p3_equivalences")
        ),
        div(
          p("CO2 estimates use the approved factor:"),
          p(strong("0.4665 kgCO2e / Snowflake credit"),
            " (1.5 kWh/credit \U00D7 0.311 kgCO2e/kWh, AWS eu-central-1)"),
          div(class = "green-pill", "Directional estimate")
        )
      )
    )
  )
}


# One of the three cards at the top of the page.
sust_kpi <- function(icon, color_class, label, output_id, subtext) {
  div(
    class = paste("metric-card", color_class),
    div(class = "metric-card-icon", icon),
    div(
      class = "metric-card-body",
      div(class = "metric-label",   label),
      div(class = "metric-value",   textOutput(output_id, inline = TRUE)),
      div(class = "metric-subtext", subtext)
    )
  )
}


# -----------------------------------------------------------------------------
# THE SERVER
# -----------------------------------------------------------------------------
sustainability_server <- function(input, output, session, df) {

  # drop_total_rows() is in R/0_utils.R.  It also copes with a missing value in
  # the column, which a plain  df[df$Query_Name != "TOTAL", ]  does not.
  data <- drop_total_rows(df, "Query_Name")

  # Query names are stored with underscores; people read them better with spaces.
  pretty_name <- function(x) gsub("_", " ", x)


  # ---------------------------------------------------------------------------
  # THE SHARED BAR CHART
  # ---------------------------------------------------------------------------
  # Five charts on this page are the same picture with different numbers, so
  # they are all drawn by this one function instead of five copies of it.
  #
  #   value_column  the column to plot
  #   axis_title    what to write under the axis
  #   make_label    turns one value into the text printed at the end of its bar
  #   scale_by      divide every value by this first (e.g. ms -> seconds)
  #
  # Bars are coloured by direction: green when the rewrite helped, red when it
  # made things worse.  The axis always includes zero and is never clipped.
  query_bar_chart <- function(value_column, axis_title, make_label, scale_by = 1) {

    if (is.null(data) || nrow(data) == 0) {
      return(NULL)
    }

    values <- as.numeric(data[[value_column]]) / scale_by

    plot_data <- data.frame(
      query_name = pretty_name(as.character(data$Query_Name)),
      value      = values,
      label      = make_label(as.numeric(data[[value_column]])),
      direction  = ifelse(is.na(values), "same",
                          ifelse(values < 0, "slower", "faster")),
      stringsAsFactors = FALSE
    )

    plot_data <- plot_data[!is.na(plot_data$value), , drop = FALSE]
    if (nrow(plot_data) == 0) {
      return(NULL)
    }

    # Worst at the bottom, best at the top.
    plot_data <- plot_data[order(plot_data$value), , drop = FALSE]
    plot_data$query_name <- factor(plot_data$query_name,
                                   levels = plot_data$query_name)

    # Leave room at both ends for the text labels.
    furthest <- max(abs(plot_data$value), na.rm = TRUE)
    padding  <- if (is.finite(furthest) && furthest > 0) furthest * 0.3 else 1

    # A label on a negative bar has to sit on the other side of it.
    plot_data$label_nudge <- ifelse(plot_data$value < 0, 1.08, -0.08)

    ggplot(plot_data, aes(x = query_name, y = value, fill = direction)) +
      geom_col(width = 0.65, alpha = 0.95, show.legend = FALSE) +
      geom_hline(yintercept = 0, colour = chart_colours()$ink, linewidth = 0.4) +
      geom_text(aes(label = label, hjust = label_nudge),
                size = 3, fontface = "bold", colour = chart_colours()$ink) +
      coord_flip(clip = "off") +
      scale_y_continuous(limits = c(min(0, min(plot_data$value)) - padding,
                                    max(0, max(plot_data$value)) + padding)) +
      scale_fill_manual(values = c(faster = COLOR_FASTER,
                                   slower = COLOR_SLOWER,
                                   same   = PAL$muted)) +
      labs(x = NULL, y = axis_title) +
      bar_theme()
  }


  # The look that every chart on this page shares.
  # The colours come from chart_colours() (R/0_utils.R), so the charts turn
  # dark blue with the rest of the page.  The background is the card colour,
  # because the picture is drawn on a card.
  bar_theme <- function() {
    colours <- chart_colours()

    theme_minimal(base_size = 11) +
      theme(
        panel.grid.major.y = element_blank(),
        panel.grid.major.x = element_line(colour = colours$grid, linewidth = 0.3),
        panel.grid.minor   = element_blank(),
        plot.background    = element_rect(fill = colours$card, colour = NA),
        panel.background   = element_rect(fill = colours$card, colour = NA),
        axis.text          = element_text(colour = colours$ink, face = "bold", size = 8.5),
        axis.title         = element_text(colour = colours$muted, size = 9),
        legend.text        = element_text(colour = colours$muted, size = 8),
        legend.title       = element_text(colour = colours$muted, face = "bold", size = 8),
        legend.position    = "right"
      )
  }


  # ---------------------------------------------------------------------------
  # THE THREE CARDS AT THE TOP
  # ---------------------------------------------------------------------------
  output$p3_co2_total <- renderText({
    total <- sum(data$Saved_CO2_kg, na.rm = TRUE)
    paste0(round(total, 6), " kg")
  })

  # This is the WEIGHTED figure - total avoided divided by total before - not
  # the average of the per-query percentages.  A plain average would let a tiny
  # query count for as much as a huge one, and would disagree with the number
  # on the main dashboard.
  output$p3_co2_avg_pct <- renderText({
    fmt_pct(weighted_pct(data$Saved_CO2_kg, data$Before_CO2_kg), digits = 2)
  })

  output$p3_co2_best <- renderText({
    if (nrow(data) == 0 || all(is.na(data$Saved_CO2_kg))) {
      return("—")
    }
    best_row <- data[which.max(data$Saved_CO2_kg), ]
    pretty_name(best_row$Query_Name)
  })


  # ---------------------------------------------------------------------------
  # A PLAIN WARNING WHEN SOMETHING GOT WORSE
  # ---------------------------------------------------------------------------
  # Rather than let the reader work it out from the charts, say it outright.
  output$p3_regression_note <- renderUI({

    if (nrow(data) == 0) {
      return(NULL)
    }

    worse <- data[!is.na(data$Saved_Time_ms) & data$Saved_Time_ms < 0, , drop = FALSE]
    if (nrow(worse) == 0) {
      return(NULL)
    }

    worse <- worse[order(worse$Saved_Time_ms), , drop = FALSE]

    div(
      class = "panel-card",
      div(class = "panel-header",
          paste0(nrow(worse), " of ", nrow(data),
                 " queries got SLOWER after the rewrite")),
      div(class = "panel-subhead",
          paste0("Worst first: ",
                 paste(paste0(pretty_name(worse$Query_Name),
                              " (", round(worse$Saved_Time_Pct, 1), "%)"),
                       collapse = ", ")))
    )
  })


  # ---------------------------------------------------------------------------
  # THE CHARTS
  # ---------------------------------------------------------------------------
  output$p3_co2_pct_bar <- renderPlot({
    query_bar_chart(
      value_column = "Saved_CO2_Pct",
      axis_title   = "CO2 reduction %",
      make_label   = function(v) paste0(round(v, 1), "%")
    )
  })

  output$p3_cost_bar <- renderPlot({
    query_bar_chart(
      value_column = "Saved_Cost_CHF",
      axis_title   = "Cost saved (CHF) \U2014 negative means it costs more",
      make_label   = function(v) paste0("CHF ", round(v, 4))
    )
  })

  output$p3_time_bar <- renderPlot({
    query_bar_chart(
      value_column = "Saved_Time_ms",
      axis_title   = "Time saved (seconds) \U2014 negative means it got slower",
      make_label   = function(v) fmt_ms(v),
      scale_by     = 1000
    )
  })


  # Before and after side by side.  This one keeps its own shape because it
  # draws two bars per query rather than one.
  output$p3_co2_grouped <- renderPlot({

    if (is.null(data) || nrow(data) == 0) {
      return(NULL)
    }

    # Stack the two columns into one so ggplot can group them.
    paired <- data %>%
      select(Query_Name, Before_CO2_kg, After_CO2_kg) %>%
      tidyr::pivot_longer(
        c(Before_CO2_kg, After_CO2_kg),
        names_to  = "Phase",
        values_to = "CO2_kg"
      ) %>%
      mutate(
        Phase = ifelse(Phase == "Before_CO2_kg", "Before", "After"),
        Phase = factor(Phase, levels = c("Before", "After")),
        QName = pretty_name(Query_Name)
      )

    ggplot(paired, aes(x = reorder(QName, CO2_kg), y = CO2_kg, fill = Phase)) +
      geom_col(position = "dodge", width = 0.6, alpha = 0.95) +
      coord_flip() +
      scale_fill_manual(values = c("Before" = PAL$muted, "After" = COLOR_FASTER)) +
      labs(x = NULL, y = "CO2 (kg CO2e)", fill = NULL) +
      bar_theme()
  })


  # ---------------------------------------------------------------------------
  # REAL-WORLD COMPARISONS
  # ---------------------------------------------------------------------------
  output$p3_equivalences <- renderUI({

    total_kg <- sum(data$Saved_CO2_kg, na.rm = TRUE)

    # Each divisor is "how many kg of CO2 one of these is worth".
    km_driven       <- round(total_kg / 0.21,  1)
    trees_for_a_year <- round(total_kg / 21.77, 3)
    short_flights   <- round(total_kg / 255,   4)

    one_line <- function(icon, text) {
      div(class = "equiv-item",
          span(class = "equiv-icon", icon),
          span(class = "equiv-text", text))
    }

    tagList(
      one_line("\U0001F697", paste0(km_driven, " km driven by an average car")),
      one_line("\U0001F333", paste0(trees_for_a_year,
                                    " trees' worth of CO2 absorbed in a year")),
      one_line("\U2708\UFE0F", paste0(short_flights, " short-haul flights avoided"))
    )
  })
}
