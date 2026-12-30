# ══════════════════════════════════════════════════════════════════════════════
# R/4_Methodology.R - Methodology page (static content, no server needed)
#
# One page that explains how the COST and the CO2 are worked out, for someone
# who has never seen the code. It reads like a short story:
#
#   1. a headline
#   2. the journey from "a query ran" to "CHF and kg CO2"   (the step flow)
#   3. the two formulas, each with the numbers it uses       (Cost card, CO2 card)
#   4. one worked example, with the real arithmetic
#   5. how "saved" is worked out
#   6. one honest caveat
#
# The three numbers (credits per hour, CHF per credit, kg CO2 per credit) are
# NOT typed in here. They come from R/0_utils.R, so this page can never show a
# different rate from the one the dashboard really uses.
#
# The look is in www/methodology.css. Every class here starts with "mt-".
# ══════════════════════════════════════════════════════════════════════════════


# ── Small helpers ─────────────────────────────────────────────────────────────

# Turn a number into text for the page: 90000 -> "90,000", 0.04665 -> "0.04665".
# scientific = FALSE stops R from writing small numbers as 4.665e-02.
mt_num <- function(x) {
  format(round(x, 6), scientific = FALSE, trim = TRUE, big.mark = ",")
}

# Milliseconds -> Snowflake credits.   ms / 3,600,000 gives hours, and a
# warehouse uses a fixed number of credits per hour.
mt_credits <- function(ms) {
  ms / 3600000 * DEFAULT_CREDITS_PER_HOUR
}

# One box of a formula, e.g. "Credits per hour".
mt_term <- function(text, is_result = FALSE) {
  if (is_result) {
    span(class = "mt-term mt-term-result", text)
  } else {
    span(class = "mt-term", text)
  }
}

# The sign between two boxes of a formula, e.g. "x" or "=".
mt_op <- function(symbol) {
  span(class = "mt-op", symbol)
}

# A small labelled number: label on top, big value, a short hint underneath.
mt_chip <- function(label, value, hint) {
  div(class = "mt-chip",
      span(class = "mt-chip-label", label),
      strong(class = "mt-chip-value", value),
      span(class = "mt-chip-hint", hint))
}

# One box in the step flow.
mt_step <- function(icon, title, text) {
  div(class = "mt-step",
      span(class = "mt-step-icon", icon),
      strong(class = "mt-step-title", title),
      span(class = "mt-step-text", text))
}

# The arrow between two boxes, with what happens on the way ("divide by ...").
mt_arrow <- function(what_happens) {
  div(class = "mt-arrow",
      span(class = "mt-arrow-what", what_happens),
      span(class = "mt-arrow-glyph", "\u2192"))
}

# One line of the worked example: a label, the sum, and the answer.
mt_example_row <- function(label, sum_text, answer_text) {
  div(class = "mt-example-row",
      span(class = "mt-example-label", label),
      span(class = "mt-example-sum",   sum_text),
      strong(class = "mt-example-answer", answer_text))
}


# ── The page ──────────────────────────────────────────────────────────────────

methodology_page <- function() {

  # The three rates, as text. They are read from R/0_utils.R.
  credits_per_hour <- mt_num(DEFAULT_CREDITS_PER_HOUR)
  chf_per_credit   <- mt_num(DEFAULT_COST_PER_CREDIT)
  co2_per_credit   <- mt_num(DEFAULT_CO2_FACTOR)

  # The worked example: one load that took 90 seconds.
  example_ms      <- 90 * 1000
  example_hours   <- example_ms / 3600000
  example_credits <- mt_credits(example_ms)
  example_chf     <- example_credits * DEFAULT_COST_PER_CREDIT
  example_kg      <- example_credits * DEFAULT_CO2_FACTOR

  # The "saved" example: the same load now takes 60 seconds instead of 90.
  saved_ms      <- 30 * 1000
  saved_credits <- mt_credits(saved_ms)
  saved_chf     <- saved_credits * DEFAULT_COST_PER_CREDIT
  saved_kg      <- saved_credits * DEFAULT_CO2_FACTOR

  # Where the CO2 rate comes from. It is only shown while the numbers still
  # multiply out to the rate in R/0_utils.R, so the page can never contradict it.
  co2_hint <- "kg of CO2 for every credit used"
  if (abs(1.5 * 0.311 - DEFAULT_CO2_FACTOR) < 1e-9) {
    co2_hint <- "1.5 kWh per credit \u00d7 0.311 kg CO2 per kWh (German power grid)"
  }

  div(
    class = "dashboard-content",
    div(
      class = "mt-wrap",

      # ── 1. Headline ─────────────────────────────────────────────────────────
      div(
        class = "mt-hero",
        div(class = "mt-eyebrow", "How we calculate it"),
        h3("From a query run to CHF and CO2"),
        p("Every cost and CO2 figure in FINN-Tuner starts from one thing: how long
           a query ran. The time becomes warehouse credits, and the credits become
           money and carbon."),
        p(paste0("The rate above (", credits_per_hour, " credits per hour) is the one Live Impact
                  uses. The benchmark pages were run on an X-Large warehouse for now, because the
                  smaller one took days, so they use ", mt_num(BENCHMARK_CREDITS_PER_HOUR),
                 " credits per hour. Cost and CO2 scale with that rate, so the percentage saved
                  is the same as the percentage of time saved."))
      ),

      # ── 2. The journey, left to right ───────────────────────────────────────
      div(
        class = "mt-flow",
        mt_step("\u23f1\ufe0f", "Query runs", "The benchmark times it in milliseconds"),
        mt_arrow("\u00f7 3,600,000"),
        mt_step("\U0001F552", "Hours", "Milliseconds turned into hours"),
        mt_arrow(paste0("\u00d7 ", credits_per_hour, " per hour")),
        mt_step("\u2744\ufe0f", "Credits", "How much Snowflake warehouse time was used"),
        mt_arrow("\u00d7 a rate"),
        div(
          class = "mt-outcomes",
          div(class = "mt-outcome",
              span(class = "mt-outcome-icon", "\U0001F4B0"),
              div(strong("Cost (CHF)"),
                  span(paste0("credits \u00d7 ", chf_per_credit)))),
          div(class = "mt-outcome",
              span(class = "mt-outcome-icon", "\U0001F331"),
              div(strong("CO2 (kg)"),
                  span(paste0("credits \u00d7 ", co2_per_credit))))
        )
      ),

      # ── 3. The two formulas ─────────────────────────────────────────────────
      div(
        class = "mt-two-col",

        # Cost
        div(
          class = "mt-card",
          div(class = "mt-card-head",
              span(class = "mt-card-icon", "\U0001F4B0"),
              h4("Cost")),
          div(class = "mt-formula",
              mt_term("Time in hours"), mt_op("\u00d7"),
              mt_term("Credits per hour"), mt_op("\u00d7"),
              mt_term("CHF per credit"), mt_op("="),
              mt_term("Cost (CHF)", is_result = TRUE)),
          div(class = "mt-formula-sub",
              "Time in hours = milliseconds \u00f7 3,600,000"),
          div(class = "mt-chips",
              mt_chip("Credits per hour", credits_per_hour,
                      "set by the size of the warehouse"),
              mt_chip("CHF per credit", chf_per_credit,
                      "what Snowflake charges for one credit"))
        ),

        # CO2
        div(
          class = "mt-card",
          div(class = "mt-card-head",
              span(class = "mt-card-icon", "\U0001F331"),
              h4("CO2")),
          div(class = "mt-formula",
              mt_term("Time in hours"), mt_op("\u00d7"),
              mt_term("Credits per hour"), mt_op("\u00d7"),
              mt_term("kg CO2 per credit"), mt_op("="),
              mt_term("CO2 (kg)", is_result = TRUE)),
          div(class = "mt-formula-sub",
              "Time in hours = milliseconds \u00f7 3,600,000"),
          div(class = "mt-chips",
              mt_chip("Credits per hour", credits_per_hour,
                      "set by the size of the warehouse"),
              mt_chip("kg CO2 per credit", co2_per_credit, co2_hint))
        )
      ),

      # ── 4. One worked example ───────────────────────────────────────────────
      div(
        class = "mt-card mt-example",
        div(class = "mt-card-head",
            span(class = "mt-card-icon", "\U0001F9EE"),
            h4("Worked example: one load that took 90 seconds")),
        mt_example_row("Hours",
                       paste0(mt_num(example_ms), " ms \u00f7 3,600,000"),
                       paste0("= ", mt_num(example_hours), " hours")),
        mt_example_row("Credits",
                       paste0(mt_num(example_hours), " hours \u00d7 ", credits_per_hour,
                              " credits per hour"),
                       paste0("= ", mt_num(example_credits), " credits")),
        mt_example_row("Cost",
                       paste0(mt_num(example_credits), " credits \u00d7 ", chf_per_credit,
                              " CHF per credit"),
                       paste0("= CHF ", mt_num(example_chf))),
        mt_example_row("CO2",
                       paste0(mt_num(example_credits), " credits \u00d7 ", co2_per_credit,
                              " kg CO2 per credit"),
                       paste0("= ", mt_num(example_kg), " kg CO2"))
      ),

      # ── 5. How "saved" is worked out ────────────────────────────────────────
      div(
        class = "mt-saved",
        div(class = "mt-saved-formula",
            mt_term("Saved"), mt_op("="),
            mt_term("Before"), mt_op("\u2212"), mt_term("After")),
        div(class = "mt-saved-text",
            paste0("If that 90-second load now takes 60 seconds, 30 seconds are saved: CHF ",
                   mt_num(saved_chf), " and ", mt_num(saved_kg),
                   " kg CO2. A negative number means the query got slower."))
      ),

      # ── 6. The one caveat ───────────────────────────────────────────────────
      div(
        class = "mt-caveat",
        "Cost and CO2 are estimates: each second of load time is counted as a
         second of warehouse time."
      )
    )
  )
}
