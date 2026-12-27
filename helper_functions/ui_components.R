# Building blocks shared by the pages of the interface

# A white panel with a heading, an optional explanation and optional actions
panel <- function(title, ..., description = NULL, actions = NULL) {
  div(
    class = "panel",
    div(
      class = "panel-head",
      div(
        h2(title),
        if (!is.null(description)) p(description)
      ),
      actions
    ),
    ...
  )
}

page_head <- function(title, description, actions = NULL) {
  div(
    class = "page-head",
    div(h1(title), p(description)),
    actions
  )
}

empty_state <- function(title, text, ...) {
  div(class = "empty-state", h2(title), p(text), ...)
}

kpi <- function(label, value, unit = NULL, note = NULL) {
  div(
    class = "kpi",
    div(class = "kpi-label", label),
    div(class = "kpi-value", value, if (!is.null(unit)) tags$small(unit)),
    if (!is.null(note)) div(class = "kpi-note", note)
  )
}

nav_step <- function(number, label) {
  tagList(span(class = "nav-step", number), label)
}

# One entry of the strip that shows what has been set up so far
setup_item <- function(label, value, state = c("done", "todo", "stale")) {
  state <- match.arg(state)
  icon_name <- switch(state,
                      done = "circle-check",
                      todo = "circle",
                      stale = "triangle-exclamation")
  div(
    class = paste0("setup-item is-", state),
    icon(icon_name),
    span(class = "setup-label", label),
    span(class = "setup-value", value)
  )
}

# Percentage with a bar, for the summary table
pct_bar <- function(value, color) {
  div(
    class = "pct",
    tags$b(sprintf("%.1f%%", value)),
    div(
      class = "pct-track", `aria-hidden` = "true",
      div(class = "pct-fill", style = sprintf("width: %.2f%%; background: %s;", value, color))
    )
  )
}

loading <- function(output) {
  withSpinner(output, type = 8, color = "#1757ac", size = 0.6)
}

strategy_labels <- c(
  "Allometric_FFM" = "Allometric, fat-free mass",
  "Allometric_WB" = "Allometric, standard weight bands",
  "Conventional" = "Conventional, mg/kg",
  "costum_allometric_WB" = "Customised weight bands",
  "Custom_schedule" = "Flexible day-by-day schedule"
)

mode_labels <- c(
  "regular" = "Regular comparison",
  "treatment_shortening" = "Treatment shortening"
)

# "Missed doses from pill burden, 30 mg tablets"
describe_adherence <- function(regimen) {
  tablets <- if (isTRUE(regimen$custom_dose_strength > 0)) {
    paste(regimen$custom_dose_strength, "mg tablets")
  } else {
    "50 mg and 10 mg tablets"
  }
  paste0("Missed doses from pill burden, ", tablets)
}

# "28 doses every 24 h (28 days)"
describe_schedule <- function(frequency, interval) {
  paste0(frequency, if (frequency == 1) " dose" else " doses", " every ", interval, " h (",
         round(frequency * interval / 24, 1), " days)")
}
