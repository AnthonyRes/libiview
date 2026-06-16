# ══════════════════════════════════════════════════════════════════════════════
# mod_filter.R
# Global filter bar — persistent across all tabs.
#
# Interface
# ─────────
#   mod_filter_ui(id, app_data = NULL)
#     Returns a compact div suitable for page_navbar(header = ...).
#     Controls are shown only when the underlying column exists, so the bar
#     adapts to whatever data is loaded.
#
#   mod_filter_server(id, app_data)   ← app_data is a plain list here
#     Returns a REACTIVE that yields a filtered version of the app_data list.
#     All downstream modules should accept this reactive as their app_data arg.
#
# Filters applied (each only when its column is present)
# ──────────────────────────────────────────────────────
#   • Age range (slider)            — requires survey$age_years
#   • Sex (checkboxes)              — requires survey$sex
#   • Completed surveys only        — requires survey$completer
#
# To add a new filter dimension:
#   1. Add a UI control below (guarded by has_col() if data-dependent)
#   2. Add the corresponding filter() line in the reactive in the server
# ══════════════════════════════════════════════════════════════════════════════

mod_filter_ui <- function(id, app_data = NULL) {
  ns     <- NS(id)
  survey <- app_data$survey
  items  <- list()

  # Age range
  if (has_col(survey, "age_years")) {
    items <- c(items, list(div(
      class = "filter-item",
      tags$span("Age", class = "filter-label"),
      sliderInput(
        ns("age_range"), label = NULL,
        min = 0, max = 100, value = c(0, 100),
        step = 1, sep = "", width = "180px"
      )
    )))
  }

  # Sex (choices derived from the data)
  if (has_col(survey, "sex")) {
    sex_choices <- sort(unique(stats::na.omit(survey$sex)))
    if (length(sex_choices) == 0) sex_choices <- c("Male", "Female")
    items <- c(items, list(div(
      class = "filter-item",
      tags$span("Sex", class = "filter-label"),
      checkboxGroupInput(
        ns("sex"), label = NULL,
        choices = sex_choices, selected = sex_choices, inline = TRUE
      )
    )))
  }

  # Completed surveys only
  if (has_col(survey, "completer")) {
    items <- c(items, list(div(
      class = "filter-item",
      checkboxInput(
        ns("complete_only"),
        label = tagList(tags$span("Completed surveys only", class = "filter-label")),
        value = FALSE
      )
    )))
  }

  # N-of-N badge + reset (always present)
  items <- c(items, list(
    div(class = "filter-item filter-summary", uiOutput(ns("summary"))),
    div(class = "filter-item", actionButton(
      ns("reset"), "Reset filters",
      class = "btn-sm btn-outline-secondary",
      icon  = icon("rotate-left")
    ))
  ))

  div(
    class = "filter-bar",
    div(class = "filter-bar-inner", do.call(tagList, items))
  )
}


mod_filter_server <- function(id, app_data) {
  moduleServer(id, function(input, output, session) {
    survey        <- app_data$survey
    has_scored    <- !is.null(app_data$scored)
    has_age       <- has_col(survey, "age_years")
    has_sex       <- has_col(survey, "sex")
    has_completer <- has_col(survey, "completer")

    total_n        <- nrow(survey)
    total_scored_n <- if (has_scored) n_distinct(app_data$scored$subject_id) else 0L

    # Set slider bounds to match actual data
    if (has_age) {
      age_range <- range(survey$age_years, na.rm = TRUE)
      updateSliderInput(
        session, "age_range",
        min   = floor(age_range[1]),
        max   = ceiling(age_range[2]),
        value = c(floor(age_range[1]), ceiling(age_range[2]))
      )
    }

    # IDs of participants who completed all surveys (never changes)
    completed_ids <- if (has_completer) completed_subject_ids(survey) else character(0)

    # Reset button restores defaults
    observeEvent(input$reset, {
      if (has_age) {
        ar <- range(survey$age_years, na.rm = TRUE)
        updateSliderInput(session, "age_range",
          value = c(floor(ar[1]), ceiling(ar[2])))
      }
      if (has_sex) {
        sx <- sort(unique(stats::na.omit(survey$sex)))
        updateCheckboxGroupInput(session, "sex", selected = sx)
      }
      if (has_completer) updateCheckboxInput(session, "complete_only", value = FALSE)
    })

    # ── Core reactive: filtered app_data ──────────────────────────────────────
    filtered <- reactive({
      survey_f <- survey

      if (has_age) {
        # Wait until the slider has been initialised by updateSliderInput
        req(input$age_range)
        survey_f <- survey_f |>
          filter(between(age_years, input$age_range[1], input$age_range[2]))
      }

      if (has_sex) {
        sex_sel <- if (length(input$sex) == 0)
          sort(unique(stats::na.omit(survey$sex))) else input$sex
        survey_f <- survey_f |> filter(is.na(sex) | sex %in% sex_sel)
      }

      if (has_completer && isTRUE(input$complete_only)) {
        survey_f <- survey_f |> filter(subject_id %in% completed_ids)
      }

      scored_f <- if (has_scored)
        app_data$scored |> filter(subject_id %in% survey_f$subject_id) else NULL

      cnb_f <- if (!is.null(app_data$cnb))
        app_data$cnb |> filter(subject_id %in% survey_f$subject_id) else NULL

      list(
        survey = survey_f,
        scored = scored_f,
        cnb    = cnb_f,
        config = app_data$config   # config is never filtered
      )
    })

    # ── Summary badge ─────────────────────────────────────────────────────────
    output$summary <- renderUI({
      n         <- nrow(filtered()$survey)
      is_filt   <- n < total_n
      badge_cls <- paste("filter-n-badge", if (is_filt) "is-filtered" else "")

      div(
        class = badge_cls,
        if (is_filt) span(class = "badge-dot"),
        div(
          class = "badge-lines",
          div(strong(n), "of", total_n, "participants"),
          if (has_scored && total_scored_n < total_n)
            div(
              class = "scored-sub",
              icon("flask", style = "font-size:0.65rem"),
              n_distinct(filtered()$scored$subject_id), "with scale data"
            )
        )
      )
    })

    # Return the reactive so app_server can pass it to modules
    filtered
  })
}
