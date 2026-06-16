# ══════════════════════════════════════════════════════════════════════════════
# mod_about.R  — static info card with live sample-size statistics.
# ══════════════════════════════════════════════════════════════════════════════

mod_about_ui <- function(id) {
  ns <- NS(id)
  nav_panel(
    title = "About",
    icon  = icon("info-circle"),
    card(card_body(
      h4(textOutput(ns("study_title"), inline = TRUE)),
      p("Interactive research-cohort data explorer, powered by LibiView."),
      hr(),
      h5("Current sample"),
      uiOutput(ns("stats")),
      hr(),
      h5("Tips"),
      tags$ul(
        tags$li("Use the filter bar at the top to restrict the sample globally across all tabs."),
        tags$li("Use 'Stratify by' on any tab to split by a demographic or SES variable."),
        tags$li("Age is automatically binned into groups when used as a stratification variable."),
        tags$li("PRIME-SR tab shows binary flag proportions with exact binomial CIs."),
        tags$li("Group Comparisons auto-selects Mann-Whitney (2 groups) or Kruskal-Wallis + Dunn (3+).")
      ),
      hr(),
      h5("Adding a new module (4 steps)"),
      tags$ol(
        tags$li(tags$code("R/mod_new_tab.R"),
          " — define ", tags$code("mod_new_tab_ui(id)"),
          " and ", tags$code("mod_new_tab_server(id, app_data)")),
        tags$li("Register its data needs in ", tags$code("MODULE_DATA_REQS"),
          " (", tags$code("R/config.R"), ")"),
        tags$li("Add ", tags$code('new_tab = mod_new_tab_ui("new_tab")'),
          " to the tabs list in ", tags$code("R/app_ui.R")),
        tags$li("Add ", tags$code('new_tab = function() mod_new_tab_server("new_tab", app_data_r)'),
          " to the servers list in ", tags$code("R/app_server.R"))
      )
    ))
  )
}

mod_about_server <- function(id, app_data) {
  moduleServer(id, function(input, output, session) {
    get_data <- if (is.reactive(app_data)) app_data else reactive(app_data)
    cfg      <- isolate(get_data()$config)
    survey_r <- reactive(get_data()$survey)

    output$study_title <- renderText({
      study <- cfg$study_name %||% "LibiView"
      if (identical(study, "LibiView")) "LibiView" else paste0("LibiView · ", study)
    })

    output$stats <- renderUI({
      n_current <- nrow(survey_r())
      n_total   <- cfg$n_total %||% n_current   # n_total set in data_load if desired
      tags$ul(
        tags$li(paste("Participants shown:", n_current)),
        tags$li(paste("Scales scored:",      length(cfg$scale_choices)))
      )
    })
  })
}
