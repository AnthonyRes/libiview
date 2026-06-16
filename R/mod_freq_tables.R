# ══════════════════════════════════════════════════════════════════════════════
# mod_freq_tables.R  — frequency table for a single scale.
# ══════════════════════════════════════════════════════════════════════════════

mod_freq_tables_ui <- function(id) {
  ns <- NS(id)
  tab_layout(
    title    = "Frequency Tables",
    icon_name = "table",
    sidebar_contents = tagList(
      selectInput(ns("scale"), "Scale",       choices = NULL),
      selectInput(ns("strat"), "Stratify by", choices = NULL, selected = "None"),
      checkboxInput(ns("bins"), "Apply severity bins", value = TRUE),
      hr(),
      downloadButton(ns("dl"), "Download Table",
                     class = "btn-sm btn-outline-primary w-100")
    ),
    main_contents = spinner_card("Frequency Table", uiOutput(ns("table")))
  )
}

mod_freq_tables_server <- function(id, app_data) {
  moduleServer(id, function(input, output, session) {
    get_data <- if (is.reactive(app_data)) app_data else reactive(app_data)
    cfg      <- isolate(get_data()$config)
    survey_r <- reactive(get_data()$survey)
    scored_r <- reactive(get_data()$scored)

    updateSelectInput(session, "scale", choices = cfg$scale_choices)
    updateSelectInput(session, "strat", choices = cfg$strat_choices, selected = "None")

    resolved  <- reactive({ resolve_strat(survey_r(), input$strat, cfg) })

    table_obj <- reactive({
      r    <- resolved()
      bins <- if (input$bins) cfg$scale_bins else NULL
      if (is.null(r$col))
        build_scale_freq_table(scored_r(), input$scale, scale_bins = bins)
      else
        build_scale_freq_table(scored_r(), input$scale, scale_bins = bins,
                               merged_df = r$data, strat_var = !!sym(r$col))
    })

    output$table <- renderUI({ htmltools_value(table_obj()) })

    output$dl <- downloadHandler(
      filename = function() paste0(input$scale, "_freq.docx"),
      content  = function(f) save_as_docx(table_obj(), path = f)
    )
  })
}
