# ══════════════════════════════════════════════════════════════════════════════
# mod_prime_sr.R  — binary proportion plot + exact-CI table for a binary
#                   (threshold-flag) scale such as the PRIME-SR psychosis screen.
# ══════════════════════════════════════════════════════════════════════════════

mod_prime_sr_ui <- function(id) {
  ns <- NS(id)
  two_panel_tab(
    title    = "PRIME-SR",
    icon_name = "flag",
    sidebar_contents = tagList(
      selectInput(ns("strat"), "Stratify by", choices = NULL, selected = "sex"),
      download_buttons(ns)
    ),
    left_header  = "Proportion Flagged",
    left_output  = plotOutput(ns("plot"), height = "480px"),
    right_header = "Summary Table",
    right_output = uiOutput(ns("table")),
    col_widths   = c(6, 6)
  )
}

mod_prime_sr_server <- function(id, app_data) {
  moduleServer(id, function(input, output, session) {
    get_data <- if (is.reactive(app_data)) app_data else reactive(app_data)
    cfg      <- isolate(get_data()$config)
    survey_r <- reactive(get_data()$survey)
    scored_r <- reactive(get_data()$scored)

    prime_strat_choices <- c(
      "Sex" = "sex",
      setNames(cfg$demo_fields, cfg$field_labels[cfg$demo_fields])
    )
    updateSelectInput(session, "strat", choices = prime_strat_choices, selected = "sex")

    strat_sym <- reactive({ sym(input$strat) })

    plot_obj  <- reactive({
      plot_binary_prop(scored_r(), survey_r(), cfg$binary_scales, !!strat_sym())
    })
    table_obj <- reactive({
      build_binary_prop_table(scored_r(), survey_r(), cfg$binary_scales, !!strat_sym())
    })

    output$plot  <- renderPlot({ plot_obj() })
    output$table <- renderUI({ htmltools_value(table_obj()) })

    output$dl_plot <- downloadHandler(
      filename = function() paste0("prime_sr_", input$strat, ".png"),
      content  = function(f) ggsave(f, plot_obj(), width = 8, height = 6, dpi = 300)
    )
    output$dl_table <- downloadHandler(
      filename = function() paste0("prime_sr_", input$strat, ".docx"),
      content  = function(f) save_as_docx(table_obj(), path = f)
    )
  })
}
