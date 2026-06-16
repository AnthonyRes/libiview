# ══════════════════════════════════════════════════════════════════════════════
# mod_group_comparisons.R  — non-parametric tests with distribution plot.
# ══════════════════════════════════════════════════════════════════════════════

mod_group_comparisons_ui <- function(id) {
  ns <- NS(id)
  tab_layout(
    title    = "Group Comparisons",
    icon_name = "not-equal",
    sidebar_contents = tagList(
      checkboxGroupInput(ns("scales"), "Scales", choices = NULL),
      hr(),
      selectInput(ns("group"), "Compare by", choices = NULL, selected = "sex"),
      hr(),
      actionButton(ns("run"), "Run Tests",
        class = "btn-primary w-100", icon = icon("play")),
      hr(),
      downloadButton(ns("dl"), "Download Results",
        class = "btn-sm btn-outline-secondary w-100")
    ),
    main_contents = layout_columns(
      col_widths = c(7, 5),
      spinner_card("Distribution", plotOutput(ns("plot"), height = "520px")),
      tagList(
        spinner_card("Omnibus Tests", uiOutput(ns("omnibus"))),
        spinner_card("Post-hoc",      uiOutput(ns("posthoc")))
      )
    )
  )
}

mod_group_comparisons_server <- function(id, app_data) {
  moduleServer(id, function(input, output, session) {
    get_data <- if (is.reactive(app_data)) app_data else reactive(app_data)
    cfg      <- isolate(get_data()$config)
    survey_r <- reactive(get_data()$survey)
    scored_r <- reactive(get_data()$scored)

    continuous_scales <- cfg$scale_choices[!cfg$scale_choices %in% cfg$binary_scales]
    updateCheckboxGroupInput(session, "scales",
      choices = continuous_scales, selected = continuous_scales)

    comp_choices <- c("Sex" = "sex",
      setNames(cfg$demo_fields, cfg$field_labels[cfg$demo_fields]))
    updateSelectInput(session, "group", choices = comp_choices, selected = "sex")

    test_results <- eventReactive(input$run, {
      req(length(input$scales) > 0)
      run_group_tests(scored_r(), survey_r(), !!sym(input$group), scales = input$scales)
    })

    test_tables <- reactive({
      group_label <- cfg$field_labels[input$group] %||% input$group
      build_test_tables(test_results(), strat_label = group_label)
    })

    output$plot <- renderPlot({
      req(test_results())
      plot_scale_distribution(scored_r(), merged_df = survey_r(),
        scales = input$scales, strat_var = !!sym(input$group))
    })

    output$omnibus <- renderUI({
      req(test_results())
      htmltools_value(test_tables()$omnibus)
    })

    output$posthoc <- renderUI({
      req(test_results())
      if (!is.null(test_tables()$posthoc))
        htmltools_value(test_tables()$posthoc)
      else
        p("Not applicable — Mann-Whitney used (2-group comparison).",
          style = "color: grey; padding: 1rem;")
    })

    output$dl <- downloadHandler(
      filename = function() paste0("comparison_", input$group, ".docx"),
      content  = function(f) {
        req(test_results())
        tbls <- test_tables()
        doc  <- read_docx() |>
          body_add_par("Omnibus Tests", style = "heading 1") |>
          body_add_flextable(tbls$omnibus)
        if (!is.null(tbls$posthoc))
          doc <- doc |>
            body_add_par("Post-hoc", style = "heading 1") |>
            body_add_flextable(tbls$posthoc)
        print(doc, target = f)
      }
    )
  })
}
