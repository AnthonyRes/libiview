# ══════════════════════════════════════════════════════════════════════════════
# mod_scale_scores.R  — violin/box, CI, or binned-frequency plots + summary table.
# ══════════════════════════════════════════════════════════════════════════════

mod_scale_scores_ui <- function(id) {
  ns <- NS(id)
  tab_layout(
    title    = "Scale Scores",
    icon_name = "chart-bar",
    sidebar_contents = tagList(
      uiOutput(ns("coverage_note")),
      checkboxGroupInput(ns("scales"), "Scales", choices = NULL),
      hr(),
      selectInput(ns("plot_type"), "Plot type",
        choices = c("Distribution (violin + box)" = "distribution",
                    "Mean + 95% CI"               = "ci")),
      conditionalPanel(
        condition = paste0("input['", ns("plot_type"), "'] == 'distribution'"),
        checkboxInput(ns("bins_view"), "Show severity categories", value = FALSE),
        helpText("Shows binned frequency bars for scales with severity categories.")
      ),
      selectInput(ns("strat"), "Stratify by", choices = NULL, selected = "None"),
      download_buttons(ns, table_label = "Download Table"),
      br(),
      downloadButton(ns("dl_all"), "Download All Plots (.zip)",
                     class = "btn-sm btn-outline-success w-100")
    ),
    main_contents = layout_columns(
      col_widths = c(8, 4),
      spinner_card("Plot",               plotOutput(ns("plot"), height = "520px")),
      spinner_card("Summary Statistics", uiOutput(ns("sum_table")))
    )
  )
}

mod_scale_scores_server <- function(id, app_data) {
  moduleServer(id, function(input, output, session) {
    get_data <- if (is.reactive(app_data)) app_data else reactive(app_data)
    cfg      <- isolate(get_data()$config)
    survey_r <- reactive(get_data()$survey)
    scored_r <- reactive(get_data()$scored)

    updateCheckboxGroupInput(session, "scales",
      choices = cfg$scale_choices, selected = cfg$scale_choices)
    updateSelectInput(session, "strat", choices = cfg$strat_choices, selected = "None")

    # ── Data coverage note ────────────────────────────────────────────────────
    output$coverage_note <- renderUI({
      n_scored <- n_distinct(scored_r()$subject_id)
      n_survey <- nrow(survey_r())
      if (n_scored >= n_survey) return(NULL)
      pct <- round(100 * n_scored / n_survey)
      div(
        class = "coverage-note",
        icon("circle-info", class = "coverage-icon"),
        div(
          class = "coverage-text",
          strong(paste0(n_scored, " of ", n_survey)),
          " participants completed the surveys ",
          span(class = "coverage-pct", paste0("(", pct, "%)"))
        )
      )
    })

    resolved <- reactive({ resolve_strat(survey_r(), input$strat, cfg) })

    plot_obj <- reactive({
      req(length(input$scales) > 0)
      r      <- resolved()
      scales <- input$scales

      if (input$plot_type == "ci") {
        req(!is.null(r$col))
        plot_scale_ci(scored_r(), r$data,
          strat_var = !!sym(r$col), scales = scales,
          binary_scales = cfg$binary_scales, scale_bins = cfg$scale_bins)

      } else if (input$plot_type == "distribution" && isTRUE(input$bins_view)) {
        plots <- map(scales, ~ {
          if (is.null(r$col))
            plot_scale_freq(scored_r(), .x, scale_bins = cfg$scale_bins)
          else
            plot_scale_freq(scored_r(), .x, scale_bins = cfg$scale_bins,
                            merged_df = r$data, strat_var = !!sym(r$col))
        })
        wrap_plots(plots, ncol = min(2, length(plots)))

      } else {
        if (is.null(r$col))
          plot_scale_distribution(scored_r(), scales = scales, scale_bins = cfg$scale_bins)
        else
          plot_scale_distribution(scored_r(), merged_df = r$data, scales = scales,
                                  strat_var = !!sym(r$col), scale_bins = cfg$scale_bins)
      }
    })

    sum_obj <- reactive({
      req(length(input$scales) > 0)
      r <- resolved()
      if (is.null(r$col))
        build_psych_summary_table(scored_r(), scales = input$scales)
      else
        build_psych_summary_table(scored_r(), merged_df = r$data,
          scales = input$scales, strat_var = !!sym(r$col))
    })

    output$plot <- renderPlot({
      if (input$plot_type == "ci" && input$strat == "None") {
        ggplot() +
          annotate("text", x = 0.5, y = 0.5,
            label = "Select a stratification variable\nto show the CI plot",
            size = 5, colour = "grey50") +
          theme_void()
      } else {
        plot_obj()
      }
    }, height = function() {
      n <- length(input$scales)
      if (isTRUE(input$bins_view) && input$plot_type == "distribution")
        min(900, max(400, ceiling(n / 2) * 280))
      else 520
    })

    output$sum_table <- renderUI({ htmltools_value(sum_obj()) })

    output$dl_plot <- downloadHandler(
      filename = function() "scale_plot.png",
      content  = function(f) ggsave(f, plot_obj(), width = 12, height = 7, dpi = 300)
    )
    output$dl_table <- downloadHandler(
      filename = function() "scale_summary.docx",
      content  = function(f) save_as_docx(sum_obj(), path = f)
    )

    # ── Download every scale × strat combination ─────────────────────────────
    # Produces scale_plots.zip with one sub-folder per scale (using the safe
    # scale name), each containing unstratified.png plus by_<Strat>.png.
    output$dl_all <- downloadHandler(
      filename = function() "scale_plots.zip",
      content  = function(f) {
        scored <- scored_r()
        d      <- survey_r()
        strats <- cfg$strat_choices[!duplicated(cfg$strat_choices)]

        plot_list <- list()
        for (scale in cfg$scale_choices) {
          safe_scale <- gsub("[^A-Za-z0-9]+", "_", scale)
          for (i in seq_along(strats)) {
            strat_val  <- strats[[i]]
            strat_name <- names(strats)[i]
            r <- resolve_strat(d, strat_val, cfg)
            tryCatch({
              p <- if (is.null(r$col))
                plot_scale_distribution(scored, scales = scale,
                                        scale_bins = cfg$scale_bins)
              else
                inject(plot_scale_distribution(scored, merged_df = r$data,
                                               scales    = scale,
                                               strat_var = !!sym(r$col),
                                               scale_bins = cfg$scale_bins))
              fname <- if (strat_val == "None") "unstratified.png"
                       else paste0("by_", gsub("[^A-Za-z0-9]+", "_", strat_name), ".png")
              plot_list[[paste0(safe_scale, "/", fname)]] <- p
            }, error = function(e) NULL)
          }
        }
        zip_plots(plot_list, f, width = 10, height = 6)
      }
    )
  })
}
