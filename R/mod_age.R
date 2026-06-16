# ══════════════════════════════════════════════════════════════════════════════
# mod_age.R  — histogram / density for age distribution.
# ══════════════════════════════════════════════════════════════════════════════

mod_age_ui <- function(id) {
  ns <- NS(id)
  nav_panel(
    title = "Age",
    icon  = icon("calendar"),
    layout_sidebar(
      sidebar = sidebar(
        width = 260, title = "Options",
        selectInput(ns("strat"), "Stratify by", choices = NULL, selected = "None"),
        sliderInput(ns("binwidth"), "Histogram bin width",
                           min = 1, max = 20, value = 5, step = 1),
        hr(),
        downloadButton(ns("dl_plot"), "Download Plot",
                              class = "btn-sm btn-outline-primary w-100"),
        br(), br(),
        downloadButton(ns("dl_all"), "Download All Plots (.zip)",
                              class = "btn-sm btn-outline-success w-100")
      ),
      card(
        card_header("Age Distribution"),
        withSpinner(
          plotOutput(ns("plot"), height = "500px"),
          color = "#048A81", type = 4, size = 0.7
        )
      )
    )
  )
}

mod_age_server <- function(id, app_data) {
  moduleServer(id, function(input, output, session) {
    get_data <- if (is.reactive(app_data)) app_data else reactive(app_data)
    cfg      <- isolate(get_data()$config)
    survey_r <- reactive(get_data()$survey)

    age_strat_choices <- c(
      "None" = "None", "Sex" = "sex",
      setNames(cfg$demo_fields, cfg$field_labels[cfg$demo_fields])
    )
    updateSelectInput(session, "strat", choices = age_strat_choices, selected = "None")

    plot_obj <- reactive({
      strat <- input$strat
      bw    <- input$binwidth
      if (strat == "None")
        plot_hist_demo(survey_r(), age_years, "Age (years)", binwidth = bw)
      else
        plot_hist_demo(survey_r(), age_years, "Age (years)", binwidth = bw,
                       strat_var = !!sym(strat))
    })

    output$plot <- renderPlot({ plot_obj() })

    output$dl_plot <- downloadHandler(
      filename = function() "age_distribution.png",
      content  = function(f) ggsave(f, plot_obj(), width = 9, height = 6, dpi = 300)
    )

    # ── Download age histogram for every stratification ──────────────────────
    # Produces age_plots.zip with one PNG per strat (flat, no sub-folders).
    output$dl_all <- downloadHandler(
      filename = function() "age_plots.zip",
      content  = function(f) {
        d      <- survey_r()
        bw     <- isolate(input$binwidth)
        strats <- cfg$strat_choices[!duplicated(cfg$strat_choices)]

        plot_list <- list()
        for (i in seq_along(strats)) {
          strat_val  <- strats[[i]]
          strat_name <- names(strats)[i]
          r <- resolve_strat(d, strat_val, cfg)
          tryCatch({
            p <- if (is.null(r$col))
              plot_hist_demo(r$data, age_years, "Age (years)", binwidth = bw)
            else
              inject(plot_hist_demo(r$data, age_years, "Age (years)",
                                    binwidth = bw, strat_var = !!sym(r$col)))
            fname <- if (strat_val == "None") "unstratified.png"
                     else paste0("by_", gsub("[^A-Za-z0-9]+", "_", strat_name), ".png")
            plot_list[[fname]] <- p
          }, error = function(e) NULL)
        }
        zip_plots(plot_list, f, width = 9, height = 6)
      }
    )
  })
}
