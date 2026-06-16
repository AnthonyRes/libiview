# ══════════════════════════════════════════════════════════════════════════════
# mod_demographics.R  — bar chart + frequency table for categorical fields.
# ══════════════════════════════════════════════════════════════════════════════

mod_demographics_ui <- function(id) {
  ns <- NS(id)
  two_panel_tab(
    title    = "Demographics",
    icon_name = "users",
    sidebar_contents = tagList(
      selectInput(ns("field"), "Variable",    choices = NULL),
      selectInput(ns("strat"), "Stratify by", choices = NULL),
      download_buttons(ns),
      br(),
      downloadButton(ns("dl_all"), "Download All Plots (.zip)",
                     class = "btn-sm btn-outline-success w-100")
    ),
    left_header  = "Plot",
    left_output  = plotOutput(ns("plot"), height = "500px"),
    right_header = "Table",
    right_output = uiOutput(ns("table"))
  )
}

mod_demographics_server <- function(id, app_data) {
  moduleServer(id, function(input, output, session) {
    get_data <- if (is.reactive(app_data)) app_data else reactive(app_data)
    cfg      <- isolate(get_data()$config)
    survey_r <- reactive(get_data()$survey)

    updateSelectInput(session, "field",
      choices  = setNames(cfg$demo_fields, cfg$field_labels[cfg$demo_fields]),
      selected = cfg$demo_fields[1])
    updateSelectInput(session, "strat", choices = cfg$strat_choices, selected = "None")

    resolved  <- reactive({ resolve_strat(survey_r(), input$strat, cfg) })

    plot_obj  <- reactive({
      req(input$field)
      r     <- resolved()
      fsym  <- sym(input$field)
      label <- cfg$field_labels[input$field] %||% input$field
      if (is.null(r$col) || r$col == input$field)
        plot_bar_demo(r$data, !!fsym, label)
      else
        plot_bar_demo(r$data, !!fsym, label,
                      strat_var = !!sym(r$col), label_angle = 30)
    })

    table_obj <- reactive({
      req(input$field)
      r     <- resolved()
      fsym  <- sym(input$field)
      label <- cfg$field_labels[input$field] %||% input$field
      if (is.null(r$col) || r$col == input$field)
        build_freq_table(r$data, !!fsym, label)
      else {
        req(r$col)
        build_freq_table(r$data, !!fsym, label, strat_var = !!sym(r$col))
      }
    })

    output$plot  <- renderPlot({ plot_obj() })
    output$table <- renderUI({ htmltools_value(table_obj()) })

    output$dl_plot <- downloadHandler(
      filename = function() paste0(input$field, ".png"),
      content  = function(f) ggsave(f, plot_obj(), width = 9, height = 6, dpi = 300)
    )
    output$dl_table <- downloadHandler(
      filename = function() paste0(input$field, ".docx"),
      content  = function(f) save_as_docx(table_obj(), path = f)
    )

    # ── Download all variable × strat combinations ───────────────────────────
    # Produces demo_plots.zip with one sub-folder per demographic variable.
    # Each folder contains unstratified.png plus by_<Strat>.png for every
    # non-self stratification.
    output$dl_all <- downloadHandler(
      filename = function() "demo_plots.zip",
      content  = function(f) {
        d     <- survey_r()
        strats <- cfg$strat_choices[!duplicated(cfg$strat_choices)]

        plot_list <- list()
        for (field in cfg$demo_fields) {
          label <- cfg$field_labels[[field]] %||% field
          for (i in seq_along(strats)) {
            strat_val  <- strats[[i]]
            strat_name <- names(strats)[i]
            r <- resolve_strat(d, strat_val, cfg)
            if (!is.null(r$col) && r$col == field) next  # skip self-strat
            tryCatch({
              p <- if (is.null(r$col))
                inject(plot_bar_demo(r$data, !!sym(field), label))
              else
                inject(plot_bar_demo(r$data, !!sym(field), label,
                                     strat_var = !!sym(r$col)))
              fname <- if (strat_val == "None") "unstratified.png"
                       else paste0("by_", gsub("[^A-Za-z0-9]+", "_", strat_name), ".png")
              plot_list[[paste0(field, "/", fname)]] <- p
            }, error = function(e) NULL)
          }
        }
        zip_plots(plot_list, f, width = 9, height = 6)
      }
    )
  })
}
