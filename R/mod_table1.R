# ══════════════════════════════════════════════════════════════════════════════
# mod_table1.R  — "Table 1" baseline characteristics (gtsummary tbl_summary),
#                 overall or stratified by a grouping variable.
#
# Requires only the `survey` dataset. Reuses build_table1() from utils_tables.R.
# ══════════════════════════════════════════════════════════════════════════════

mod_table1_ui <- function(id) {
  ns <- NS(id)
  tab_layout(
    title     = "Table 1",
    icon_name = "table-list",
    sidebar_contents = tagList(
      checkboxGroupInput(ns("vars"), "Variables to show", choices = NULL),
      hr(),
      selectInput(ns("group"), "Group by", choices = NULL, selected = "None"),
      checkboxInput(ns("overall"),  "Show overall column (when grouped)", value = TRUE),
      checkboxInput(ns("pvalues"),  "Add p-values (when grouped)",        value = FALSE),
      hr(),
      downloadButton(ns("dl_table"), "Download Table (.docx)",
                     class = "btn-sm btn-outline-secondary w-100")
    ),
    main_contents = spinner_card(
      "Participant Characteristics",
      uiOutput(ns("table"))
    )
  )
}

mod_table1_server <- function(id, app_data) {
  moduleServer(id, function(input, output, session) {
    get_data <- if (is.reactive(app_data)) app_data else reactive(app_data)
    cfg      <- isolate(get_data()$config)
    survey_r <- reactive(get_data()$survey)

    updateSelectInput(session, "group",
      choices = cfg$strat_choices, selected = "None")

    # Variables available to tabulate: age + the demographic fields that exist
    # in the data, labelled for display.
    var_choices <- reactive({
      cand <- intersect(c("age_years", cfg$demo_fields), names(survey_r()))
      labels <- vapply(cand, function(v) {
        if (v == "age_years") return("Age (years)")
        lab <- cfg$field_labels[v]
        if (is.na(lab)) v else unname(lab)
      }, character(1))
      setNames(cand, labels)
    })

    # Populate the checklist; default to sex / race / age when present.
    observeEvent(var_choices(), {
      ch       <- var_choices()
      defaults <- intersect(c("sex", "dem_race", "age_years"), ch)
      updateCheckboxGroupInput(session, "vars",
        choices  = ch,
        selected = if (length(defaults) > 0) defaults else ch)
    }, once = TRUE)

    resolved <- reactive({
      grp <- if (isTRUE(nchar(input$group) > 0)) input$group else "None"
      resolve_strat(survey_r(), grp, cfg)
    })

    # Row variables: age (if present) + the configured demographic fields,
    # minus whatever we're grouping by (it becomes the column).
    table_obj <- reactive({
      r    <- resolved()
      # User-selected variables (intersected with what's actually present).
      vars <- intersect(input$vars, names(r$data))
      vars <- setdiff(vars, r$col)
      # Don't repeat age as a row when grouping by binned age.
      if (!is.null(r$col) && r$col == "age_group")
        vars <- setdiff(vars, "age_years")

      validate(need(length(vars) > 0,
        "Select at least one variable to show."))

      res <- tryCatch(
        if (is.null(r$col)) {
          build_table1(r$data, vars = vars, include_pvalues = FALSE)
        } else {
          inject(build_table1(
            r$data, vars = vars, strat_var = !!sym(r$col),
            include_overall = isTRUE(input$overall),
            include_pvalues = isTRUE(input$pvalues)
          ))
        },
        error = function(e) e
      )
      # Compute the message lazily — need()'s message arg is always evaluated,
      # so conditionMessage() must not run on a successful (flextable) result.
      msg <- if (inherits(res, "error"))
        paste("Could not build the table:", conditionMessage(res)) else ""
      validate(need(!inherits(res, "error"), msg))
      res
    })

    output$table <- renderUI({ htmltools_value(table_obj()) })

    output$dl_table <- downloadHandler(
      filename = function() "table1.docx",
      content  = function(f) save_as_docx(table_obj(), path = f)
    )
  })
}
