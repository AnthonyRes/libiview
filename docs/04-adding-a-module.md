# Guide 4 — Adding a new module (tab)

A module is one tab: a `*_ui()` function and a `*_server()` function. Adding one
touches **four files**. (`app.R` is *not* one of them — it just calls
`app_ui(app_data)` / `app_server(app_data)`.)

Use an existing module as a template: `R/mod_age.R` is the simplest;
`R/mod_demographics.R` shows the plot-plus-table pattern.

## Step 1 — Create `R/mod_<name>.R`

R files are auto-sourced (the project has a `DESCRIPTION`), so you don't register
the file anywhere — just create it. Minimal skeleton:

```r
# R/mod_summary.R  — example new tab

mod_summary_ui <- function(id) {
  ns <- NS(id)
  tab_layout(                                   # from R/utils_ui.R
    title     = "Summary",
    icon_name = "table",                        # a Font Awesome name
    sidebar_contents = tagList(
      selectInput(ns("strat"), "Stratify by", choices = NULL, selected = "None"),
      download_buttons(ns)                       # standard plot/table buttons
    ),
    main_contents = spinner_card("Summary", uiOutput(ns("table")))
  )
}

mod_summary_server <- function(id, app_data) {
  moduleServer(id, function(input, output, session) {
    # app_data arrives as a reactive (the filtered data); normalise it:
    get_data <- if (is.reactive(app_data)) app_data else reactive(app_data)
    cfg      <- isolate(get_data()$config)
    survey_r <- reactive(get_data()$survey)

    # Populate the strat dropdown from config
    updateSelectInput(session, "strat",
      choices = cfg$strat_choices, selected = "None")

    # Resolve the chosen stratification (handles age binning, NULL, etc.)
    resolved <- reactive({ resolve_strat(survey_r(), input$strat, cfg) })

    output$table <- renderUI({
      r <- resolved()
      # ... build something from r$data / r$col ...
    })
  })
}
```

Helpful building blocks (all in `R/`):
- `tab_layout()`, `two_panel_tab()`, `spinner_card()`, `download_buttons()` — `utils_ui.R`
- `resolve_strat()` — `utils_data.R` (turns the dropdown value into `{data, col}`)
- `validate(need(...))` instead of `req(...)` when you want a friendly message
  instead of a stuck spinner (see `R/mod_cnb.R` for examples)
- table/plot builders in `utils_tables.R`, `utils_viz.R`, `utils_viz_scales.R`
- `zip_plots()` / `save_as_docx()` — `utils_io.R` (for download handlers)

## Step 2 — Declare its data needs in `R/config.R`

Add an entry to `MODULE_DATA_REQS` so the tab auto-hides when its data is absent:

```r
MODULE_DATA_REQS <- list(
  ...,
  summary = c("survey")          # or c("survey","scored"), "cnb", etc.
)
```

Use `character(0)` if the tab needs no specific dataset (like About).

## Step 3 — Add the UI in `R/app_ui.R`

Add it to the `tabs` list (keyed by the same name used in `MODULE_DATA_REQS`):

```r
tabs <- list(
  ...,
  summary = mod_summary_ui("summary")
)
```

## Step 4 — Add the server in `R/app_server.R`

Add it to the `servers` list (wrapped in a function so it's only called when its
data is present):

```r
servers <- list(
  ...,
  summary = function() mod_summary_server("summary", app_data_r)
)
```

That's it. The tab appears only when `has_data(app_data, MODULE_DATA_REQS$summary)`
is true, and it receives the globally-filtered, reactive `app_data`.

## Testing your module

Add a test under `tests/testthat/` using `shiny::testServer()` — see
`tests/testthat/test-mod_filter.R` for the pattern, and `helper.R` for the
`make_mock_app_data()` fixture. Run the suite with `devtools::test()`.
