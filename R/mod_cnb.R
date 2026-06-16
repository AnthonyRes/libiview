# ══════════════════════════════════════════════════════════════════════════════
# mod_cnb.R
# Computerized Neurocognitive Battery (CNB) module.
#
# Two views in one tab:
#   1. Profile plot — mean (±SE) z-score per cognitive test, faceted by
#      selected measure(s), optionally stratified by one or more demographics.
#   2. Scale correlation — per-participant CNB mean vs. a survey scale score,
#      with a linear trend line.
# ══════════════════════════════════════════════════════════════════════════════

mod_cnb_ui <- function(id) {
  ns <- NS(id)
  tab_layout(
    title     = "Neurocognition (CNB)",
    icon_name = "brain",
    sidebar_contents = tagList(

      # ── Profile ──────────────────────────────────────────────────────────
      tags$h6("Profile Options", style = "font-weight:600; margin-bottom:4px"),
      selectizeInput(ns("strat"), "Stratify by",
        choices  = NULL,
        multiple = TRUE,
        options  = list(placeholder = "None — click to stratify")),

      checkboxGroupInput(ns("measures"), "Show measures",
        choices  = c("Efficiency", "Accuracy", "Speed"),
        selected = c("Efficiency", "Accuracy", "Speed"),
        inline   = TRUE),

      checkboxInput(ns("na_rm"),
        "Use partial data for means (available-case means)",
        value = TRUE),

      checkboxInput(ns("hide_na"),
        "Complete cases only — hide participants missing any CNB score",
        value = FALSE),

      checkboxInput(ns("hide_strat_na"),
        "Exclude participants missing any stratification variable",
        value = TRUE),

      hr(),

      # ── Scale correlation ─────────────────────────────────────────────────
      tags$h6("Scale Correlation", style = "font-weight:600; margin-bottom:4px"),
      helpText("Plot per-participant CNB mean against a survey scale score."),
      selectInput(ns("corr_scale"),   "Survey scale", choices = NULL),
      selectInput(ns("corr_measure"), "CNB measure",
                  choices  = c("Efficiency", "Accuracy", "Speed"),
                  selected = "Efficiency"),
      selectInput(ns("corr_domain"), "Domain", choices = NULL, selected = "All"),

      download_buttons(ns,
        plot_label  = "Download Profile",
        table_label = "Download Table (.docx)"
      ),
      br(),
      downloadButton(ns("dl_all"), "Download All Profiles (.zip)",
                     class = "btn-sm btn-outline-success w-100")
    ),
    main_contents = tagList(
      spinner_card(
        "CNB Cognitive Profile  —  Mean Z-Score (± SE)",
        plotOutput(ns("profile_plot"))
      ),
      br(),
      # Table card with an inline measure selector in the header
      card(
        card_header(
          class = "d-flex justify-content-between align-items-center",
          tags$span("CNB Summary  —  Mean (95% CI) by Test"),
          div(
            style = "margin:0; min-width:160px;",
            selectInput(ns("table_measure"), label = NULL,
              choices  = c("Efficiency", "Accuracy", "Speed"),
              selected = "Efficiency",
              width    = "160px")
          )
        ),
        withSpinner(
          uiOutput(ns("cnb_table")),
          color = "#048A81", type = 4, size = 0.7
        )
      ),
      br(),
      spinner_card(
        "Scale Score Correlation",
        plotOutput(ns("corr_plot"), height = "340px")
      )
    )
  )
}


mod_cnb_server <- function(id, app_data) {
  moduleServer(id, function(input, output, session) {
    get_data <- if (is.reactive(app_data)) app_data else reactive(app_data)
    cfg      <- isolate(get_data()$config)

    # ── Populate dropdowns ──────────────────────────────────────────────────
    # Exclude "None" from the multi-select — empty selection = no stratification.
    updateSelectizeInput(session, "strat",
      choices  = setdiff(cfg$strat_choices, "None"),
      selected = character(0))
    updateSelectInput(session, "corr_scale",
      choices = cfg$scale_choices, selected = cfg$scale_choices[1])

    meta    <- cnb_test_metadata()
    domains <- c("All", as.character(levels(meta$domain)))
    updateSelectInput(session, "corr_domain", choices = domains, selected = "All")

    # ── Raw CNB data (filtered by global filter) ────────────────────────────
    cnb_r <- reactive({
      d <- get_data()$cnb
      validate(need(
        !is.null(d) && nrow(d) > 0,
        "No CNB data available for the current filter selection."
      ))
      d
    })

    # ── Optionally restrict to participants with no missing CNB scores ───────
    # When hide_na is TRUE, only subjects with complete z-score columns remain.
    cnb_clean_r <- reactive({
      d <- cnb_r()
      if (isTRUE(input$hide_na)) {
        z_cols <- names(d)[grepl("_z$", names(d))]
        d <- d[complete.cases(d[, z_cols, drop = FALSE]), ]
        validate(need(
          nrow(d) > 0,
          "No participants with complete CNB data after filtering."
        ))
      }
      d
    })

    # ── Resolved stratification ─────────────────────────────────────────────
    # Handles 0, 1, or multiple selected strat variables.
    #
    # Steps:
    #   1. Call resolve_strat() for each selected variable (may add age_group).
    #   2. Apply NA handling per individual column before combining:
    #        hide_strat_na = TRUE  → drop rows missing any strat variable
    #        hide_strat_na = FALSE → relabel NA as "Unknown" in each column
    #   3. When >1 variable is selected, paste them into a single combined
    #      ".strat_group" column (e.g. "Male / Completer") so the rest of the
    #      pipeline only ever sees one grouping column.
    #
    # Returns list(data, col) where col is NULL (no strat) or a column name.
    resolved <- reactive({
      strats <- input$strat  # character vector or NULL
      strats <- strats[nchar(strats) > 0 & strats != "None"]

      d <- cnb_clean_r()

      if (length(strats) == 0) {
        return(list(data = d, col = NULL))
      }

      # Resolve each variable (resolve_strat may add age_group column)
      cols <- character(0)
      for (s in strats) {
        r    <- resolve_strat(d, s, cfg)
        d    <- r$data
        cols <- c(cols, r$col)
      }

      # NA handling across all strat columns
      if (isTRUE(input$hide_strat_na)) {
        keep <- Reduce(`&`, lapply(cols, function(col) !is.na(d[[col]])),
                       init = rep(TRUE, nrow(d)))
        d <- d[keep, , drop = FALSE]
        validate(need(
          nrow(d) > 0,
          "No participants remaining after excluding those missing any stratification variable."
        ))
      } else {
        for (col in cols) {
          d[[col]] <- ifelse(is.na(d[[col]]), "Unknown", as.character(d[[col]]))
        }
      }

      # Single variable: return the column directly
      if (length(cols) == 1) {
        return(list(data = d, col = cols[1]))
      }

      # Multiple variables: combine into one "A / B" column
      d[[".strat_group"]] <- apply(
        d[, cols, drop = FALSE], 1,
        function(row) paste(row, collapse = " / ")
      )

      list(data = d, col = ".strat_group")
    })

    # ── Tidy CNB long frame ─────────────────────────────────────────────────
    # resolved()$data carries strat columns, age_group, and NA relabelling.
    tidy_r <- reactive({
      tidy_cnb(resolved()$data, id = subject_id)
    })

    # ── Summary stats (all three measures; filter happens per-plot) ─────────
    summary_r <- reactive({
      r  <- resolved()
      na <- isTRUE(input$na_rm)
      if (is.null(r$col)) {
        summarise_cnb(tidy_r(), na_rm = na)
      } else {
        col_sym <- sym(r$col)
        inject(summarise_cnb(tidy_r(), group = !!col_sym, na_rm = na))
      }
    })

    # ── Profile plot ────────────────────────────────────────────────────────
    profile_r <- reactive({
      r    <- resolved()
      smry <- summary_r()

      # Filter to user-selected measures
      measures_sel <- if (length(input$measures) > 0)
        input$measures
      else
        c("Efficiency", "Accuracy", "Speed")
      smry <- smry |> filter(as.character(measure) %in% measures_sel)

      validate(need(
        nrow(smry) > 0,
        "No data for the selected measure(s). Please select at least one measure."
      ))

      # ── N subtitle ─────────────────────────────────────────────────────────
      # resolved()$data already has NA dropped or relabelled, so no extra
      # NA handling is needed here.
      if (is.null(r$col)) {
        n_total  <- n_distinct(resolved()$data$subject_id)
        subtitle <- paste0("N = ", n_total, " with CNB data")
      } else {
        n_grp <- resolved()$data |>
          group_by(.data[[r$col]]) |>
          summarise(n = n_distinct(subject_id), .groups = "drop")

        # Per-test N may differ from participant N; note the range.
        # Use a character key to handle "Unknown" and combined labels.
        n_range_per_test <- smry |>
          mutate(.grp_key = as.character(.data[[r$col]])) |>
          group_by(.grp_key) |>
          summarise(n_min = min(n, na.rm = TRUE),
                    n_max = max(n, na.rm = TRUE), .groups = "drop")

        subtitle <- paste(
          purrr::map_chr(seq_len(nrow(n_grp)), function(i) {
            g      <- as.character(n_grp[[r$col]][i])
            n_subj <- n_grp$n[i]
            row_r  <- n_range_per_test[n_range_per_test$.grp_key == g, ]
            n_note <- if (nrow(row_r) == 1 && row_r$n_min < n_subj)
              paste0(" (test N: ", row_r$n_min, "–", row_r$n_max, ")")
            else
              ""
            paste0(g, ": N=", n_subj, n_note)
          }),
          collapse = "  •  "
        )
      }

      caption <- if (isTRUE(input$na_rm))
        "Means from available cases. Download table shows N per test."
      else
        "Means require complete accuracy + speed. Download table shows N per test."

      # ── Build plot ──────────────────────────────────────────────────────────
      if (is.null(r$col)) {
        p <- plot_cnb_profile(smry,
               title = "CNB Cognitive Profile",
               subtitle = subtitle, caption = caption)
      } else {
        col_sym <- sym(r$col)
        p <- inject(plot_cnb_profile(smry, color_by = !!col_sym,
               title = "CNB Cognitive Profile",
               subtitle = subtitle, caption = caption))
      }

      # 45° labels are much easier to read than the default 90°
      p + theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 9))
    })

    # ── Scatter: CNB mean vs. scale score ───────────────────────────────────
    corr_r <- reactive({
      validate(need(
        isTRUE(nchar(input$corr_scale) > 0),
        "Loading scales…"
      ))
      scored_r <- get_data()$scored
      validate(need(
        !is.null(scored_r) && nrow(scored_r) > 0,
        "No scale score data available."
      ))
      r <- resolved()
      plot_cnb_scale_scatter(
        cnb_long    = tidy_r(),
        scored      = scored_r,
        sel_scale   = input$corr_scale,
        measure_sel = input$corr_measure,
        domain_sel  = input$corr_domain,
        strat_col   = r$col,
        palette     = cfg$palette
      )
    })

    # ── Summary table: Mean (95% CI) per test ──────────────────────────────
    output$cnb_table <- renderUI({
      req(isTRUE(nchar(input$table_measure) > 0))
      r   <- resolved()
      tbl <- build_cnb_table_ci(
        summary_r(),
        measure_sel = input$table_measure,
        strat_col   = r$col
      )
      htmltools_value(tbl)
    })

    # ── Render ──────────────────────────────────────────────────────────────
    # res = 96 renders at screen resolution so text is crisp and appropriately
    # sized rather than the ggplot default of 72 dpi.
    output$profile_plot <- renderPlot({ profile_r() }, res = 96)
    output$corr_plot    <- renderPlot({ corr_r() },    res = 96)

    output$dl_plot <- downloadHandler(
      filename = function() "cnb_profile.png",
      content  = function(f)
        ggsave(f, profile_r(), width = 14, height = 6, dpi = 300)
    )

    output$dl_table <- downloadHandler(
      filename = function() "cnb_summary.docx",
      content  = function(f) {
        r   <- resolved()
        tbl <- build_cnb_summary_table(
          summary_r(), measure_sel = "Efficiency", strat_col = r$col
        )
        save_as_docx(tbl, path = f)
      }
    )

    # ── Download CNB profile for every single-variable stratification ────────
    # Produces cnb_plots.zip (flat): one PNG per strat showing all 3 measures.
    # Only single-variable strats are included (not multi-strat combinations).
    output$dl_all <- downloadHandler(
      filename = function() "cnb_plots.zip",
      content  = function(f) {
        cnb_d  <- get_data()$cnb
        strats <- cfg$strat_choices[!duplicated(cfg$strat_choices)]

        plot_list <- list()
        for (i in seq_along(strats)) {
          strat_val  <- strats[[i]]
          strat_name <- names(strats)[i]

          r <- resolve_strat(cnb_d, strat_val, cfg)

          # Drop NA rows for the strat variable (same default as hide_strat_na)
          d <- r$data
          if (!is.null(r$col)) {
            d <- d[!is.na(d[[r$col]]), ]
          }
          if (nrow(d) == 0) next

          tryCatch({
            tidy <- tidy_cnb(d, id = subject_id)
            smry <- if (is.null(r$col))
              summarise_cnb(tidy, na_rm = TRUE)
            else
              inject(summarise_cnb(tidy, group = !!sym(r$col), na_rm = TRUE))

            p <- if (is.null(r$col))
              plot_cnb_profile(smry, title = "CNB Cognitive Profile")
            else
              inject(plot_cnb_profile(smry, color_by = !!sym(r$col),
                                      title = "CNB Cognitive Profile"))

            p <- p + theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 9))

            fname <- if (strat_val == "None") "unstratified.png"
                     else paste0("by_", gsub("[^A-Za-z0-9]+", "_", strat_name), ".png")
            plot_list[[fname]] <- p
          }, error = function(e) NULL)
        }
        zip_plots(plot_list, f, width = 14, height = 7)
      }
    )
  })
}
