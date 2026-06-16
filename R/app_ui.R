# ══════════════════════════════════════════════════════════════════════════════
# app_ui.R
# Assembles module UIs into page_navbar with a global filter bar.
#
# Tabs are included only when their required data is present (see
# MODULE_DATA_REQS and has_data() in R/config.R). This lets the same app run on
# a full dataset or on just a demographics file.
#
# To add a tab:
#   1. Add its mod_*_ui() to the `tabs` list below (keyed by module name)
#   2. Register its data requirements in MODULE_DATA_REQS (R/config.R)
#   3. Add its server to R/app_server.R
# ══════════════════════════════════════════════════════════════════════════════

app_ui <- function(app_data) {

  # All candidate tabs, keyed by the names used in MODULE_DATA_REQS.
  tabs <- list(
    demographics      = mod_demographics_ui("demographics"),
    table1            = mod_table1_ui("table1"),
    age               = mod_age_ui("age"),
    scale_scores      = mod_scale_scores_ui("scale_scores"),
    cnb               = mod_cnb_ui("cnb"),
    freq_tables       = mod_freq_tables_ui("freq_tables"),
    prime_sr          = mod_prime_sr_ui("prime_sr"),
    group_comparisons = mod_group_comparisons_ui("group_comparisons"),
    about             = mod_about_ui("about")
  )

  # Keep only the tabs whose required datasets are available.
  shown <- tabs[vapply(
    names(tabs),
    function(m) has_data(app_data, MODULE_DATA_REQS[[m]]),
    logical(1)
  )]

  # Brand the navbar with the study being viewed, e.g. "LibiView · PFNC".
  study <- app_data$config$study_name %||% "LibiView"
  nav_title <- if (is.null(study) || identical(study, "LibiView"))
    "LibiView" else paste0("LibiView · ", study)

  do.call(page_navbar, c(
    list(
      title = nav_title,
      theme = bs_theme(
        bootswatch   = "flatly",
        primary      = "#2E4057",
        secondary    = "#048A81",
        base_font    = font_google("Inter"),
        heading_font = font_google("Inter")
      ),
      header = tagList(
        tags$head(tags$link(rel = "stylesheet", type = "text/css", href = "styles.css")),
        mod_filter_ui("filter", app_data)   # persistent filter bar above every tab
      )
    ),
    unname(shown)
  ))
}
