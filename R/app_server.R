# ══════════════════════════════════════════════════════════════════════════════
# app_server.R
# Top-level server factory.
#
# Flow:
#   1. mod_filter_server returns a reactive of filtered app_data
#   2. Every module receives that reactive — it re-runs automatically when
#      the user changes a filter
#
# A module server is registered only when its required data is present (see
# MODULE_DATA_REQS / has_data() in R/config.R), matching the tabs built in
# app_ui(). To add a tab, add one entry to `servers` below.
# ══════════════════════════════════════════════════════════════════════════════

app_server <- function(app_data) {
  function(input, output, session) {

    # ── Global filter ────────────────────────────────────────────────────────
    # Returns a reactive that yields the filtered app_data list.
    app_data_r <- mod_filter_server("filter", app_data)

    # ── Module servers (registered only when their data exists) ───────────────
    servers <- list(
      demographics      = function() mod_demographics_server("demographics", app_data_r),
      table1            = function() mod_table1_server("table1", app_data_r),
      age               = function() mod_age_server("age", app_data_r),
      scale_scores      = function() mod_scale_scores_server("scale_scores", app_data_r),
      cnb               = function() mod_cnb_server("cnb", app_data_r),
      freq_tables       = function() mod_freq_tables_server("freq_tables", app_data_r),
      prime_sr          = function() mod_prime_sr_server("prime_sr", app_data_r),
      group_comparisons = function() mod_group_comparisons_server("group_comparisons", app_data_r),
      about             = function() mod_about_server("about", app_data_r)
    )

    for (m in names(servers)) {
      if (has_data(app_data, MODULE_DATA_REQS[[m]])) servers[[m]]()
    }
  }
}
