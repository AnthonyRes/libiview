# ══════════════════════════════════════════════════════════════════════════════
# app.R — Entry point
# Run locally:  shiny::runApp(".")
# Deploy:       rsconnect::deployApp(".")
#
# Data source is chosen by the active config profile (see config.yml /
# config.local.yml). With no R_CONFIG_ACTIVE set, the app runs in demo mode on
# the synthetic data in inst/extdata/.
# ══════════════════════════════════════════════════════════════════════════════

pkgload::load_all(quiet = TRUE)

# Load data once at startup — shared across all user sessions
app_data <- load_app_data()

# UI and server both adapt to which datasets are available (see app_ui /
# app_server and MODULE_DATA_REQS).
shinyApp(app_ui(app_data), app_server(app_data))
