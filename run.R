# ══════════════════════════════════════════════════════════════════════════════
# run.R — convenience launcher for LibiView.
#
# Pick a config profile (defined in config.yml / config.local.yml) and launch in
# one call, instead of setting R_CONFIG_ACTIVE by hand:
#
#   source("run.R")
#   run_libiview("pfnc")   # your real data
#   run_libiview("demo")   # synthetic demo data
#   run_libiview()         # defaults to demo
#
# Equivalent to: Sys.setenv(R_CONFIG_ACTIVE = profile); shiny::runApp(".")
# ══════════════════════════════════════════════════════════════════════════════

run_libiview <- function(profile = "demo", ...) {
  Sys.setenv(R_CONFIG_ACTIVE = profile)
  message("Launching LibiView with profile: ", profile)
  shiny::runApp(".", ...)
}
