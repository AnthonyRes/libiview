# ══════════════════════════════════════════════════════════════════════════════
# global.R  —  Sourced once by Shiny before app.R.
# Attaches all packages so R/ files can use bare function names.
#
# Note: because this project has a DESCRIPTION file, Shiny automatically
# sources all R/*.R files via loadSupport() before running app.R.
# We do NOT source them here to avoid double-loading.
# ══════════════════════════════════════════════════════════════════════════════

suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(rlang)
  library(stringr)
  library(ggplot2)
  library(scales)
  library(patchwork)
  library(flextable)
  library(officer)
  library(gtsummary)
  library(FSA)
  library(here)
  library(shinycssloaders)
  library(readr)
  library(tibble)

  # scorequaltrics is only needed for the PFNC scoring pipeline (data_loader:
  # "pfnc"). It is not on CRAN, so demo users don't need it — load it only if
  # it's installed.
  if (requireNamespace("scorequaltrics", quietly = TRUE))
    library(scorequaltrics)
})
