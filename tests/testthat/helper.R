# ══════════════════════════════════════════════════════════════════════════════
# helper.R
# Loaded automatically by testthat before every test file.
#
# 1. Sources all R/ utility files (so tests work without installing the package)
# 2. Defines mock-data factories whose output matches the app_data contract
# ══════════════════════════════════════════════════════════════════════════════

suppressPackageStartupMessages({
  # All packages must be listed here — R/ files no longer use pkg:: prefixes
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
  library(tibble)
  library(readr)
  library(shinycssloaders)
})

# ── Source all R/ utility files ───────────────────────────────────────────────
# Works whether testthat runs from the project root (devtools::test()) or from
# tests/testthat/ (testthat::test_dir()).
r_dir <- if (dir.exists("R")) "R" else "../../R"

util_files <- list.files(r_dir, pattern = "^(utils_|config\\.R)", full.names = TRUE)
invisible(lapply(util_files, source))


# ── Mock data factories ───────────────────────────────────────────────────────
# All factories are deterministic (set.seed) so tests are reproducible.

#' Minimal survey tibble (wide format, one row per participant)
make_mock_survey <- function(n = 40) {
  set.seed(42)
  tibble::tibble(
    subject_id              = as.character(seq_len(n)),
    BBLID                   = as.character(seq_len(n)),
    sex                     = sample(c("Male", "Female"), n, replace = TRUE),
    age_years               = round(runif(n, 18, 70), 1),
    dem_race                = sample(c("White", "Black or African American",
                                       "Asian", "Other"), n, replace = TRUE),
    dem_ethnicity           = sample(c("Hispanic or Latino",
                                       "Not Hispanic or Latino"), n, replace = TRUE),
    dem_edu                 = sample(c("High school / GED", "Some college",
                                       "Bachelor's degree", "Graduate degree"),
                                     n, replace = TRUE),
    ses_sr_martial          = sample(c("Single", "Married", "Divorced"),
                                     n, replace = TRUE),
    ses_sr_living           = sample(c("Alone", "With family", "With roommates"),
                                     n, replace = TRUE),
    ses_sr_income_household = sample(c("Less than $25,000", "$25,000-$49,999",
                                       "$50,000-$74,999", "$75,000 or more"),
                                     n, replace = TRUE),
    ses_sr_income_src       = sample(c("Employment", "Disability benefits", "Other"),
                                     n, replace = TRUE),
    ses_sr_property         = sample(c("Own", "Rent"),
                                     n, replace = TRUE),
    ses_sr_residents        = sample(c("1", "2", "3", "4+"),
                                     n, replace = TRUE)
  )
}

#' Minimal scored tibble (long format, one row per participant × scale)
make_mock_scored <- function(n = 40) {
  set.seed(42)
  subjects <- as.character(seq_len(n))
  score_ranges <- list(
    "GAD-7"  = c(0, 21),
    "PHQ-9"  = c(0, 27),
    "PSS-10" = c(0, 40)
  )
  purrr::map_dfr(names(score_ranges), function(sc) {
    rng <- score_ranges[[sc]]
    tibble::tibble(
      subject_id   = subjects,
      scale_name   = sc,
      scored_scale = tolower(gsub("-", "", sc)),
      score        = round(runif(n, rng[1], rng[2]))
    )
  })
}

#' Config list matching the structure of app_data$config
make_mock_config <- function(scale_choices = c("GAD-7", "PHQ-9", "PSS-10")) {
  demo_fields <- c(
    "dem_race", "dem_ethnicity", "dem_edu",
    "ses_sr_martial", "ses_sr_living",
    "ses_sr_income_household", "ses_sr_income_src",
    "ses_sr_property", "ses_sr_residents"
  )
  field_labels <- c(
    dem_race                = "Race",
    dem_ethnicity           = "Ethnicity",
    dem_edu                 = "Education",
    ses_sr_martial          = "Marital Status",
    ses_sr_living           = "Living Situation",
    ses_sr_income_household = "Household Income",
    ses_sr_income_src       = "Income Source",
    ses_sr_property         = "Property Ownership",
    ses_sr_residents        = "Number of Residents"
  )
  list(
    demo_fields   = demo_fields,
    field_labels  = field_labels,
    strat_choices = c(
      "None" = "None", "Sex" = "sex", "Age Group" = "age_years",
      setNames(demo_fields, field_labels[demo_fields])
    ),
    scale_choices = scale_choices,
    binary_scales = character(0),
    scale_bins    = list(
      "GAD-7" = list(
        breaks = c(-Inf, 4, 9, 14, Inf),
        labels = c("Minimal (0-4)", "Mild (5-9)", "Moderate (10-14)", "Severe (15+)")
      ),
      "PHQ-9" = list(
        breaks = c(-Inf, 4, 9, 14, 19, Inf),
        labels = c("Minimal (0-4)", "Mild (5-9)", "Moderate (10-14)",
                   "Mod. Severe (15-19)", "Severe (20+)")
      ),
      "PSS-10" = list(
        breaks = c(-Inf, 13, 26, Inf),
        labels = c("Low (0-13)", "Moderate (14-26)", "High (27-40)")
      )
    ),
    age_breaks = c(0, 18, 25, 35, 50, 65, Inf),
    age_labels = c("<18", "18-24", "25-34", "35-49", "50-64", "65+"),
    palette    = c(
      "#5a82b7", "#048A81", "#E07A5F", "#8B5CF6",
      "#F59E0B", "#10B981", "#EF4444", "#6366F1"
    )
  )
}

#' Full app_data list — the same structure returned by load_app_data()
#'
#' @param n        Total participants in survey (default 40).
#' @param n_scored Participants with scale data (default = n).  Set
#'                 n_scored < n to simulate the real-world case where
#'                 not everyone completed the Qualtrics battery.
make_mock_app_data <- function(n = 40, n_scored = NULL) {
  n_scored <- if (is.null(n_scored)) n else n_scored
  if (n_scored > n) stop("n_scored cannot exceed n")
  survey <- make_mock_survey(n)
  scored <- make_mock_scored(n_scored)   # subject_ids 1..n_scored only

  # Mirror data_load.R: tag completers
  scored_ids <- unique(scored$subject_id)
  survey <- survey |>
    dplyr::mutate(
      completer = factor(
        dplyr::if_else(subject_id %in% scored_ids, "Completer", "Non-completer"),
        levels = c("Completer", "Non-completer")
      )
    )

  cfg <- make_mock_config(sort(unique(scored$scale_name)))
  list(survey = survey, scored = scored, config = cfg)
}
