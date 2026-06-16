# ══════════════════════════════════════════════════════════════════════════════
# config.R
# Study-specific constants — the ONLY file you should need to edit when
# adapting this dashboard to a new study or data source.
#
# After editing, the rest of the app (modules, functions) picks up your changes
# automatically via the app_data$config list returned by load_app_data().
# ══════════════════════════════════════════════════════════════════════════════


# ── Data source configuration ───────────────────────────────────────────────
# Paths live OUTSIDE the code in config.yml (committed; demo defaults) and
# config.local.yml (gitignored; your real paths). See config.yml.example.
#
# Profiles are selected with the R_CONFIG_ACTIVE environment variable:
#   Sys.setenv(R_CONFIG_ACTIVE = "pfnc")
# With no variable set, the "default" (demo) profile is used.

#' Read the active app configuration (data loader + file paths)
#'
#' Prefers config.local.yml when present (your real, gitignored paths),
#' otherwise falls back to the committed config.yml (demo defaults).
#'
#' @return A list with at least `data_loader` and `paths`.
get_app_config <- function() {
  file   <- if (file.exists("config.local.yml")) "config.local.yml" else "config.yml"
  active <- Sys.getenv("R_CONFIG_ACTIVE", "default")
  config::get(config = active, file = file)
}


# ── Colour palette ────────────────────────────────────────────────────────────

PALETTE <- c(
  "#5a82b7", "#048A81", "#E07A5F", "#8B5CF6",
  "#F59E0B", "#10B981", "#EF4444", "#6366F1"
)


# ── Demographic / SES fields ──────────────────────────────────────────────────
# Add or remove column names here to change which fields appear in the app.

DEMO_FIELDS <- c(
  "sex",
  "completer",
  "dem_race",
  "dem_ethnicity",
  "dem_edu",
  "ses_sr_martial",
  "ses_sr_living",
  "ses_sr_income_household",
  "ses_sr_income_src",
  "ses_sr_property",
  "ses_sr_residents",
  "goassessDxpmr7",
  "outcome"
)

# Display labels: left = column name, right = label shown in the UI.
FIELD_LABELS <- c(
  sex                     = "Sex",
  completer               = "Survey Completer",
  dem_race                = "Race",
  dem_ethnicity           = "Ethnicity",
  dem_edu                 = "Education",
  ses_sr_martial          = "Marital Status",
  ses_sr_living           = "Living Situation",
  ses_sr_income_household = "Household Income",
  ses_sr_income_src       = "Income Source",
  ses_sr_property         = "Property Ownership",
  ses_sr_residents        = "Number of Residents",
  goassessDxpmr7          = "Dx",
  outcome                 = "Contact Outcomes"
)

# Stratification dropdown: names = displayed label, values = column name.
# Add any new stratification variable here (e.g. "Site" = "site").
STRAT_CHOICES <- c(
  "None"      = "None",
  "Sex"       = "sex",
  "Age Group" = "age_years",
  setNames(DEMO_FIELDS, FIELD_LABELS[DEMO_FIELDS])
)


# ── Age binning ───────────────────────────────────────────────────────────────
# Used when "Age Group" is selected as a stratification variable.

AGE_BREAKS <- c(0, 18, 25, 35, 50, 65, Inf)
AGE_LABELS <- c("<18", "18-24", "25-34", "35-49", "50-64", "65+")


# ── Scales ────────────────────────────────────────────────────────────────────
# Scales treated as binary (proportion + exact CI) rather than continuous.
BINARY_SCALES <- "PRIME-SR Threshold"

# PRIME-SR item columns used for threshold-flag scoring.
PRIME_COLS <- c(
  "prime_sr_v2_1",
  "prime_sr_v2_4",
  "prime_sr_v2_5",
  "prime_sr_v2_9",
  "prime_sr_v2_11"
)


# ── Severity bin definitions ──────────────────────────────────────────────────
# Add an entry for any scale you want binned.
#   breaks: numeric cut-points (-Inf and Inf bracket the range)
#   labels: one label per interval — must be length(breaks) - 1

SCALE_BINS <- list(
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
  ),
  "PRIME-SR Threshold" = list(
    breaks = c(-Inf, 0, Inf),
    labels = c("Under Threshold", "Threshold Met")
  )
)


# ── REDCap recode fields ──────────────────────────────────────────────────────
# Any field listed here will be recoded from numeric codes to factor labels
# using the data dictionary loaded in load_app_data().

REDCAP_RECODE_FIELDS <- c(
  "dem_race",
  "dem_ethnicity",
  "dem_edu",
  "ses_sr_martial",
  "ses_sr_living",
  "ses_sr_income_household",
  "ses_sr_income_src",
  "ses_sr_property",
  "ses_sr_residents"
)


# ── Module data requirements ──────────────────────────────────────────────────
# Which datasets each module needs to function. A tab is shown only when all of
# its required datasets are present (see has_data() and app_ui/app_server).
# When you add a module, add one entry here naming the datasets it consumes
# ("survey", "scored", and/or "cnb").

MODULE_DATA_REQS <- list(
  demographics      = "survey",
  table1            = "survey",
  age               = "survey",
  scale_scores      = c("survey", "scored"),
  cnb               = "cnb",
  freq_tables       = c("survey", "scored"),
  prime_sr          = "scored",
  group_comparisons = c("survey", "scored"),
  about             = character(0)   # always available
)

#' Are all of the named datasets present and non-empty in app_data?
#'
#' @param app_data The list returned by load_app_data().
#' @param keys     Character vector of dataset names (e.g. c("survey","scored")).
#' @return TRUE if every key resolves to a non-NULL, non-empty data frame.
has_data <- function(app_data, keys) {
  if (length(keys) == 0) return(TRUE)
  all(vapply(keys, function(k) {
    !is.null(app_data[[k]]) && NROW(app_data[[k]]) > 0
  }, logical(1)))
}
