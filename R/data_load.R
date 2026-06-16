# ══════════════════════════════════════════════════════════════════════════════
# data_load.R
# Loads, cleans, and (optionally) scores all data, then returns the app_data
# list that every module consumes.
#
# ── Data contract ─────────────────────────────────────────────────────────────
# load_app_data() returns a named list:
#
#   $survey   — tibble, one row per participant   (REQUIRED)
#               Required columns: subject_id
#               Recommended:      age_years, sex, + any config DEMO_FIELDS
#
#   $scored   — tibble, long format, or NULL when no scale data is available
#               Required columns: subject_id, scale_name, score
#
#   $cnb      — tibble (subject_id + *_z / *_s_z columns), or NULL
#
#   $config   — named list of UI/analysis constants (built by build_ui_config)
#
# ── Pluggable loaders ───────────────────────────────────────────────────────────
# load_app_data() dispatches on cfg$data_loader:
#   "demo" → load_demo_data()  reads ready-made synthetic CSVs (inst/extdata)
#   "pfnc" → load_pfnc_data()  the full REDCap + scorequaltrics + CNB pipeline
# To add a study, write load_<study>_data(paths) returning the contract above
# and add a branch to the switch() in load_app_data().
#
# Any of $scored / $cnb may be NULL; downstream tabs auto-hide (see has_data()).
# ══════════════════════════════════════════════════════════════════════════════

#' Load the app data for the active configuration profile
#'
#' @param cfg The config list from get_app_config(); defaults to the active
#'   profile. Must contain `data_loader` and `paths`.
#' @return list(survey, scored, cnb, config) — scored/cnb may be NULL.
load_app_data <- function(cfg = get_app_config()) {
  loader <- cfg$data_loader %||% "demo"
  paths  <- cfg$paths

  data <- switch(
    loader,
    demo = load_demo_data(paths),
    pfnc = load_pfnc_data(paths),
    stop("Unknown data_loader '", loader, "'. Use 'demo' or 'pfnc'.")
  )

  data$config <- build_ui_config(data$survey, data$scored)
  # Study label shown in the UI (e.g. "PFNC", "PNC"); set per config profile.
  data$config$study_name <- cfg$study_name %||% "LibiView"
  data
}


# ── Demo loader ─────────────────────────────────────────────────────────────────

#' Load the synthetic demo dataset shipped in inst/extdata/
#'
#' @param paths List with `survey` (required) and optional `scored`, `cnb`.
#' @return list(survey, scored, cnb).
load_demo_data <- function(paths) {
  resolve <- function(p) {
    if (is.null(p)) return(NULL)
    if (file.exists(p)) return(p)
    alt <- system.file(file.path("extdata", basename(p)), package = "libiview")
    if (nzchar(alt)) alt else p
  }

  survey <- read_csv(resolve(paths$survey), show_col_types = FALSE) |>
    mutate(subject_id = as.character(subject_id))
  if ("completer" %in% names(survey))
    survey <- survey |>
      mutate(completer = factor(completer, levels = c("Completer", "Non-completer")))

  scored <- if (!is.null(paths$scored)) {
    read_csv(resolve(paths$scored), show_col_types = FALSE) |>
      mutate(subject_id = as.character(subject_id))
  } else NULL

  cnb <- if (!is.null(paths$cnb)) {
    read_csv(resolve(paths$cnb), show_col_types = FALSE) |>
      mutate(subject_id = as.character(subject_id)) |>
      inner_join(
        select(survey, subject_id,
               any_of(c("age_years", "sex", "completer")), any_of(DEMO_FIELDS)),
        by = "subject_id"
      )
  } else NULL

  list(survey = survey, scored = scored, cnb = cnb)
}


# ── PFNC loader ───────────────────────────────────────────────────────────────

#' Full PFNC pipeline: REDCap survey + oracle/goassess joins + scoring + CNB
#'
#' Every input except `survey` is optional. Missing files / columns are skipped
#' so a demographics-only export still loads (scored / cnb come back NULL).
#'
#' @param paths List of file paths (see config.yml.example, profile `pfnc`).
#' @return list(survey, scored, cnb).
load_pfnc_data <- function(paths) {
  stopifnot(!is.null(paths$survey))

  # ── REDCap survey (base) ──────────────────────────────────────────────────
  survey <- read_csv(paths$survey, show_col_types = FALSE) |>
    mutate(BBLID = as.character(subject_id))

  # ── ASD participant list (optional filter) ────────────────────────────────
  if (!is.null(paths$asd_list) && file.exists(paths$asd_list)) {
    asd_list <- read_csv(paths$asd_list, show_col_types = FALSE) |>
      mutate(BBLID = as.character(subject_id))
    survey <- survey |> filter(BBLID %in% asd_list$BBLID)
  }

  # ── Age from dob + consent date (only if both columns present) ────────────
  if (all(c("dob", "consent_date") %in% names(survey))) {
    survey <- survey |>
      mutate(
        dob          = as.Date(dob,          format = "%Y-%m-%d"),
        consent_date = as.Date(consent_date, format = "%Y-%m-%d")
      ) |>
      add_age_years(dob_col = dob, ref_date_col = consent_date)
  }

  # ── Oracle demographics (optional: sex + race) ────────────────────────────
  if (!is.null(paths$oracle) && file.exists(paths$oracle)) {
    oracle_demo <- read_csv(paths$oracle, show_col_types = FALSE) |>
      mutate(
        BBLID = as.character(BBLID),
        sex   = recode(SEX, "1" = "Male", "2" = "Female"),
        race  = recode(RACE,
          "1" = "White", "2" = "Black",
          "3" = "American Indian/Alaskan Native", "4" = "Asian",
          "5" = "More than one race", "6" = "Native Hawaiian/Pacific Islander")
      )
    survey <- survey |> left_join(select(oracle_demo, BBLID, sex, race), by = "BBLID")
  }

  # ── REDCap factor recoding (only if dictionary provided) ──────────────────
  if (!is.null(paths$survey_dict) && file.exists(paths$survey_dict)) {
    survey_dictionary <- read_csv(paths$survey_dict, show_col_types = FALSE)
    survey <- survey |> recode_redcap_fields(survey_dictionary, REDCAP_RECODE_FIELDS)
  }
  if (all(c("dem_race", "race") %in% names(survey)))
    survey <- survey |> mutate(dem_race = coalesce(dem_race, race))

  # ── GoAssess diagnosis (optional) ─────────────────────────────────────────
  if (!is.null(paths$go_assess) && file.exists(paths$go_assess)) {
    goassess <- read_csv(paths$go_assess, show_col_types = FALSE) |>
      mutate(BBLID = as.character(bblid))
    survey <- survey |> left_join(goassess, by = "BBLID")
  }

  # ── Scored scales (optional) ──────────────────────────────────────────────
  scored <- build_scored_pfnc(survey, paths)

  # ── Tag survey completers (only if the completion flag exists) ────────────
  phq_flag <- "patient_health_questionnaire_adult_phq9_adult_complete"
  if (phq_flag %in% names(survey)) {
    survey <- survey |>
      mutate(completer = factor(
        if_else(.data[[phq_flag]] == "2", "Completer", "Non-completer"),
        levels = c("Completer", "Non-completer")
      ))
  }

  # ── CNB z-scores (optional) ───────────────────────────────────────────────
  cnb_wide <- build_cnb_pfnc(survey, paths)

  list(survey = survey, scored = scored, cnb = cnb_wide)
}

#' Score the PFNC survey scales, or return NULL when inputs are absent
#' @keywords internal
build_scored_pfnc <- function(survey, paths) {
  phq_flag <- "patient_health_questionnaire_adult_phq9_adult_complete"
  item_re  <- "^(pss10|gad7|hvs|phq_adult|prime_sr_v2)_\\d+$"

  no_rubrics <- is.null(paths$rubric_dir) || !dir.exists(paths$rubric_dir)
  no_items   <- !any(grepl(item_re, names(survey)))
  if (no_rubrics || no_items || !phq_flag %in% names(survey)) return(NULL)

  scored <- score_qualtrics_surveys(
    survey |>
      filter(.data[[phq_flag]] == "2") |>
      select(subject_id, matches(item_re)),
    paths$rubric_dir
  )

  if (all(PRIME_COLS %in% names(survey))) {
    scored <- scored |>
      bind_rows(score_prime_threshold(
        filter(survey, !is.na(.data[[phq_flag]])), PRIME_COLS
      ))
  }
  scored
}

#' Build the wide CNB frame joined to demographics, or NULL when absent
#' @keywords internal
build_cnb_pfnc <- function(survey, paths) {
  if (is.null(paths$cnb) || !file.exists(paths$cnb)) return(NULL)
  read_csv(paths$cnb, show_col_types = FALSE) |>
    mutate(BBLID = as.character(bblid)) |>
    select(BBLID, ends_with("_z")) |>
    inner_join(
      select(survey, BBLID, subject_id,
             any_of(c("age_years", "sex", "completer")), any_of(DEMO_FIELDS)),
      by = "BBLID"
    )
}


# ── UI / analysis config ──────────────────────────────────────────────────────

#' Assemble the config sublist consumed by modules
#'
#' Strat choices and demographic fields are restricted to columns that actually
#' exist in `survey`, so the app stays consistent when the data is minimal.
#'
#' @param survey The loaded survey tibble.
#' @param scored The loaded scored tibble, or NULL.
#' @return A named list of UI/analysis constants.
build_ui_config <- function(survey, scored) {
  scale_choices <- if (!is.null(scored)) sort(unique(scored$scale_name)) else character(0)

  present_fields <- DEMO_FIELDS[DEMO_FIELDS %in% names(survey)]

  # Keep "None", plus "age_years" only if present, plus any strat whose target
  # column exists in the survey.
  keep_strat <- vapply(STRAT_CHOICES, function(v) {
    v == "None" ||
      (v == "age_years" && "age_years" %in% names(survey)) ||
      v %in% names(survey)
  }, logical(1))
  strat_choices <- STRAT_CHOICES[keep_strat]

  list(
    demo_fields           = present_fields,
    field_labels          = FIELD_LABELS,
    strat_choices         = strat_choices,
    scale_choices         = scale_choices,
    binary_scales         = BINARY_SCALES,
    scale_bins            = SCALE_BINS,
    age_breaks            = AGE_BREAKS,
    age_labels            = AGE_LABELS,
    palette               = PALETTE,
    prime_cols            = PRIME_COLS,
    redcap_recode_fields  = REDCAP_RECODE_FIELDS
  )
}
