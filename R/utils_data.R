# ══════════════════════════════════════════════════════════════════════════════
# utils_data.R
# Data cleaning, scoring, and stratification helpers.
# Pure functions — no Shiny dependencies, fully testable.
# ══════════════════════════════════════════════════════════════════════════════


# ── Age ───────────────────────────────────────────────────────────────────────

#' Compute age in decimal years between two date columns
#'
#' @param data        A data frame.
#' @param dob_col     Unquoted column containing dates of birth.
#' @param ref_date_col Unquoted column containing the reference date (e.g. consent).
#' @param new_col     Name of the new column (default: age_years).
#' @param digits      Decimal places to round to; NA keeps full precision.
#' @return The input data frame with a new age column appended.
add_age_years <- function(data, dob_col, ref_date_col,
                           new_col = age_years, digits = 1) {
  data <- data |>
    mutate({{ new_col }} := as.numeric(
      difftime(as.Date({{ ref_date_col }}), as.Date({{ dob_col }}), units = "days")
    ) / 365.25)
  if (!is.na(digits))
    data <- data |> mutate({{ new_col }} := round({{ new_col }}, digits))
  data
}

#' Discretise continuous age into labelled groups
#'
#' @param data   A data frame containing a numeric age column.
#' @param col    Name (string) of the age column.
#' @param breaks Numeric break-points passed to `cut()`.
#' @param labels Character vector of group labels (length = `length(breaks) - 1`).
#' @return The data frame with a new `age_group` factor column.
bin_age <- function(data, col = "age_years", breaks, labels) {
  data |>
    mutate(
      age_group = cut(.data[[col]], breaks = breaks, labels = labels, right = FALSE)
    )
}

#' Resolve a stratification dropdown value into {data, col}
#'
#' Converts the string value from a "Stratify by" selectInput into a list
#' containing (possibly transformed) data and the column name to use.
#'
#' @param data        The base survey data frame.
#' @param strat_input String selected in the UI ("None", "age_years", or a col name).
#' @param cfg         The config list from `app_data$config`.
#' @return A list with elements `data` (tibble) and `col` (character or NULL).
resolve_strat <- function(data, strat_input, cfg) {
  if (strat_input == "None")
    return(list(data = data, col = NULL))
  if (strat_input == "age_years")
    return(list(
      data = bin_age(data, breaks = cfg$age_breaks, labels = cfg$age_labels),
      col  = "age_group"
    ))
  list(data = data, col = strat_input)
}


# ── REDCap recoding ───────────────────────────────────────────────────────────

#' Parse a REDCap choice string into a named vector (code → label)
#'
#' @param choice_string A single string like `"1, Male | 2, Female"`.
#' @return Named character vector: names are numeric codes, values are labels.
parse_redcap_choices <- function(choice_string) {
  parts <- str_split(choice_string, "\\|")[[1]] |>
    str_trim() |>
    str_split_fixed(", ", 2)
  setNames(parts[, 2], parts[, 1])
}

#' Recode numeric REDCap fields to labelled factors using the data dictionary
#'
#' @param df         Data frame containing the raw numeric fields.
#' @param dictionary Data frame: the REDCap data dictionary CSV.
#' @param fields     Character vector of field names to recode.
#' @return The data frame with recoded factor columns in place.
recode_redcap_fields <- function(df, dictionary, fields) {
  stopifnot(is.data.frame(df), is.data.frame(dictionary))
  valid <- fields[fields %in% names(df) & fields %in% dictionary$field_name]
  if (length(valid) < length(fields))
    warning("Skipping fields not found: ",
            paste(setdiff(fields, valid), collapse = ", "))

  lookups <- set_names(valid) |>
    map(~ dictionary |>
                 filter(field_name == .x) |>
                 pull(select_choices_or_calculations) |>
                 parse_redcap_choices())

  for (field in valid) {
    lookup      <- lookups[[field]]
    df[[field]] <- factor(lookup[as.character(df[[field]])], levels = lookup)
  }
  df
}


# ── Scoring ───────────────────────────────────────────────────────────────────

#' Score Qualtrics surveys using scorequaltrics rubric files
#'
#' @param df         Data frame with `subject_id` plus item columns.
#' @param rubric_dir Path to directory containing `*_scoring_rubric*.csv` files.
#' @return Long tibble with columns: subject_id, scale_name, scored_scale,
#'         n_items, n_missing, method, score.
score_qualtrics_surveys <- function(df, rubric_dir) {
  scoring_rubrics <- data.frame(
    file = dir(rubric_dir, pattern = ".*_scoring_rubric.*.csv", full.names = TRUE)
  )
  df_long <- df |>
    pivot_longer(
      cols             = -subject_id,
      names_to         = "item",
      values_to        = "value",
      values_transform = as.character
    ) |>
    rename(SID = subject_id)

  scoring <- scorequaltrics::get_rubrics(scoring_rubrics, type = "scoring")

  df_long |>
    group_modify(
      ~ scorequaltrics::score_questionnaire(.x, scoring, psych = FALSE)
    ) |>
    ungroup() |>
    rename(subject_id = SID) |>
    mutate(score = as.numeric(score))
}

#' Compute the PRIME-SR threshold flag
#'
#' Flagged (score = 1) if: any item == 6, OR three or more items == 5.
#'
#' @param df        Data frame containing the PRIME-SR item columns.
#' @param prime_cols Character vector of PRIME-SR item column names.
#' @return Long tibble with columns matching the scored output contract.
score_prime_threshold <- function(df, prime_cols) {
  df |>
    mutate(score = case_when(
      if_any(any_of(prime_cols), ~ .x == 6)                             ~ 1,
      rowSums(across(any_of(prime_cols), ~ .x == 5), na.rm = TRUE) >= 3 ~ 1,
      TRUE                                                                              ~ 0
    )) |>
    select(subject_id, score) |>
    mutate(
      scale_name   = "PRIME-SR Threshold",
      scored_scale = "prime_threshold",
      n_items      = length(prime_cols),
      n_missing    = rowSums(is.na(select(df, any_of(prime_cols)))),
      method       = "threshold"
    )
}

#' Subject IDs flagged as having completed all surveys
#'
#' Single source of truth for what "completed" means. If the definition
#' ever changes (different column, derived flag, etc.), update it here.
#'
#' @param survey A data frame with `subject_id` and a `completed` logical column.
#' @return Character/integer vector of subject IDs.
completed_subject_ids <- function(survey) {
  survey |>
    dplyr::filter(completer == "Completer") |>
    dplyr::pull(subject_id) |>
    unique()
}

# Vectorised isTRUE — treats NA as FALSE, which is what we want for a filter.
isTRUE_vec <- function(x) !is.na(x) & x

#' Does a data frame have a (non-NULL) column?
#'
#' @param df  A data frame or NULL.
#' @param col Column name (string).
#' @return TRUE if `df` is non-NULL and contains `col`.
has_col <- function(df, col) !is.null(df) && col %in% names(df)