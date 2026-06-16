# ══════════════════════════════════════════════════════════════════════════════
# utils_tables.R
# flextable-building functions for demographic and psychometric summaries.
# Pure functions — no Shiny dependencies, fully testable.
# ══════════════════════════════════════════════════════════════════════════════


# ── Shared style ──────────────────────────────────────────────────────────────

#' Apply the standard PFNC header style to a flextable
theme_flextable <- function(ft) {
  ft |>
    bg(part    = "header", bg    = "#2E4057") |>
    color(part = "header", color = "white")   |>
    bold(part  = "header")                    |>
    autofit()
}


# ── Demographic tables ────────────────────────────────────────────────────────

#' Frequency flextable for a categorical variable, with optional stratification
#'
#' @param df        Data frame.
#' @param var       Categorical column (unquoted).
#' @param var_label Column header label.
#' @param strat_var Optional stratification column (unquoted).
#' @param add_total Add a bold "Total" row (default TRUE).
#' @return A flextable object.
build_freq_table <- function(df, var, var_label = NULL,
                              strat_var = NULL, add_total = TRUE) {
  var_sym   <- ensym(var)
  col_label <- var_label %||% as_label(var_sym)
  strat_quo <- enquo(strat_var)
  has_strat <- !quo_is_null(strat_quo)

  make_counts <- function(data) {
    data |>
      mutate(cat = replace_na(as.character({{ var_sym }}), "N/A")) |>
      count(cat, name = "N") |>
      mutate(`%` = round(N / sum(N) * 100, 1)) |>
      arrange(cat == "N/A", suppressWarnings(as.numeric(cat)), cat)
  }

  if (!has_strat) {
    counts <- make_counts(df)
    if (add_total)
      counts <- bind_rows(
        counts, tibble(cat = "Total", N = sum(counts$N), `%` = 100.0)
      )
    ft <- counts |>
      rename(Category = cat) |>
      flextable() |>
      set_header_labels(Category = col_label)
    if (add_total) {
      ft <- ft |>
        bold(i = nrow(counts)) |>
        bg(i = nrow(counts), bg = "#f0f0f0")
    }
    ft |>
      align(j = "Category", align = "left",   part = "all") |>
      align(j = -1,         align = "center", part = "all") |>
      theme_flextable()

  } else {
    strat_sym    <- ensym(strat_var)
    strat_levels <- df |> pull({{ strat_sym }}) |>
      na.omit() |> unique() |> sort()

    counts <- set_names(strat_levels) |>
      map(~ make_counts(filter(df, {{ strat_sym }} == .x)) |>
                   rename(
                     !!paste0(.x, "_N") := N,
                     !!paste0(.x, "_%") := `%`
                   )) |>
      reduce(full_join, by = "cat") |>
      mutate(across(where(is.numeric), ~ replace_na(.x, 0))) |>
      arrange(cat == "N/A", suppressWarnings(as.numeric(cat)), cat)

    if (add_total) {
      total_row <- map_dfc(strat_levels, ~ {
        n <- filter(df, {{ strat_sym }} == .x) |> nrow()
        tibble(!!paste0(.x, "_N") := n, !!paste0(.x, "_%") := 100.0)
      })
      counts <- bind_rows(counts, bind_cols(tibble(cat = "Total"), total_row))
    }

    strat_cols <- map(strat_levels, ~ c(paste0(.x, "_N"), paste0(.x, "_%"))) |>
      unlist()
    counts |>
      rename(Category = cat) |>
      select(Category, all_of(strat_cols)) |>
      flextable() |>
      set_header_labels(
        values = setNames(
          as.list(rep(c("N", "%"), length(strat_levels))), strat_cols
        )
      ) |>
      add_header_row(
        values     = c(col_label, as.character(strat_levels)),
        colwidths  = c(1, rep(2, length(strat_levels)))
      ) |>
      align(j = "Category", align = "left",   part = "all") |>
      align(j = -1,         align = "center", part = "all") |>
      theme_flextable()
  }
}

#' Baseline characteristics table using gtsummary
build_table1 <- function(df, vars = NULL, strat_var = NULL,
                          include_overall = TRUE, include_pvalues = FALSE,
                          title = NULL, footnote = NULL) {
  stopifnot(is.data.frame(df))
  strat_quo <- enquo(strat_var)
  has_strat <- !quo_is_null(strat_quo)
  data_sub  <- if (is.null(vars)) df else select(df, all_of(vars), {{ strat_var }})

  tbl <- if (has_strat) {
    tbl_summary(
      data_sub, by = {{ strat_var }}, missing_text = "—",
      statistic = list(
        all_continuous()  ~ "{mean} ({sd})",
        all_categorical() ~ "{n} ({p}%)"
      )
    )
  } else {
    tbl_summary(
      data_sub, missing_text = "—",
      statistic = list(
        all_continuous()  ~ "{mean} ({sd})",
        all_categorical() ~ "{n} ({p}%)"
      )
    )
  }
  if (has_strat && include_overall) tbl <- add_overall(tbl)
  if (include_pvalues)              tbl <- add_p(tbl)

  ft <- as_flex_table(tbl)
  if (!is.null(title))    ft <- set_caption(ft, title)
  if (!is.null(footnote)) ft <- add_footer_lines(ft, footnote)
  theme_flextable(ft)
}


# ── Psychometric tables ───────────────────────────────────────────────────────

#' Summary statistics table for scale scores, optionally stratified
build_psych_summary_table <- function(scored, merged_df = NULL,
                                       scales = NULL, strat_var = NULL) {
  strat_quo <- enquo(strat_var)
  has_strat <- !quo_is_null(strat_quo)

  data <- scored |>
    (\(d) if (!is.null(scales)) filter(d, scale_name %in% scales) else d)() |>
    mutate(score = as.numeric(score))

  if (has_strat) {
    strat_sym <- ensym(strat_var)
    data <- data |>
      left_join(
        select(merged_df, subject_id, {{ strat_sym }}), by = "subject_id"
      ) |>
      filter(!is.na({{ strat_sym }}))
  }

  group_cols <- if (has_strat)
    c("scale_name", as_label(ensym(strat_var)))
  else
    "scale_name"

  tbl <- data |>
    group_by(across(all_of(group_cols))) |>
    summarise(
      N      = sum(!is.na(score)),
      Mean   = round(mean(score, na.rm = TRUE),            2),
      SD     = round(sd(score, na.rm = TRUE),       2),
      Median = round(median(score, na.rm = TRUE),   2),
      IQR    = round(IQR(score, na.rm = TRUE),      2),
      Min    = round(min(score, na.rm = TRUE),              2),
      Max    = round(max(score, na.rm = TRUE),              2),
      .groups = "drop"
    ) |>
    rename(Scale = scale_name)

  scale_runs   <- rle(tbl$Scale)
  block_starts <- cumsum(c(1, head(scale_runs$lengths, -1)))

  ft <- tbl |>
    flextable() |>
    merge_v(j = "Scale") |>
    valign(j = "Scale", valign = "top") |>
    bold(j = "Scale") |>
    align(j = "Scale", align = "left",   part = "all") |>
    align(j = -1,      align = "center", part = "all")

  for (i in seq_along(block_starts)) {
    rows <- block_starts[i]:(block_starts[i] + scale_runs$lengths[i] - 1)
    if (i %% 2 == 0) ft <- bg(ft, i = rows, bg = "#f0f6fb")
  }
  theme_flextable(ft)
}

#' Frequency flextable for a single scale, with optional bins and stratification
build_scale_freq_table <- function(scored, scale, scale_bins = NULL,
                                    merged_df = NULL, strat_var = NULL) {
  strat_quo <- enquo(strat_var)
  has_strat <- !quo_is_null(strat_quo)

  data <- scored |>
    filter(scale_name == scale) |>
    mutate(score = as.numeric(score)) |>
    .apply_bins(scale, scale_bins)

  make_counts <- function(d) {
    d |>
      count(score_cat, name = "N") |>
      mutate(
        `%` = round(N / sum(N) * 100, 1),
        cat = as.character(score_cat)
      ) |>
      select(cat, N, `%`) |>
      arrange(
        cat == "N/A",
        suppressWarnings(as.numeric(cat)),
        match(cat, levels(d$score_cat))
      )
  }

  if (!has_strat) {
    counts <- make_counts(data)
    bind_rows(counts, tibble(cat = "Total", N = sum(counts$N), `%` = 100.0)) |>
      rename(Category = cat) |>
      flextable() |>
      set_caption(scale) |>
      bold(i = nrow(counts) + 1) |>
      bg(i = nrow(counts) + 1, bg = "#f0f0f0") |>
      align(j = "Category", align = "left",   part = "all") |>
      align(j = -1,         align = "center", part = "all") |>
      theme_flextable()

  } else {
    strat_sym    <- ensym(strat_var)
    data <- data |>
      left_join(
        select(merged_df, subject_id, {{ strat_sym }}), by = "subject_id"
      ) |>
      filter(!is.na({{ strat_sym }}))
    strat_levels <- data |> pull({{ strat_sym }}) |>
      na.omit() |> unique() |> sort()

    counts <- set_names(strat_levels) |>
      map(~ make_counts(filter(data, {{ strat_sym }} == .x)) |>
                   rename(
                     !!paste0(.x, "_N") := N,
                     !!paste0(.x, "_%") := `%`
                   )) |>
      reduce(full_join, by = "cat") |>
      mutate(across(where(is.numeric), ~ replace_na(.x, 0)))

    strat_cols <- map(strat_levels, ~ c(paste0(.x, "_N"), paste0(.x, "_%"))) |>
      unlist()
    counts |>
      rename(Category = cat) |>
      select(Category, all_of(strat_cols)) |>
      flextable() |>
      set_header_labels(
        values = setNames(
          as.list(rep(c("N", "%"), length(strat_levels))), strat_cols
        )
      ) |>
      add_header_row(
        values    = c(scale, as.character(strat_levels)),
        colwidths = c(1, rep(2, length(strat_levels)))
      ) |>
      align(j = "Category", align = "left",   part = "all") |>
      align(j = -1,         align = "center", part = "all") |>
      theme_flextable()
  }
}

#' Proportion + exact CI flextable for a binary scale, stratified by a demographic
build_binary_prop_table <- function(scored, merged_df, scale, strat_var,
                                     positive_label = "Flagged") {
  strat_sym   <- ensym(strat_var)
  strat_label <- as_label(strat_sym)
  safe_binom  <- possibly(
    ~ binom.test(.x, .y, conf.level = 0.95),
    otherwise = list(estimate = NA, conf.int = c(NA, NA), p.value = NA)
  )

  scored |>
    filter(scale_name == scale, !is.na(score)) |>
    mutate(score = as.numeric(score)) |>
    left_join(
      select(merged_df, subject_id, {{ strat_sym }}), by = "subject_id"
    ) |>
    filter(!is.na({{ strat_sym }})) |>
    group_by({{ strat_sym }}) |>
    summarise(N = n(), Flagged = sum(score == 1), .groups = "drop") |>
    mutate(
      binom    = map2(Flagged, N, safe_binom),
      `%`      = round(Flagged / N * 100, 1),
      CI_lo    = map_dbl(binom, ~ round(.x$conf.int[1] * 100, 1)),
      CI_hi    = map_dbl(binom, ~ round(.x$conf.int[2] * 100, 1)),
      `95% CI` = paste0(CI_lo, "-", CI_hi, "%"),
      p_value  = map_chr(binom, ~ fmt_pvalue(.x$p.value))
    ) |>
    select({{ strat_sym }}, N, Flagged, `%`, `95% CI`, p_value) |>
    rename(Group = {{ strat_sym }}, `p (exact)` = p_value) |>
    flextable() |>
    set_caption(
      paste0(scale, " - proportion ", positive_label, " by ", strat_label)
    ) |>
    add_footer_lines(
      "Exact binomial 95% CI. p-value tests H0: proportion = 0.5."
    ) |>
    bg(part = "footer", bg = "#f7f7f7") |>
    color(part = "footer", color = "grey40") |>
    align(j = "Group", align = "left",   part = "all") |>
    align(j = -1,      align = "center", part = "all") |>
    theme_flextable()
}
