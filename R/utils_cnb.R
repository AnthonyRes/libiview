# ══════════════════════════════════════════════════════════════════════════════
# utils_cnb.R
# Computerized Neurocognitive Battery (CNB) pipeline helpers.
#
# Reshape wide z-score data into a tidy long frame, derive efficiency,
# summarise by an arbitrary grouping variable, and plot the
# Efficiency / Accuracy / Speed profile (cf. Gur et al., 2012).
#
# Column conventions in the source (wide) data:
#   <test>_z    accuracy z-score   (e.g. att_z)
#   <test>_s_z  speed    z-score   (e.g. att_s_z)
#   efficiency  = mean(accuracy_z, speed_z), derived here
#
# App-specific functions at the bottom:
#   build_cnb_summary_table()  — flextable for the module sidebar
#   plot_cnb_scale_scatter()   — scatter vs. a survey scale score
# ══════════════════════════════════════════════════════════════════════════════

# --- Okabe-Ito colourblind-safe qualitative palette ------------------------
palette_qualitative <- c(
  orange = "#E69F00", sky_blue = "#56B4E9", green = "#009E73",
  yellow = "#F0E442", blue = "#0072B2", vermillion = "#D55E00",
  purple = "#CC79A7", grey = "#999999", black = "#000000"
)

#' Discrete colour scale (Okabe-Ito)
scale_color_project <- function(...) {
  ggplot2::scale_color_manual(values = unname(palette_qualitative), ...)
}
#' Discrete fill scale (Okabe-Ito)
scale_fill_project <- function(...) {
  ggplot2::scale_fill_manual(values = unname(palette_qualitative), ...)
}

# --- Project theme ---------------------------------------------------------
#' Publication-quality theme built on theme_minimal()
theme_project <- function(base_size = 11, base_family = "") {
  theme_minimal(base_size = base_size, base_family = base_family) +
    theme(
      plot.title         = element_text(face = "bold", size = rel(1.15),
                                        margin = margin(b = 6)),
      plot.subtitle      = element_text(color = "grey30", margin = margin(b = 10)),
      plot.caption       = element_text(color = "grey40", size = rel(0.8),
                                        hjust = 0, margin = margin(t = 10)),
      axis.title         = element_text(color = "grey20"),
      axis.text          = element_text(color = "grey30"),
      panel.grid.major.x = element_blank(),
      panel.grid.minor   = element_blank(),
      panel.grid.major.y = element_line(color = "grey90", linewidth = 0.3),
      strip.text         = element_text(face = "bold", size = rel(0.95),
                                        margin = margin(t = 4, b = 4)),
      strip.background    = element_blank(),
      legend.position     = "top",
      legend.title        = element_text(face = "bold", size = rel(0.9)),
      legend.key.size     = unit(0.8, "lines"),
      plot.title.position = "plot",
      plot.caption.position = "plot",
      plot.margin         = margin(12, 12, 8, 12)
    )
}

#' Apply theme + labels (the single theming step every plot function ends with)
decorate_plot <- function(plot, title = NULL, subtitle = NULL, caption = NULL) {
  plot +
    labs(title = title, subtitle = subtitle, caption = caption) +
    theme_project()
}

# --- Saving ----------------------------------------------------------------
# --- Test / domain metadata -------------------------------------------------

#' CNB test-to-domain lookup
#'
#' Single source of truth mapping each test code to its neurobehavioral
#' domain, a display label, and x-axis ordering. Edit / extend this one
#' table to add tests, relabel, or reorder; everything downstream follows.
#'
#' @details Sensorimotor tests (sm, mot) are speed-only; they carry no
#'   accuracy measure and therefore no efficiency, which is why they appear
#'   only in the Speed panel of the profile plot.
#' @param domain_levels Order in which domains should sort. Defaults to the
#'   canonical CNB ordering.
#' @return A tibble with columns `test`, `domain` (ordered factor),
#'   `test_label`, `has_accuracy`, `display_order`. `has_accuracy` is FALSE
#'   for the speed-only sensorimotor tests.
cnb_test_metadata <- function(domain_levels = c(
                                "Executive-Control", "Episodic Memory",
                                "Complex Cognition", "Social Cognition",
                                "Sensorimotor")) {
  meta <- tibble::tribble(
    ~test,   ~domain,             ~test_label, ~has_accuracy,
    "abf",   "Executive-Control", "ABF",       TRUE,
    "att",   "Executive-Control", "ATT",       TRUE,
    "wm",    "Executive-Control", "WM",        TRUE,
    "vmem",  "Episodic Memory",   "VMEM",      TRUE,
    "fmem",  "Episodic Memory",   "FMEM",      TRUE,
    "smem",  "Episodic Memory",   "SMEM",      TRUE,
    "lan",   "Complex Cognition", "LAN",       TRUE,
    "nvr",   "Complex Cognition", "NVR",       TRUE,
    "spa",   "Complex Cognition", "SPA",       TRUE,
    "eid",   "Social Cognition",  "EID",       TRUE,
    "edi",   "Social Cognition",  "EDI",       TRUE,
    "adi",   "Social Cognition",  "ADI",       TRUE,
    "mot",   "Sensorimotor",      "MOT",       FALSE,
    "sm",    "Sensorimotor",      "SM",        FALSE
  )
  stopifnot(all(meta$domain %in% domain_levels))
  meta |>
    dplyr::mutate(
      domain        = factor(domain, levels = domain_levels),
      display_order = dplyr::row_number()
    )
}

#' Build the long mapping from (test, measure) to source column name
#'
#' Expands the metadata into one row per test x measure, attaching the
#' wide-data column each pair lives in. Only accuracy and speed are real
#' columns; efficiency is derived later.
#'
#' @param metadata A metadata tibble from `cnb_test_metadata()`.
#' @param accuracy_suffix,speed_suffix Column suffixes for the two raw
#'   measures. Defaults match the Penn CNB naming (`_z`, `_s_z`).
#' @return A tibble with columns `test`, `measure` ("accuracy"/"speed"),
#'   `column`.
cnb_measure_spec <- function(metadata,
                             accuracy_suffix = "_z",
                             speed_suffix    = "_s_z") {
  stopifnot(is.data.frame(metadata),
            all(c("test", "has_accuracy") %in% names(metadata)))
  dplyr::bind_rows(
    metadata |>
      dplyr::filter(has_accuracy) |>
      dplyr::transmute(test, measure = "accuracy",
                       column = paste0(test, accuracy_suffix)),
    dplyr::transmute(metadata, test, measure = "speed",
                     column = paste0(test, speed_suffix))
  )
}

# --- Reshape: wide -> tidy long, with derived efficiency --------------------

#' Reshape wide CNB z-scores into a tidy long frame with efficiency
#'
#' Pivots the per-test accuracy and speed z-score columns into long form,
#' derives per-test efficiency as the mean of accuracy and speed, and
#' attaches domain / label / order metadata. Any non-measure columns in
#' `data` (id, grouping variables, age, sex, ...) are carried through
#' unchanged so you can stratify on them downstream.
#'
#' @param data A wide data frame: one row per subject, one column per
#'   test x measure.
#' @param id Unquoted subject-identifier column (carried through; also used
#'   to detect duplicate rows).
#' @param metadata Metadata tibble; defaults to `cnb_test_metadata()`.
#' @param accuracy_suffix,speed_suffix Passed to `cnb_measure_spec()`.
#' @param warn_missing If TRUE (default), warn when expected measure columns
#'   are absent from `data` rather than failing.
#' @return A long tibble with columns: all carried-through columns, plus
#'   `domain`, `test`, `test_label` (ordered factor), `display_order`,
#'   `measure` (ordered factor efficiency < accuracy < speed), `value`.
#'   `value` is NA wherever the underlying score is missing; efficiency is
#'   NA whenever either accuracy or speed is missing (so speed-only tests
#'   have NA efficiency by construction).
tidy_cnb <- function(data,
                     id,
                     metadata        = cnb_test_metadata(),
                     accuracy_suffix = "_z",
                     speed_suffix    = "_s_z",
                     warn_missing    = TRUE) {
  stopifnot(is.data.frame(data))
  id_name <- rlang::as_name(rlang::enquo(id))
  stopifnot(id_name %in% names(data))

  spec <- cnb_measure_spec(metadata, accuracy_suffix, speed_suffix)

  missing_cols <- setdiff(spec$column, names(data))
  if (length(missing_cols) && warn_missing) {
    warning("Skipping measure columns not found in data: ",
            paste(missing_cols, collapse = ", "))
  }
  spec <- dplyr::filter(spec, column %in% names(data))
  if (nrow(spec) == 0L) stop("None of the expected measure columns are present in `data`.")

  measure_cols <- spec$column
  carry_cols   <- setdiff(names(data), measure_cols)

  long_raw <- data |>
    dplyr::select(dplyr::all_of(c(carry_cols, measure_cols))) |>
    tidyr::pivot_longer(
      dplyr::all_of(measure_cols),
      names_to  = "column",
      values_to = "value"
    ) |>
    dplyr::left_join(spec, by = "column") |>
    dplyr::select(-column)

  add_efficiency(long_raw, carry_cols) |>
    attach_test_metadata(metadata) |>
    order_measure_factor()
}

#' Derive efficiency as the per-(subject, test) mean of accuracy and speed
#'
#' @param long_raw Long frame with `test`, `measure` in {accuracy, speed},
#'   `value`, plus carried-through columns.
#' @param carry_cols Character vector of carried-through column names.
#' @return Long frame with `measure` now in {accuracy, speed, efficiency}.
#'   Efficiency is NA when either component is NA (na.rm = FALSE by design).
add_efficiency <- function(long_raw, carry_cols) {
  long_raw |>
    tidyr::pivot_wider(
      id_cols     = dplyr::all_of(c(carry_cols, "test")),
      names_from  = measure,
      values_from = value
    ) |>
    dplyr::mutate(efficiency = (accuracy + speed) / 2) |>
    tidyr::pivot_longer(
      dplyr::any_of(c("accuracy", "speed", "efficiency")),
      names_to  = "measure",
      values_to = "value"
    )
}

#' Attach domain / label / order columns by test code
#'
#' @param data Long frame containing a `test` column.
#' @param metadata Metadata tibble from `cnb_test_metadata()`.
#' @return The input with `domain`, `test_label`, `display_order` joined and
#'   `test_label` set to a factor ordered by `display_order`.
attach_test_metadata <- function(data, metadata) {
  ordered_labels <- metadata$test_label[order(metadata$display_order)]
  data |>
    dplyr::left_join(metadata, by = "test") |>
    dplyr::mutate(test_label = factor(test_label, levels = ordered_labels))
}

#' Set `measure` to an ordered factor: efficiency, accuracy, speed
#'
#' @param data Long frame containing a `measure` column.
#' @return The input with `measure` as an ordered factor.
order_measure_factor <- function(data) {
  dplyr::mutate(data,
    measure = factor(measure,
                     levels = c("efficiency", "accuracy", "speed"),
                     labels = c("Efficiency", "Accuracy", "Speed"))
  )
}

# --- Summarise by group -----------------------------------------------------

#' Group means (+/- SE) for the CNB profile
#'
#' Collapses the tidy long frame to one row per (group x measure x test),
#' reporting the mean, SE of the mean, the n used, and the missing count so
#' you can judge how trustworthy each point is.
#'
#' @param data_long Output of `tidy_cnb()`.
#' @param group Optional unquoted grouping column (e.g. `prs_group`, `sex`).
#'   When omitted, summarises the whole sample as a single profile.
#' @param na_rm Whether to drop NA values when computing the mean/SD.
#'   Defaults to FALSE per project NA policy; pass `na_rm = TRUE` explicitly
#'   at the call site to compute over available cases (the n / n_missing
#'   columns keep that decision transparent).
#' @return A tibble with the grouping column (if any), `domain`, `test`,
#'   `test_label`, `display_order`, `measure`, and `mean`, `se`, `n`,
#'   `n_missing`. `se` is NA when `n < 2`.
summarise_cnb <- function(data_long, group = NULL, na_rm = FALSE) {
  stopifnot(is.data.frame(data_long),
            all(c("test", "measure", "value") %in% names(data_long)))
  group_quo <- rlang::enquo(group)

  grouping <- c(
    if (!rlang::quo_is_null(group_quo)) rlang::as_name(group_quo),
    "domain", "test", "test_label", "display_order", "measure"
  )

  data_long |>
    dplyr::group_by(dplyr::across(dplyr::all_of(grouping))) |>
    dplyr::summarise(
      mean      = mean(value, na.rm = na_rm),
      sd        = stats::sd(value, na.rm = na_rm),
      n         = sum(!is.na(value)),
      n_missing = sum(is.na(value)),
      se        = dplyr::if_else(n > 1L, sd / sqrt(n), NA_real_),
      .groups   = "drop"
    ) |>
    dplyr::select(-sd) |>
    # Drop cells with no observations at all (e.g. accuracy/efficiency of the
    # speed-only sensorimotor tests). This is a structural absence, not a
    # silent drop of real missing data -- genuinely missing subject scores are
    # still counted in `n_missing` for cells that have any data.
    dplyr::filter(n > 0L) |>
    dplyr::mutate(test_label = droplevels(test_label)) |>
    dplyr::arrange(measure, display_order)
}

# --- Plot -------------------------------------------------------------------

#' CNB profile plot: mean (+/- SE) z-score per test, faceted by measure
#'
#' Reproduces the Efficiency / Accuracy / Speed profile: tests on the x-axis,
#' mean z-score on the y-axis, points joined by lines within each group, SE
#' error bars, faceted into one panel per measure. Free x scales mean the
#' Speed panel can carry the extra speed-only tests without padding the
#' others.
#'
#' @param summary Output of `summarise_cnb()` (must contain `mean`, `se`,
#'   `measure`, `test_label`).
#' @param color_by Optional unquoted grouping column to colour/connect by
#'   (the same column passed to `summarise_cnb()`). Omit for a single
#'   ungrouped profile.
#' @param dodge_width Horizontal dodge between groups. Default 0.4.
#' @param point_size,line_width,errorbar_width Cosmetic sizing.
#' @param zero_line Draw a dashed reference line at y = 0. Default TRUE.
#' @param title,subtitle,caption Optional annotations.
#' @return A ggplot object (not rendered).
plot_cnb_profile <- function(summary,
                             color_by       = NULL,
                             dodge_width    = 0.4,
                             point_size     = 1.8,
                             line_width     = 0.6,
                             errorbar_width = 0,
                             zero_line      = TRUE,
                             title          = NULL,
                             subtitle       = NULL,
                             caption        = NULL) {
  stopifnot(is.data.frame(summary),
            all(c("mean", "se", "measure", "test_label") %in% names(summary)))

  pos      <- ggplot2::position_dodge(width = dodge_width)
  color_q  <- rlang::enquo(color_by)
  grouped  <- !rlang::quo_is_null(color_q)

  p <- ggplot(summary, aes(x = test_label, y = mean))

  if (grouped) {
    p <- p + aes(color = {{ color_by }}, group = {{ color_by }})
  } else {
    p <- p + aes(group = 1)
  }

  if (isTRUE(zero_line)) {
    p <- p + geom_hline(yintercept = 0, linetype = "dashed",
                        color = "grey70", linewidth = 0.3)
  }

  p <- p +
    geom_line(position = pos, linewidth = line_width) +
    geom_errorbar(aes(ymin = mean - se, ymax = mean + se),
                  width = errorbar_width, position = pos, linewidth = line_width) +
    geom_point(position = pos, size = point_size) +
    facet_wrap(vars(measure), scales = "free_x", nrow = 1) +
    labs(x = "Cognitive Test", y = "Mean Z-Score")

  if (grouped) p <- p + scale_color_project()

  decorate_plot(p, title = title, subtitle = subtitle, caption = caption) +
    theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1))
}

# --- Convenience orchestrator ----------------------------------------------

#' One-call CNB profile: reshape -> summarise -> plot
#'
#' Thin wrapper composing `tidy_cnb()`, `summarise_cnb()`, and
#' `plot_cnb_profile()` for the common case. For anything non-standard,
#' call the three steps yourself so you can inspect the intermediate frames.
#'
#' @param data Wide CNB data frame.
#' @param id Unquoted subject id column.
#' @param group Optional unquoted grouping column for stratification.
#' @param na_rm Passed to `summarise_cnb()`. Default TRUE here because a
#'   group profile over many subjects is rarely useful with FALSE; n /
#'   n_missing are still available via `summarise_cnb()` if you want them.
#' @param metadata Metadata tibble; defaults to `cnb_test_metadata()`.
#' @param ... Passed to `plot_cnb_profile()` (title, dodge_width, ...).
#' @return A ggplot object.
plot_cnb_profile_from_wide <- function(data, id, group = NULL,
                                       na_rm    = TRUE,
                                       metadata = cnb_test_metadata(),
                                       ...) {
  long    <- tidy_cnb(data, {{ id }}, metadata = metadata)
  summary <- summarise_cnb(long, {{ group }}, na_rm = na_rm)
  plot_cnb_profile(summary, color_by = {{ group }}, ...)
}

# A comparison table for CNB profile stats, designed to slot into
# table_utils.R. Consumes the output of summarise_cnb() (one row per
# group x measure x test, with mean / se / n / n_missing) and renders one
# measure as a flextable: tests down the rows (grouped by domain), groups
# across the columns, each group showing Mean (SE) and N so the per-cell
# sample size is visible.
#
# Depends on table_utils.R helpers: theme_table(), fmt_num(), fmt_count(),
# fmt_na(), .annotate_ft(), .apply_col_widths().

# Columns summarise_cnb() always emits; anything else is the grouping column.
.cnb_summary_cols <- c("domain", "test", "test_label", "display_order",
                       "measure", "mean", "se", "n", "n_missing")

# Resolve the grouping column: explicit arg wins, else infer as the one
# column that isn't a standard summary column. NULL means ungrouped.
.cnb_group_col <- function(summary, group_col) {
  q <- rlang::enquo(group_col)
  if (!rlang::quo_is_null(q)) return(rlang::as_name(q))
  extra <- setdiff(names(summary), .cnb_summary_cols)
  if (length(extra) == 0L) return(NULL)
  if (length(extra) > 1L) {
    stop("Could not infer the grouping column (candidates: ",
         paste(extra, collapse = ", "), "). Pass `group_col` explicitly.",
         call. = FALSE)
  }
  extra
}

# Format a "mean (se)" cell. NA mean -> fmt_na(); missing SE (n < 2) ->
# mean only, no parenthetical. Vectorised.
.cnb_fmt_mean_se <- function(mean, se, digits = 2) {
  m <- fmt_num(mean, digits = digits)
  s <- fmt_num(se,   digits = digits)
  dplyr::case_when(
    is.na(mean) ~ fmt_na(),
    is.na(se)   ~ m,
    TRUE        ~ paste0(m, " (", s, ")")
  )
}

# Group levels in display order (factor levels, else first appearance).
.cnb_group_levels <- function(x) {
  if (is.factor(x)) levels(droplevels(x)) else unique(as.character(x))
}

#' CNB group-comparison table for one measure
#'
#' Renders the per-test means for a single measure (Efficiency, Accuracy, or
#' Speed) with one column block per group. Each block shows `Mean (SE)` and
#' `N`, so the sample size behind every cell is on the page — important when
#' groups are unbalanced or have item-level missingness. Tests are ordered by
#' the metadata display order and the domain label is merged vertically to
#' act as a row grouping.
#'
#' @param summary Output of `summarise_cnb()` (must contain `domain`,
#'   `test_label`, `display_order`, `measure`, `mean`, `se`, `n`; and
#'   `n_missing` if `show_missing = TRUE`).
#' @param measure Which measure to tabulate. One of "Efficiency" (default),
#'   "Accuracy", "Speed".
#' @param group_col Optional unquoted grouping column (the same one passed to
#'   `summarise_cnb()`). If omitted, it is inferred; pass it explicitly only
#'   when inference is ambiguous. NULL grouping yields a single Mean (SE) / N
#'   pair.
#' @param digits Decimal places for means and SEs. Default 2.
#' @param show_missing Add a per-group "Missing" column (the `n_missing`
#'   count). Default FALSE.
#' @param col_widths,page_width Passed to `.apply_col_widths()`. Default
#'   "fit_page_wide_first" / 6.5".
#' @param title,footnote Optional caption / footnote.
#' @return A themed flextable.
tbl_cnb_comparison <- function(summary,
                               measure      = c("Efficiency", "Accuracy", "Speed"),
                               group_col    = NULL,
                               digits       = 2,
                               show_missing = FALSE,
                               col_widths   = "fit_page_wide_first",
                               page_width   = 6.5,
                               title        = NULL,
                               footnote     = NULL) {
  stopifnot(is.data.frame(summary),
            all(c("domain", "test_label", "display_order",
                  "measure", "mean", "se", "n") %in% names(summary)))
  if (show_missing && !"n_missing" %in% names(summary)) {
    stop("`show_missing = TRUE` requires an `n_missing` column.", call. = FALSE)
  }
  measure_sel <- match.arg(measure)
  grp <- .cnb_group_col(summary, {{ group_col }})

  value_cols <- c(stat = "Mean (SE)", n_chr = "N")
  if (show_missing) value_cols <- c(value_cols, miss_chr = "Missing")

  dat <- summary |>
    dplyr::filter(as.character(measure) == measure_sel) |>
    dplyr::arrange(display_order) |>
    dplyr::mutate(
      stat     = .cnb_fmt_mean_se(mean, se, digits = digits),
      n_chr    = fmt_count(n),
      miss_chr = if (show_missing) fmt_count(n_missing) else NA_character_
    )
  if (nrow(dat) == 0L) {
    stop("No rows for measure '", measure_sel, "'. Available: ",
         paste(unique(as.character(summary$measure)), collapse = ", "),
         call. = FALSE)
  }

  if (is.null(grp)) {
    wide <- dat |>
      dplyr::select(domain, test_label, dplyr::all_of(names(value_cols)))
    ft <- flextable::flextable(wide)
    ft <- flextable::set_header_labels(ft,
            values = stats::setNames(
              as.list(c("Domain", "Test", unname(value_cols))),
              c("domain", "test_label", names(value_cols))))
  } else {
    grp_levels <- .cnb_group_levels(dat[[grp]])

    wide <- dat |>
      dplyr::select(domain, test_label, dplyr::all_of(grp),
                    dplyr::all_of(names(value_cols))) |>
      tidyr::pivot_wider(
        id_cols     = c(domain, test_label),
        names_from  = dplyr::all_of(grp),
        values_from = dplyr::all_of(names(value_cols)),
        names_sep   = "@@@"
      )

    # Interleave columns so each group's sub-columns sit together, in the
    # group's display order: g1(Mean (SE), N), g2(Mean (SE), N), ...
    ordered_keys <- as.vector(t(outer(grp_levels, names(value_cols),
                                       function(g, v) paste0(v, "@@@", g))))
    wide <- dplyr::select(wide, domain, test_label,
                          dplyr::all_of(ordered_keys))

    ft <- flextable::flextable(wide)

    # Bottom header: Domain / Test / repeated Mean (SE) / N labels.
    bottom <- stats::setNames(
      as.list(c("Domain", "Test", rep(unname(value_cols), length(grp_levels)))),
      c("domain", "test_label", ordered_keys))
    ft <- flextable::set_header_labels(ft, values = bottom)

    # Top header: group names spanning their sub-columns.
    ft <- flextable::add_header_row(ft,
            values    = c("", "", grp_levels),
            colwidths = c(1, 1, rep(length(value_cols), length(grp_levels))))
    ft <- flextable::align(ft, i = 1, align = "center", part = "header")
  }

  ft <- flextable::merge_v(ft, j = "domain")
  ft <- flextable::valign(ft, j = "domain", valign = "top", part = "body")
  ft <- .annotate_ft(ft, title = title, footnote = footnote)
  ft <- theme_table(ft)
  .apply_col_widths(ft, col_widths, page_width = page_width)
}

#' Build comparison tables for all three measures at once
#'
#' Convenience wrapper returning a named list of flextables (one per
#' measure), ready for `save_tables_to_docx()`.
#'
#' @param summary Output of `summarise_cnb()`.
#' @param ... Passed to `tbl_cnb_comparison()` (group_col, digits, ...).
#' @return Named list of flextables: Efficiency, Accuracy, Speed.
tbl_cnb_comparison_all <- function(summary, ...) {
  measures <- c("Efficiency", "Accuracy", "Speed")
  stats::setNames(
    lapply(measures, function(m) tbl_cnb_comparison(summary, measure = m, ...)),
    measures)
}


# --- App-facing helpers (used by mod_cnb.R) ---------------------------------

#' Simple flextable summary of CNB scores for one measure
#'
#' Consumes `summarise_cnb()` output and builds a readable flextable showing
#' Mean (SE) and N per test, optionally broken out by a stratification column.
#'
#' @param summary    Output of `summarise_cnb()`.
#' @param measure_sel Which measure to display ("Efficiency", "Accuracy", "Speed").
#' @param strat_col  Character column name used for stratification, or NULL.
#' @return A themed flextable.
build_cnb_summary_table <- function(summary, measure_sel = "Efficiency",
                                     strat_col = NULL) {
  dat <- summary |>
    dplyr::filter(as.character(measure) == measure_sel) |>
    dplyr::arrange(display_order) |>
    dplyr::mutate(
      stat  = dplyr::case_when(
        is.na(mean) ~ "—",
        is.na(se)   ~ sprintf("%.2f", mean),
        TRUE        ~ sprintf("%.2f (±%.2f)", mean, se)
      ),
      n_chr = as.character(n)
    )

  if (is.null(strat_col)) {
    dat |>
      dplyr::select(Domain = domain, Test = test_label,
                    `Mean (±SE)` = stat, N = n_chr) |>
      flextable::flextable() |>
      flextable::set_caption(paste("CNB", measure_sel)) |>
      flextable::merge_v(j = "Domain") |>
      flextable::valign(j = "Domain", valign = "top") |>
      flextable::bold(j = "Domain") |>
      flextable::align(j = "Domain", align = "left",   part = "all") |>
      flextable::align(j = -1,       align = "center", part = "all") |>
      theme_flextable()

  } else {
    grp_levels <- sort(unique(na.omit(as.character(dat[[strat_col]]))))

    # One chunk per group; join on (domain, test_label, display_order)
    wide <- purrr::map(grp_levels, function(g) {
      dat |>
        dplyr::filter(.data[[strat_col]] == g) |>
        dplyr::select(domain, test_label, display_order,
                      !!paste0(g, "_stat") := stat,
                      !!paste0(g, "_n")    := n_chr)
    }) |>
      purrr::reduce(dplyr::full_join,
                    by = c("domain", "test_label", "display_order")) |>
      dplyr::arrange(display_order)

    # Column order: g1_stat, g1_n, g2_stat, g2_n, ...
    stat_cols   <- paste0(grp_levels, "_stat")
    n_cols      <- paste0(grp_levels, "_n")
    interleaved <- as.vector(rbind(stat_cols, n_cols))
    wide        <- dplyr::select(wide, domain, test_label, dplyr::all_of(interleaved))

    ft <- flextable::flextable(wide) |>
      flextable::set_header_labels(
        values = c(
          list(domain = "Domain", test_label = "Test"),
          stats::setNames(
            as.list(rep(c("Mean (±SE)", "N"), length(grp_levels))),
            interleaved
          )
        )
      ) |>
      flextable::add_header_row(
        values    = c("", "", grp_levels),
        colwidths = c(1, 1, rep(2, length(grp_levels)))
      ) |>
      flextable::align(i = 1, align = "center", part = "header") |>
      flextable::set_caption(paste("CNB", measure_sel, "by", strat_col)) |>
      flextable::merge_v(j = "domain") |>
      flextable::valign(j = "domain", valign = "top") |>
      flextable::bold(j = "domain") |>
      flextable::align(j = "domain", align = "left",   part = "all") |>
      flextable::align(j = -1,       align = "center", part = "all")
    theme_flextable(ft)
  }
}


#' Scatter plot: per-participant CNB mean z-score vs. a survey scale score
#'
#' Collapses the tidy long frame to subject-level means for the selected
#' measure and domain, then joins to `scored` for the selected scale and
#' plots a scatter with a linear trend line.
#'
#' @param cnb_long   Output of `tidy_cnb()`.
#' @param scored     Long scored data frame with columns subject_id, scale_name, score.
#' @param sel_scale  Which scale to show on the y-axis (matched against scale_name).
#' @param measure_sel Which CNB measure to aggregate ("Efficiency", "Accuracy", "Speed").
#' @param domain_sel  "All" or one of the domain labels to restrict to.
#' @param strat_col  Column name (string) for colour/group, or NULL for no colour.
#' @param palette    Character vector of colours (used when strat_col is set).
#' @return A ggplot object.
plot_cnb_scale_scatter <- function(cnb_long, scored, sel_scale,
                                   measure_sel = "Efficiency",
                                   domain_sel  = "All",
                                   strat_col   = NULL,
                                   palette     = PALETTE) {
  # Subject-level mean for selected measure (and optional domain)
  subj_cnb <- cnb_long |>
    dplyr::filter(as.character(measure) == measure_sel) |>
    (\(d) if (domain_sel != "All")
           dplyr::filter(d, as.character(domain) == domain_sel) else d)() |>
    dplyr::group_by(subject_id) |>
    dplyr::summarise(cnb_mean = mean(value, na.rm = TRUE), .groups = "drop")

  # Matching scale scores
  scale_df <- scored |>
    dplyr::filter(scale_name == sel_scale) |>
    dplyr::select(subject_id, score) |>
    dplyr::mutate(score = as.numeric(score))

  pd <- dplyr::inner_join(subj_cnb, scale_df, by = "subject_id")

  if (nrow(pd) == 0)
    return(
      ggplot() + theme_void() +
        labs(title = paste0("No overlapping participants for CNB ", measure_sel,
                            " and ", sel_scale))
    )

  # Add stratification column if requested
  if (!is.null(strat_col) && strat_col %in% names(cnb_long)) {
    strat_vals <- dplyr::distinct(cnb_long, subject_id, .data[[strat_col]])
    pd <- dplyr::left_join(pd, strat_vals, by = "subject_id")
  }

  x_label <- paste0(
    "Mean ", measure_sel, " Z-Score",
    if (domain_sel != "All") paste0(" (", domain_sel, ")") else " (All Domains)"
  )

  p <- ggplot(pd, aes(x = cnb_mean, y = score))

  if (!is.null(strat_col) && strat_col %in% names(pd)) {
    p <- p +
      aes(color = .data[[strat_col]]) +
      scale_color_manual(values = palette, na.value = "grey70",
                         name = strat_col)
  }

  p +
    geom_point(alpha = 0.65, size = 2.5) +
    geom_smooth(method = "lm", se = TRUE, color = "grey40",
                linewidth = 0.8, formula = y ~ x) +
    labs(
      x        = x_label,
      y        = sel_scale,
      title    = paste0("CNB ", measure_sel, " vs. ", sel_scale),
      subtitle = if (domain_sel != "All")
                   paste0("Domain: ", domain_sel,
                          "  •  N = ", sum(!is.na(pd$cnb_mean) & !is.na(pd$score)))
                 else
                   paste0("All cognitive domains",
                          "  •  N = ", sum(!is.na(pd$cnb_mean) & !is.na(pd$score)))
    ) +
    theme_pfnc()
}


#' CNB summary flextable: Mean (95% CI) per test, optionally by strat group
#'
#' Renders one row per cognitive test (grouped by domain), one column set per
#' stratification group (or a single set when unstratified). Each cell shows
#' the group mean and approximate 95% CI derived from the standard error:
#' CI = mean ± z * SE, where z = qnorm(0.975) ≈ 1.96.
#'
#' @param summary    Output of `summarise_cnb()`.
#' @param measure_sel Which measure to show ("Efficiency", "Accuracy", "Speed").
#' @param strat_col  Character column name for stratification groups, or NULL.
#' @param ci_level   Confidence level (default 0.95).
#' @return A themed flextable.
build_cnb_table_ci <- function(summary, measure_sel = "Efficiency",
                                strat_col = NULL, ci_level = 0.95) {
  z_crit    <- stats::qnorm(1 - (1 - ci_level) / 2)
  ci_label  <- paste0("Mean (", round(ci_level * 100), "% CI)")

  dat <- summary |>
    dplyr::filter(as.character(measure) == measure_sel) |>
    dplyr::arrange(display_order) |>
    dplyr::mutate(
      ci_str = dplyr::case_when(
        is.na(mean)        ~ "—",
        is.na(se) | n < 2 ~ sprintf("%.2f", mean),
        TRUE               ~ sprintf("%.2f [%.2f, %.2f]",
                                     mean,
                                     mean - z_crit * se,
                                     mean + z_crit * se)
      ),
      n_chr = as.character(n)
    )

  if (is.null(strat_col)) {
    out <- dplyr::select(dat, Domain = domain, Test = test_label,
                         !!ci_label := ci_str, N = n_chr)
    ft <- flextable::flextable(out) |>
      flextable::set_caption(paste("CNB", measure_sel)) |>
      flextable::merge_v(j = "Domain") |>
      flextable::valign(j = "Domain", valign = "top") |>
      flextable::bold(j = "Domain") |>
      flextable::align(j = "Domain", align = "left",   part = "all") |>
      flextable::align(j = -1,       align = "center", part = "all") |>
      flextable::autofit()
    return(theme_flextable(ft))
  }

  grp_levels <- sort(unique(na.omit(as.character(dat[[strat_col]]))))

  wide <- purrr::map(grp_levels, function(g) {
    dat |>
      dplyr::filter(.data[[strat_col]] == g) |>
      dplyr::select(domain, test_label, display_order,
                    !!paste0(g, "_ci") := ci_str,
                    !!paste0(g, "_n")  := n_chr)
  }) |>
    purrr::reduce(dplyr::full_join,
                  by = c("domain", "test_label", "display_order")) |>
    dplyr::arrange(display_order)

  ci_cols     <- paste0(grp_levels, "_ci")
  n_cols      <- paste0(grp_levels, "_n")
  interleaved <- as.vector(rbind(ci_cols, n_cols))
  wide        <- dplyr::select(wide, domain, test_label,
                               dplyr::all_of(interleaved))

  ft <- flextable::flextable(wide) |>
    flextable::set_header_labels(
      values = c(
        list(domain = "Domain", test_label = "Test"),
        stats::setNames(
          as.list(rep(c(ci_label, "N"), length(grp_levels))),
          interleaved
        )
      )
    ) |>
    flextable::add_header_row(
      values    = c("", "", grp_levels),
      colwidths = c(1, 1, rep(2, length(grp_levels)))
    ) |>
    flextable::align(i = 1, align = "center", part = "header") |>
    flextable::set_caption(paste("CNB", measure_sel, "by", strat_col)) |>
    flextable::merge_v(j = "domain") |>
    flextable::valign(j = "domain", valign = "top") |>
    flextable::bold(j = "domain") |>
    flextable::align(j = "domain", align = "left",   part = "all") |>
    flextable::align(j = -1,       align = "center", part = "all") |>
    flextable::autofit()
  theme_flextable(ft)
}