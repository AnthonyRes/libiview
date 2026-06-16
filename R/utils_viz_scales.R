# ══════════════════════════════════════════════════════════════════════════════
# utils_viz_scales.R
# Plot helpers for psychometric scale scores.
# Pure functions — no Shiny dependencies.
#
# Depends on theme_pfnc(), .apply_bins(), .bin_annotations() from utils_viz.R.
# ══════════════════════════════════════════════════════════════════════════════


#' Frequency bar chart for one scale, with optional bins and stratification
#'
#' @param scored     Long scored tibble (subject_id, scale_name, score).
#' @param scale      Name of the scale to plot.
#' @param scale_bins Named list of bin definitions from config (optional).
#' @param merged_df  Survey tibble — required when strat_var is supplied.
#' @param strat_var  Stratification column in merged_df (unquoted, optional).
#' @return A ggplot object.
plot_scale_freq <- function(scored, scale, scale_bins = NULL,
                             merged_df = NULL, strat_var = NULL) {
  strat_quo <- enquo(strat_var)
  has_strat <- !quo_is_null(strat_quo)
  data      <- scored |>
    filter(scale_name == scale) |>
    mutate(score = as.numeric(score)) |>
    .apply_bins(scale, scale_bins)

  bar_width <- if (!is.null(scale_bins) && scale %in% names(scale_bins)) 0.55 else 0.7
  x_angle   <- if (!is.null(scale_bins) && scale %in% names(scale_bins)) 20   else 0
  x_hjust   <- if (x_angle > 0) 1 else 0.5
  x_label   <- if (!is.null(scale_bins) && scale %in% names(scale_bins)) "Category" else "Score"

  if (!has_strat) {
    freq <- data |>
      count(score_cat, name = "n") |>
      mutate(pct = n / sum(n) * 100)

    ggplot(freq, aes(x = score_cat, y = n)) +
      geom_col(fill = PALETTE[1], width = bar_width) +
      geom_text(
        aes(label = paste0("n=", n, "\n", round(pct, 1), "%")),
        vjust = -0.3, size = 3, colour = "grey25", fontface = "bold", lineheight = 1.2
      ) +
      scale_y_continuous(expand = expansion(mult = c(0, 0.2))) +
      labs(title = scale, x = x_label, y = "Frequency (n)") +
      theme_pfnc() +
      theme(axis.text.x = element_text(angle = x_angle, hjust = x_hjust))

  } else {
    strat_sym   <- ensym(strat_var)
    strat_label <- as_label(strat_sym)
    data <- data |>
      left_join(select(merged_df, subject_id, {{ strat_sym }}), by = "subject_id") |>
      filter(!is.na({{ strat_sym }}))
    n_strat <- n_distinct(data[[strat_label]])
    dodge   <- bar_width + 0.1

    freq <- data |>
      count(score_cat, {{ strat_sym }}, name = "n") |>
      group_by({{ strat_sym }}) |>
      mutate(pct = n / sum(n) * 100) |>
      ungroup()

    ggplot(freq, aes(x = score_cat, y = pct, fill = {{ strat_sym }})) +
      geom_col(position = position_dodge(dodge), width = bar_width) +
      geom_text(
        aes(label = paste0("n=", n, "\n", round(pct, 1), "%")),
        position = position_dodge(dodge), vjust = -0.3,
        size = 2.6, fontface = "bold", colour = "grey20", lineheight = 1.1
      ) +
      scale_fill_manual(values = PALETTE[seq_len(n_strat)]) +
      scale_y_continuous(
        expand = expansion(mult = c(0, 0.22)),
        labels = percent_format(scale = 1)
      ) +
      labs(
        title    = scale,
        subtitle = paste("by", str_to_title(strat_label)),
        x        = x_label, y = "% within group",
        fill     = str_to_title(strat_label)
      ) +
      theme_pfnc() +
      theme(
        legend.position = "top",
        axis.text.x     = element_text(angle = x_angle, hjust = x_hjust)
      )
  }
}


#' Violin + boxplot for scale scores, optionally stratified
#'
#' @param scored     Long scored tibble.
#' @param merged_df  Survey tibble — required when strat_var is supplied.
#' @param scales     Character vector of scale names to include (NULL = all).
#' @param strat_var  Stratification column in merged_df (unquoted, optional).
#' @param scale_bins Named list of bin definitions (used for annotation only).
#' @return A ggplot object.
plot_scale_distribution <- function(scored, merged_df = NULL,
                                     scales = NULL, strat_var = NULL,
                                     scale_bins = NULL) {
  strat_quo <- enquo(strat_var)
  has_strat <- !quo_is_null(strat_quo)
  data <- scored |>
    (\(d) if (!is.null(scales)) filter(d, scale_name %in% scales) else d)() |>
    mutate(score = as.numeric(score))

  if (has_strat) {
    strat_sym   <- ensym(strat_var)
    strat_label <- as_label(strat_sym)
    n_strat <- data |>
      left_join(select(merged_df, subject_id, {{ strat_sym }}), by = "subject_id") |>
      pull({{ strat_sym }}) |> na.omit() |> n_distinct()
    data <- data |>
      left_join(select(merged_df, subject_id, {{ strat_sym }}), by = "subject_id") |>
      filter(!is.na({{ strat_sym }}))

    ggplot(data, aes(x = {{ strat_sym }}, y = score, fill = {{ strat_sym }})) +
      geom_violin(alpha = 0.3, colour = NA, trim = TRUE) +
      geom_boxplot(width = 0.25, outlier.shape = NA, colour = "grey30", alpha = 0.8) +
      geom_jitter(aes(colour = {{ strat_sym }}), width = 0.1, alpha = 0.15, size = 0.8) +
      facet_wrap(~ scale_name, scales = "free_y") +
      scale_fill_manual(values   = PALETTE[seq_len(n_strat)]) +
      scale_colour_manual(values = PALETTE[seq_len(n_strat)]) +
      scale_x_discrete(labels = ~ str_wrap(.x, 10)) +
      labs(
        x      = NULL, y = "Score",
        fill   = str_to_title(strat_label),
        colour = str_to_title(strat_label)
      ) +
      theme_pfnc() +
      theme(legend.position = "top", axis.text.x = element_text(angle = 20, hjust = 1))

  } else {
    n_scales <- n_distinct(data$scale_name)
    ggplot(data, aes(x = scale_name, y = score, fill = scale_name)) +
      geom_violin(alpha = 0.3, colour = NA, trim = TRUE) +
      geom_boxplot(width = 0.25, outlier.shape = NA, colour = "grey30", alpha = 0.8) +
      geom_jitter(colour = PALETTE[1], width = 0.15, alpha = 0.15, size = 0.8) +
      scale_fill_manual(values = PALETTE[seq_len(n_scales)]) +
      labs(x = NULL, y = "Score") +
      theme_pfnc() +
      theme(legend.position = "none", axis.text.x = element_text(angle = 20, hjust = 1))
  }
}


#' Proportion dot-plot for a binary scale, stratified by a demographic
#'
#' @param scored         Long scored tibble.
#' @param merged_df      Survey tibble.
#' @param scale          Name of the binary scale.
#' @param strat_var      Stratification column in merged_df (unquoted).
#' @param min_n          Minimum group size to display (default 5).
#' @param positive_label Label for the "positive" outcome (default "Flagged").
#' @return A ggplot object.
plot_binary_prop <- function(scored, merged_df, scale, strat_var,
                              min_n = 5, positive_label = "Flagged") {
  strat_sym   <- ensym(strat_var)
  strat_label <- as_label(strat_sym)
  safe_binom  <- possibly(
    ~ binom.test(.x, .y, conf.level = 0.95)$conf.int,
    otherwise = c(NA_real_, NA_real_)
  )

  pd <- scored |>
    filter(scale_name == scale, !is.na(score)) |>
    mutate(score = as.numeric(score)) |>
    left_join(select(merged_df, subject_id, {{ strat_sym }}), by = "subject_id") |>
    filter(!is.na({{ strat_sym }})) |>
    group_by({{ strat_sym }}) |>
    summarise(N = n(), flagged = sum(score == 1), .groups = "drop") |>
    filter(N >= min_n) |>
    mutate(
      prop  = flagged / N,
      ci    = map2(flagged, N, safe_binom),
      CI_lo = map_dbl(ci, 1),
      CI_hi = map_dbl(ci, 2),
      label = paste0(flagged, "/", N, "\n", round(prop * 100, 1), "%")
    )

  ggplot(pd, aes(x = prop, y = {{ strat_sym }}, colour = {{ strat_sym }})) +
    geom_vline(xintercept = 0.5, linetype = "dashed", colour = "grey70") +
    geom_pointrange(aes(xmin = CI_lo, xmax = CI_hi), size = 0.9, linewidth = 1.1) +
    geom_text(aes(label = label), nudge_y = 0.35, size = 3.2, fontface = "bold",
              lineheight = 1.2) +
    scale_x_continuous(
      limits = c(0, 1), labels = percent_format(accuracy = 1),
      breaks = seq(0, 1, 0.25)
    ) +
    scale_colour_manual(values = PALETTE[seq_len(nrow(pd))]) +
    labs(
      title    = paste0(scale, " — proportion ", positive_label),
      subtitle = paste0("Stratified by ", str_to_title(strat_label)),
      x        = paste0("Proportion ", positive_label), y = NULL,
      caption  = paste0("Exact binomial 95% CI. Groups with n<", min_n, " excluded.")
    ) +
    theme_pfnc() +
    theme(
      legend.position    = "none",
      panel.grid.major.y = element_line(colour = "grey92"),
      panel.grid.major.x = element_line(colour = "grey92")
    )
}


#' Mean + 95% CI plot, stratified by a demographic, with optional threshold lines
#'
#' @param scored        Long scored tibble.
#' @param merged_df     Survey tibble.
#' @param strat_var     Stratification column (unquoted).
#' @param scales        Character vector of scale names to include (NULL = all).
#' @param binary_scales Names of binary scales (proportion CIs instead of mean CIs).
#' @param scale_bins    Named list of bin definitions for threshold annotation.
#' @param min_n         Minimum group size to display (default 5).
#' @return A ggplot object.
plot_scale_ci <- function(scored, merged_df, strat_var, scales = NULL,
                           binary_scales = "PRIME-SR Threshold",
                           scale_bins = NULL, min_n = 5) {
  strat_sym   <- ensym(strat_var)
  strat_label <- as_label(strat_sym)
  safe_binom  <- possibly(
    ~ binom.test(.x, .y, conf.level = 0.95)$conf.int,
    otherwise = c(NA_real_, NA_real_)
  )

  data <- scored |>
    (\(d) if (!is.null(scales)) filter(d, scale_name %in% scales) else d)() |>
    mutate(score = as.numeric(score)) |>
    left_join(select(merged_df, subject_id, {{ strat_sym }}), by = "subject_id") |>
    filter(!is.na({{ strat_sym }}))

  n_strat <- n_distinct(data[[strat_label]])

  continuous <- data |>
    filter(!scale_name %in% binary_scales) |>
    group_by(scale_name, {{ strat_sym }}) |>
    summarise(
      N        = n(),
      estimate = mean(score, na.rm = TRUE),
      SE       = sd(score, na.rm = TRUE) / sqrt(N),
      CI_lo    = estimate - 1.96 * SE,
      CI_hi    = estimate + 1.96 * SE,
      .groups  = "drop"
    )

  binary <- data |>
    filter(scale_name %in% binary_scales) |>
    group_by(scale_name, {{ strat_sym }}) |>
    summarise(N = n(), flagged = sum(score == 1), .groups = "drop") |>
    mutate(
      ci       = map2(flagged, N, safe_binom),
      estimate = flagged / N,
      CI_lo    = map_dbl(ci, 1),
      CI_hi    = map_dbl(ci, 2)
    ) |>
    select(-ci, -flagged)

  plot_data <- bind_rows(continuous, binary) |> filter(N >= min_n)

  threshold_lines <- if (!is.null(scale_bins)) {
    map_dfr(names(scale_bins), ~ {
      b    <- scale_bins[[.x]]
      cuts <- b$breaks[is.finite(b$breaks)]
      if (length(cuts) == 0) return(NULL)
      tibble(scale_name = .x, yintercept = cuts, label = head(b$labels, length(cuts)))
    }) |> filter(scale_name %in% plot_data$scale_name)
  } else NULL

  caption_txt <- paste0(
    "Continuous: mean ± 95% CI.  Binary: proportion ± exact 95% CI.  ",
    "Groups with n<", min_n, " excluded.",
    if (!is.null(threshold_lines)) "  Dashed lines = severity thresholds." else ""
  )

  p <- ggplot(plot_data, aes(x = {{ strat_sym }}, y = estimate, colour = {{ strat_sym }})) +
    geom_pointrange(aes(ymin = CI_lo, ymax = CI_hi), size = 0.6, linewidth = 0.8) +
    geom_text(aes(label = paste0("n=", N)), vjust = -1, size = 2.8, colour = "grey40") +
    facet_wrap(~ scale_name, scales = "free_y") +
    scale_colour_manual(values = PALETTE[seq_len(n_strat)]) +
    scale_x_discrete(labels = ~ str_wrap(.x, 10)) +
    labs(
      title   = paste("Scale Scores by", str_to_title(strat_label)),
      x = NULL, y = "Estimate", colour = NULL,
      caption = caption_txt
    ) +
    theme_pfnc(base_size = 12) +
    theme(legend.position = "none", axis.text.x = element_text(angle = 20, hjust = 1))

  if (!is.null(threshold_lines) && nrow(threshold_lines) > 0) {
    p <- p +
      geom_hline(
        data = threshold_lines, aes(yintercept = yintercept),
        linetype = "dashed", colour = "grey60", linewidth = 0.4, inherit.aes = FALSE
      ) +
      geom_text(
        data = threshold_lines, aes(x = -Inf, y = yintercept, label = label),
        hjust = -0.1, vjust = -0.4, size = 2.5, colour = "grey40",
        fontface = "italic", inherit.aes = FALSE
      )
  }
  p
}
