# ══════════════════════════════════════════════════════════════════════════════
# utils_viz.R
# ggplot2 theme and demographic / continuous-variable plot helpers.
# Pure functions — no Shiny dependencies.
#
# See utils_viz_scales.R for psychometric scale plots.
# ══════════════════════════════════════════════════════════════════════════════


# ── Theme ─────────────────────────────────────────────────────────────────────

#' Project-wide ggplot2 theme (also used by utils_viz_scales.R)
theme_pfnc <- function(base_size = 13) {
  theme_minimal(base_size = base_size) +
    theme(
      panel.grid.major.x = element_blank(),
      panel.grid.minor   = element_blank(),
      axis.line          = element_line(colour = "grey50"),
      plot.title         = element_text(face = "bold",  hjust = 0.5),
      plot.subtitle      = element_text(hjust = 0.5,    colour = "grey40"),
      plot.caption       = element_text(colour = "grey50", size = 9),
      axis.title         = element_text(face = "bold"),
      axis.text          = element_text(colour = "grey30"),
      strip.text         = element_text(face = "bold"),
      legend.title       = element_text(face = "bold")
    )
}


# ── Internal helpers (shared with utils_viz_scales.R) ─────────────────────────

.apply_bins <- function(data, scale, scale_bins = NULL) {
  if (!is.null(scale_bins) && scale %in% names(scale_bins)) {
    b <- scale_bins[[scale]]
    data |> mutate(
      score_cat = cut(score, breaks = b$breaks, labels = b$labels,
                      right = TRUE, ordered_result = TRUE)
    )
  } else {
    data |> mutate(score_cat = factor(score))
  }
}

.bin_annotations <- function(scale, scale_bins) {
  if (is.null(scale_bins) || !scale %in% names(scale_bins)) return(list())
  b    <- scale_bins[[scale]]
  cuts <- b$breaks[is.finite(b$breaks)]
  list(
    map(cuts, ~ geom_hline(
      yintercept = .x, linetype = "dashed", colour = "grey60", linewidth = 0.4
    )),
    map2(cuts, head(b$labels, -1), ~ annotate(
      "text", x = -Inf, y = .x, label = .y,
      hjust = -0.1, vjust = -0.4, size = 2.8, colour = "grey40", fontface = "italic"
    )),
    annotate(
      "text", x = -Inf, y = Inf, label = tail(b$labels, 1),
      hjust = -0.1, vjust = 1.4, size = 2.8, colour = "grey40", fontface = "italic"
    )
  )
}


# ── Demographic plots ─────────────────────────────────────────────────────────

#' Bar chart for a categorical variable, optionally stratified
#'
#' @param df          Data frame.
#' @param var         Categorical column (unquoted).
#' @param var_label   Title / x-axis label for the column.
#' @param strat_var   Optional stratification column (unquoted).
#' @param label_angle Angle for x-axis text (default 30).
#' @return A ggplot object.
plot_bar_demo <- function(df, var, var_label = NULL,
                           strat_var = NULL, label_angle = 30) {
  var_sym   <- ensym(var)
  col_label <- var_label %||% as_label(var_sym)
  strat_quo <- enquo(strat_var)
  has_strat <- !quo_is_null(strat_quo)

  if (!has_strat) {
    pd <- df |>
      # filter(!is.na({{ var_sym }})) |>
      count({{ var_sym }}, name = "n") |>
      mutate(pct = n / sum(n) * 100)

    p <- ggplot(pd, aes(x = {{ var_sym }}, y = n)) +
      geom_col(fill = PALETTE[1], width = 0.65) +
      geom_text(
        aes(label = paste0("n=", n, "\n", round(pct, 1), "%")),
        vjust = -0.3, size = 3.2, fontface = "bold",
        colour = "grey25", lineheight = 1.2
      ) +
      scale_y_continuous(expand = expansion(mult = c(0, 0.2))) +
      labs(title = col_label, x = NULL, y = "Count (n)")

  } else {
    strat_sym   <- ensym(strat_var)
    strat_label <- as_label(strat_sym)
    n_strat     <- n_distinct(na.omit(df[[strat_label]]))

    pd <- df |>
      # filter(!is.na({{ var_sym }}), !is.na({{ strat_sym }})) |>
      count({{ var_sym }}, {{ strat_sym }}, name = "n") |>
      group_by({{ strat_sym }}) |>
      mutate(pct = n / sum(n) * 100) |>
      ungroup()

    p <- ggplot(pd, aes(x = {{ var_sym }}, y = pct, fill = {{ strat_sym }})) +
      geom_col(position = position_dodge(0.75), width = 0.65) +
      geom_text(
        aes(label = paste0("n=", n, "\n", round(pct, 1), "%")),
        position = position_dodge(0.75), vjust = -0.3,
        size = 3, fontface = "bold", colour = "grey20", lineheight = 1.2
      ) +
      scale_fill_manual(values = PALETTE[seq_len(n_strat)]) +
      scale_y_continuous(
        expand = expansion(mult = c(0, 0.2)),
        labels = percent_format(scale = 1)
      ) +
      labs(
        title = col_label, x = NULL, y = "Percentage (%)",
        fill  = str_to_title(strat_label)
      )
  }

  p +
    scale_x_discrete(labels = ~ str_wrap(.x, 12)) +
    theme_pfnc() +
    theme(
      legend.position = "top",
      axis.text.x     = element_text(
        angle = label_angle, hjust = if (label_angle > 0) 1 else 0.5
      )
    )
}


#' Histogram + density for a continuous variable, optionally stratified
#'
#' @param df        Data frame.
#' @param var       Continuous column (unquoted).
#' @param var_label Title / axis label.
#' @param binwidth  Histogram bin width.
#' @param strat_var Optional stratification column (unquoted).
#' @return A ggplot object.
plot_hist_demo <- function(df, var, var_label = NULL,
                            binwidth = 5, strat_var = NULL) {
  var_sym   <- ensym(var)
  col_label <- var_label %||% as_label(var_sym)
  strat_quo <- enquo(strat_var)
  has_strat <- !quo_is_null(strat_quo)
  data      <- df |> filter(!is.na({{ var_sym }}))
  col       <- as_label(var_sym)

  stats_lbl <- paste0(
    "N=",      nrow(data),                           "\n",
    "Mean=",   round(mean(data[[col]],   na.rm = TRUE), 1), "\n",
    "SD=",     round(sd(data[[col]],     na.rm = TRUE), 1), "\n",
    "Median=", round(median(data[[col]], na.rm = TRUE), 1)
  )

  if (!has_strat) {
    ggplot(data, aes(x = {{ var_sym }})) +
      geom_histogram(
        binwidth = binwidth, fill = PALETTE[1], colour = "white", linewidth = 0.3
      ) +
      annotate(
        "text", x = Inf, y = Inf, label = stats_lbl,
        hjust = 1.1, vjust = 1.2, size = 3.5, colour = "grey30",
        family = "mono", lineheight = 1.4
      ) +
      scale_x_continuous(breaks = pretty_breaks(10)) +
      scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
      labs(title = col_label, x = col_label, y = "Count") +
      theme_pfnc()

  } else {
    strat_sym   <- ensym(strat_var)
    strat_label <- as_label(strat_sym)
    n_strat     <- n_distinct(na.omit(data[[strat_label]]))

    ggplot(
        data |> filter(!is.na({{ strat_sym }})),
        aes(x = {{ var_sym }}, fill = {{ strat_sym }})
      ) +
      geom_histogram(
        binwidth = binwidth, position = "identity",
        alpha = 0.55, colour = "white", linewidth = 0.3
      ) +
      scale_fill_manual(values = PALETTE[seq_len(n_strat)]) +
      scale_x_continuous(breaks = pretty_breaks(10)) +
      scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
      labs(
        title = col_label, x = col_label, y = "Count",
        fill  = str_to_title(strat_label)
      ) +
      theme_pfnc() +
      theme(legend.position = "top")
  }
}
