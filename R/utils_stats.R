# ══════════════════════════════════════════════════════════════════════════════
# utils_stats.R
# Statistical test helpers and formatters.
# Pure functions — no Shiny dependencies, fully testable.
# ══════════════════════════════════════════════════════════════════════════════

#' Convert a p-value to significance stars
#'
#' @param p Numeric p-value.
#' @return Character string: "***", "**", "*", or "ns".
sig_stars <- function(p) {
  case_when(
    p < 0.001 ~ "***",
    p < 0.01  ~ "**",
    p < 0.05  ~ "*",
    TRUE      ~ "ns"
  )
}

#' Format a p-value as a readable string
#'
#' @param p Numeric p-value.
#' @return `"<0.001"` for very small values; otherwise rounded to 3 decimals.
fmt_pvalue <- function(p) {
  case_when(p < 0.001 ~ "<0.001", TRUE ~ as.character(round(p, 3)))
}

#' Run group comparison tests across multiple scales
#'
#' Automatically selects Mann-Whitney U (2 groups) or
#' Kruskal-Wallis + Dunn post-hoc with Bonferroni correction (3+ groups).
#'
#' @param scored     Long tibble (subject_id, scale_name, score).
#' @param merged_df  Wide tibble containing the stratification column.
#' @param strat_var  Unquoted grouping column.
#' @param scales     Character vector of scale names to test (NULL = all).
#' @return A list with elements `omnibus` (tibble) and `posthoc` (tibble or NULL).
run_group_tests <- function(scored, merged_df, strat_var, scales = NULL) {
  strat_sym   <- ensym(strat_var)
  strat_label <- as_label(strat_sym)

  data <- scored |>
    (\(d) if (!is.null(scales)) filter(d, scale_name %in% scales) else d)() |>
    mutate(score = as.numeric(score)) |>
    left_join(
      select(merged_df, subject_id, {{ strat_sym }}), by = "subject_id"
    ) |>
    filter(!is.na({{ strat_sym }}), !is.na(score)) |>
    mutate(group = droplevels(as.factor({{ strat_sym }})))

  results <- unique(data$scale_name) |>
    map(~ {
      d      <- filter(data, scale_name == .x)
      groups <- levels(droplevels(d$group))
      if (length(groups) < 2) {
        warning("Skipping ", .x, ": fewer than 2 groups with data")
        return(NULL)
      }

      if (length(groups) == 2) {
        x <- filter(d, group == groups[1]) |> pull(score)
        y <- filter(d, group == groups[2]) |> pull(score)
        w <- suppressWarnings(wilcox.test(x, y))
        list(
          omnibus = tibble(
            scale_name = .x, test = "Mann-Whitney U",
            statistic  = round(w$statistic, 3),
            p_value    = round(w$p.value, 3),
            p_fmt      = fmt_pvalue(w$p.value),
            sig        = sig_stars(w$p.value),
            effect_r   = round(abs(qnorm(w$p.value / 2)) / sqrt(nrow(d)), 3)
          ),
          posthoc = NULL
        )
      } else {
        kw   <- kruskal.test(score ~ group, data = d)
        dunn <- dunnTest(score ~ group, data = d, method = "bonferroni")$res |>
          as_tibble() |>
          mutate(
            scale_name = .x,
            sig        = sig_stars(P.adj),
            across(c(Z, P.unadj, P.adj), ~ round(.x, 3))
          )
        list(
          omnibus = tibble(
            scale_name = .x, test = "Kruskal-Wallis",
            statistic  = round(kw$statistic, 3),
            df         = kw$parameter,
            p_value    = round(kw$p.value, 3),
            p_fmt      = fmt_pvalue(kw$p.value),
            sig        = sig_stars(kw$p.value)
          ),
          posthoc = dunn
        )
      }
    }) |>
    compact()

  list(
    omnibus = map_dfr(results, "omnibus"),
    posthoc = map_dfr(results, "posthoc")
  )
}

#' Format run_group_tests() output as styled flextables
#'
#' @param test_results List returned by `run_group_tests()`.
#' @param strat_label  Human-readable label for the grouping variable.
#' @return A list with elements `omnibus` (flextable) and optionally `posthoc`.
build_test_tables <- function(test_results, strat_label = "Group") {
  omnibus_ft <- test_results$omnibus |>
    rename(
      Scale = scale_name, Test = test, Statistic = statistic,
      `p-value` = p_fmt, Sig = sig
    ) |>
    select(-any_of("p_value")) |>
    flextable() |>
    set_caption(paste("Group comparisons by", strat_label)) |>
    bg(i = ~ Sig != "ns", bg = "#e8f5e9") |>
    align(j = "Scale", align = "left",   part = "all") |>
    align(j = -1,      align = "center", part = "all") |>
    theme_flextable()

  out <- list(omnibus = omnibus_ft)

  if (!is.null(test_results$posthoc) && nrow(test_results$posthoc) > 0) {
    out$posthoc <- test_results$posthoc |>
      rename(
        Scale = scale_name, `p (raw)` = P.unadj, `p (adj)` = P.adj, Sig = sig
      ) |>
      arrange(Scale, `p (adj)`) |>
      flextable() |>
      set_caption(paste("Dunn post-hoc (Bonferroni) by", strat_label)) |>
      merge_v(j = "Scale") |>
      valign(j = "Scale", valign = "top") |>
      bold(j = "Scale") |>
      bg(i = ~ Sig != "ns", bg = "#e8f5e9") |>
      align(j = c("Scale", "Comparison"), align = "left",   part = "all") |>
      align(j = -c(1, 2),                 align = "center", part = "all") |>
      theme_flextable()
  }
  out
}
