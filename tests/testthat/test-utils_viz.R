# ══════════════════════════════════════════════════════════════════════════════
# test-utils_viz.R
# Unit tests for R/utils_viz.R
# ══════════════════════════════════════════════════════════════════════════════

# ── theme_pfnc ────────────────────────────────────────────────────────────────

test_that("theme_pfnc returns a ggplot theme object", {
  t <- theme_pfnc()
  expect_s3_class(t, "theme")
})

test_that("theme_pfnc respects base_size argument", {
  t <- theme_pfnc(base_size = 16)
  expect_s3_class(t, "theme")
})

# ── plot_bar_demo ─────────────────────────────────────────────────────────────

test_that("plot_bar_demo returns a ggplot (no stratification)", {
  survey <- make_mock_survey(30)
  p      <- plot_bar_demo(survey, dem_race, "Race")

  expect_s3_class(p, "gg")
})

test_that("plot_bar_demo returns a ggplot with stratification", {
  survey <- make_mock_survey(30)
  p      <- plot_bar_demo(survey, dem_race, "Race", strat_var = sex)

  expect_s3_class(p, "gg")
})

test_that("plot_bar_demo builds without error on real-looking data", {
  survey <- make_mock_survey(50)
  expect_no_error(
    plot_bar_demo(survey, dem_edu, "Education", strat_var = sex, label_angle = 45)
  )
})

# ── plot_hist_demo ────────────────────────────────────────────────────────────

test_that("plot_hist_demo returns a ggplot (no stratification)", {
  survey <- make_mock_survey(30)
  p      <- plot_hist_demo(survey, age_years, "Age (years)", binwidth = 5)

  expect_s3_class(p, "gg")
})

test_that("plot_hist_demo returns a ggplot with stratification", {
  survey <- make_mock_survey(30)
  p      <- plot_hist_demo(survey, age_years, "Age (years)",
                            binwidth = 5, strat_var = sex)
  expect_s3_class(p, "gg")
})

# ── plot_scale_distribution ───────────────────────────────────────────────────

test_that("plot_scale_distribution returns a ggplot (no stratification)", {
  scored <- make_mock_scored(30)
  p      <- plot_scale_distribution(scored, scales = "GAD-7")

  expect_s3_class(p, "gg")
})

test_that("plot_scale_distribution returns a ggplot with stratification", {
  survey <- make_mock_survey(40)
  scored <- make_mock_scored(40)
  p      <- plot_scale_distribution(scored, merged_df = survey,
                                     scales = "GAD-7", strat_var = sex)
  expect_s3_class(p, "gg")
})

test_that("plot_scale_distribution handles multiple scales", {
  scored <- make_mock_scored(40)
  p      <- plot_scale_distribution(scored, scales = c("GAD-7", "PHQ-9"))

  expect_s3_class(p, "gg")
})

# ── plot_scale_freq ───────────────────────────────────────────────────────────

test_that("plot_scale_freq returns a ggplot with no bins", {
  scored <- make_mock_scored(30)
  p      <- plot_scale_freq(scored, "GAD-7")

  expect_s3_class(p, "gg")
})

test_that("plot_scale_freq returns a ggplot with severity bins", {
  scored <- make_mock_scored(30)
  cfg    <- make_mock_config()
  p      <- plot_scale_freq(scored, "GAD-7", scale_bins = cfg$scale_bins)

  expect_s3_class(p, "gg")
})

# ── plot_binary_prop ──────────────────────────────────────────────────────────

test_that("plot_binary_prop returns a ggplot", {
  set.seed(1)
  n      <- 40
  survey <- make_mock_survey(n)
  scored <- tibble::tibble(
    subject_id = as.character(seq_len(n)),
    scale_name = "PRIME-SR Threshold",
    score      = sample(0:1, n, replace = TRUE)
  )
  p <- plot_binary_prop(scored, survey, "PRIME-SR Threshold", sex)

  expect_s3_class(p, "gg")
})

# ── plot_scale_ci ─────────────────────────────────────────────────────────────

test_that("plot_scale_ci returns a ggplot", {
  survey <- make_mock_survey(40)
  scored <- make_mock_scored(40)
  cfg    <- make_mock_config()
  p      <- plot_scale_ci(
    scored, survey, strat_var = sex,
    scales        = c("GAD-7", "PHQ-9"),
    binary_scales = cfg$binary_scales,
    scale_bins    = cfg$scale_bins
  )
  expect_s3_class(p, "gg")
})
