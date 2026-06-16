# ══════════════════════════════════════════════════════════════════════════════
# test-utils_tables.R
# Unit tests for R/utils_tables.R
# ══════════════════════════════════════════════════════════════════════════════

# ── build_freq_table ──────────────────────────────────────────────────────────

test_that("build_freq_table returns a flextable for an unstratified variable", {
  survey <- make_mock_survey(30)
  ft     <- build_freq_table(survey, dem_race, "Race")

  expect_s3_class(ft, "flextable")
  # N columns: Category, N, %
  expect_equal(ncol(ft$body$dataset), 3L)
  # Last row should be the Total row
  last_cat <- tail(ft$body$dataset$Category, 1)
  expect_equal(last_cat, "Total")
})

test_that("build_freq_table returns a flextable for a stratified variable", {
  survey <- make_mock_survey(40)
  ft     <- build_freq_table(survey, dem_race, "Race", strat_var = sex)

  expect_s3_class(ft, "flextable")
  # Stratified output has Category + 2 cols (N, %) per level of sex
  expect_gt(ncol(ft$body$dataset), 3L)
})

test_that("build_freq_table add_total = FALSE omits the Total row", {
  survey <- make_mock_survey(20)
  ft     <- build_freq_table(survey, dem_race, add_total = FALSE)

  last_cat <- tail(ft$body$dataset$Category, 1)
  expect_false(last_cat == "Total")
})

test_that("build_freq_table N column sums match sample size (unstratified)", {
  survey <- make_mock_survey(30)
  ft     <- build_freq_table(survey, dem_race, add_total = FALSE)
  expect_equal(sum(ft$body$dataset$N), 30L)
})

# ── build_psych_summary_table ─────────────────────────────────────────────────

test_that("build_psych_summary_table returns a flextable", {
  scored <- make_mock_scored(30)
  ft     <- build_psych_summary_table(scored, scales = "GAD-7")

  expect_s3_class(ft, "flextable")
  expect_true("Scale" %in% names(ft$body$dataset))
  expect_true("Mean"  %in% names(ft$body$dataset))
})

test_that("build_psych_summary_table includes all requested scales", {
  scored <- make_mock_scored(30)
  ft     <- build_psych_summary_table(scored, scales = c("GAD-7", "PHQ-9"))
  scales_in_table <- unique(ft$body$dataset$Scale)
  expect_setequal(scales_in_table, c("GAD-7", "PHQ-9"))
})

test_that("build_psych_summary_table handles stratification", {
  survey <- make_mock_survey(40)
  scored <- make_mock_scored(40)
  ft     <- build_psych_summary_table(scored, merged_df = survey,
                                       scales = "GAD-7", strat_var = sex)

  expect_s3_class(ft, "flextable")
  expect_true("sex" %in% names(ft$body$dataset))
})

# ── build_scale_freq_table ────────────────────────────────────────────────────

test_that("build_scale_freq_table returns a flextable", {
  scored <- make_mock_scored(30)
  cfg    <- make_mock_config()
  ft     <- build_scale_freq_table(scored, "GAD-7", scale_bins = cfg$scale_bins)

  expect_s3_class(ft, "flextable")
})

test_that("build_scale_freq_table N column sums to sample size", {
  scored <- make_mock_scored(30)
  cfg    <- make_mock_config()
  ft     <- build_scale_freq_table(scored, "GAD-7", scale_bins = cfg$scale_bins)
  # Exclude the Total row from the sum check
  data_rows <- ft$body$dataset[ft$body$dataset$Category != "Total", ]
  expect_equal(sum(data_rows$N), 30L)
})

# ── build_binary_prop_table ───────────────────────────────────────────────────

test_that("build_binary_prop_table returns a flextable", {
  set.seed(1)
  n      <- 40
  survey <- make_mock_survey(n)
  scored <- tibble::tibble(
    subject_id = as.character(seq_len(n)),
    scale_name = "PRIME-SR Threshold",
    score      = sample(0:1, n, replace = TRUE)
  )

  ft <- build_binary_prop_table(scored, survey, "PRIME-SR Threshold", sex)

  expect_s3_class(ft, "flextable")
  expect_true("Group" %in% names(ft$body$dataset))
  expect_true("95% CI" %in% names(ft$body$dataset))
})
