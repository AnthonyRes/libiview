# ══════════════════════════════════════════════════════════════════════════════
# test-utils_stats.R
# Unit tests for R/utils_stats.R
# ══════════════════════════════════════════════════════════════════════════════

# ── sig_stars ─────────────────────────────────────────────────────────────────

test_that("sig_stars returns correct symbols", {
  expect_equal(sig_stars(0.0001), "***")
  expect_equal(sig_stars(0.005),  "**")
  expect_equal(sig_stars(0.03),   "*")
  expect_equal(sig_stars(0.1),    "ns")
  expect_equal(sig_stars(1.0),    "ns")
})

test_that("sig_stars works on boundary values", {
  expect_equal(sig_stars(0.001), "**")   # 0.001 is NOT < 0.001
  expect_equal(sig_stars(0.05),  "ns")   # 0.05 is NOT < 0.05
})

test_that("sig_stars is vectorised", {
  p   <- c(0.0001, 0.005, 0.03, 0.5)
  out <- sig_stars(p)
  expect_equal(out, c("***", "**", "*", "ns"))
})

# ── fmt_pvalue ────────────────────────────────────────────────────────────────

test_that("fmt_pvalue returns '<0.001' for very small p", {
  expect_equal(fmt_pvalue(0.0001),  "<0.001")
  expect_equal(fmt_pvalue(0.00099), "<0.001")
})

test_that("fmt_pvalue rounds to 3 decimals otherwise", {
  expect_equal(fmt_pvalue(0.123456), "0.123")
  expect_equal(fmt_pvalue(0.5),      "0.5")
  expect_equal(fmt_pvalue(1.0),      "1")
})

# ── run_group_tests ───────────────────────────────────────────────────────────

test_that("run_group_tests returns omnibus tibble for 2-group comparison", {
  survey <- make_mock_survey(40)
  scored <- make_mock_scored(40)

  result <- run_group_tests(scored, survey, sex)

  expect_type(result, "list")
  expect_named(result, c("omnibus", "posthoc"))
  expect_s3_class(result$omnibus, "tbl_df")
  expect_true(all(c("scale_name", "test", "statistic", "p_fmt", "sig") %in%
                    names(result$omnibus)))
  # 2-group test → Mann-Whitney, posthoc should be empty
  expect_equal(unique(result$omnibus$test), "Mann-Whitney U")
  expect_equal(nrow(result$posthoc), 0L)
})

test_that("run_group_tests runs Kruskal-Wallis for 3+ groups", {
  survey <- make_mock_survey(60) |>
    dplyr::mutate(site = sample(c("A", "B", "C"), 60, replace = TRUE))
  scored <- make_mock_scored(60)

  result <- run_group_tests(scored, survey, site)

  expect_true(all(result$omnibus$test == "Kruskal-Wallis"))
  # Dunn post-hoc should have rows (3 groups → 3 pairs)
  expect_gt(nrow(result$posthoc), 0L)
  expect_true("Comparison" %in% names(result$posthoc))
})

test_that("run_group_tests respects the scales filter", {
  survey <- make_mock_survey(40)
  scored <- make_mock_scored(40)

  result <- run_group_tests(scored, survey, sex, scales = "GAD-7")

  expect_equal(nrow(result$omnibus), 1L)
  expect_equal(result$omnibus$scale_name, "GAD-7")
})

# ── build_test_tables ─────────────────────────────────────────────────────────

test_that("build_test_tables returns a list with an omnibus flextable", {
  survey  <- make_mock_survey(40)
  scored  <- make_mock_scored(40)
  results <- run_group_tests(scored, survey, sex)
  tables  <- build_test_tables(results, strat_label = "Sex")

  expect_type(tables, "list")
  expect_true("omnibus" %in% names(tables))
  expect_s3_class(tables$omnibus, "flextable")
})

test_that("build_test_tables includes posthoc only for 3+ groups", {
  survey2 <- make_mock_survey(40)
  scored2 <- make_mock_scored(40)
  res2    <- run_group_tests(scored2, survey2, sex)
  tbl2    <- build_test_tables(res2)
  expect_null(tbl2$posthoc)  # 2-group → no posthoc

  survey3 <- make_mock_survey(60) |>
    dplyr::mutate(grp = sample(c("X", "Y", "Z"), 60, replace = TRUE))
  scored3 <- make_mock_scored(60)
  res3    <- run_group_tests(scored3, survey3, grp)
  tbl3    <- build_test_tables(res3)
  expect_s3_class(tbl3$posthoc, "flextable")
})
