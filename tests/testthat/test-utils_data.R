# ══════════════════════════════════════════════════════════════════════════════
# test-utils_data.R
# Unit tests for R/utils_data.R
# ══════════════════════════════════════════════════════════════════════════════

test_that("add_age_years computes age in decimal years", {
  df <- tibble::tibble(
    dob          = as.Date(c("1990-01-01", "2000-06-15")),
    consent_date = as.Date(c("2020-01-01", "2022-06-15"))
  )
  out <- add_age_years(df, dob_col = dob, ref_date_col = consent_date)

  expect_true("age_years" %in% names(out))
  expect_equal(out$age_years[1], 30.0)           # exactly 30 years
  expect_equal(out$age_years[2], 22.0)           # exactly 22 years
})

test_that("add_age_years respects the digits argument", {
  df <- tibble::tibble(
    dob          = as.Date("1985-03-15"),
    consent_date = as.Date("2023-07-20")
  )
  full  <- add_age_years(df, dob, consent_date, digits = NA)
  round2 <- add_age_years(df, dob, consent_date, digits = 2)

  expect_true(full$age_years != round(full$age_years, 1))   # has sub-year decimals
  expect_equal(round2$age_years, round(full$age_years, 2))
})

test_that("bin_age adds an age_group factor column", {
  survey <- make_mock_survey(20)
  breaks <- c(0, 18, 25, 35, 50, 65, Inf)
  labels <- c("<18", "18-24", "25-34", "35-49", "50-64", "65+")
  out    <- bin_age(survey, breaks = breaks, labels = labels)

  expect_true("age_group" %in% names(out))
  expect_s3_class(out$age_group, "factor")
  expect_equal(levels(out$age_group), labels)
  # All ages in mock data are 18-70, so no <18 expected
  expect_false(any(out$age_group == "<18", na.rm = TRUE))
})

test_that("resolve_strat returns NULL col for 'None'", {
  survey <- make_mock_survey(10)
  cfg    <- make_mock_config()
  res    <- resolve_strat(survey, "None", cfg)

  expect_null(res$col)
  expect_equal(nrow(res$data), nrow(survey))
})

test_that("resolve_strat bins age for 'age_years'", {
  survey <- make_mock_survey(20)
  cfg    <- make_mock_config()
  res    <- resolve_strat(survey, "age_years", cfg)

  expect_equal(res$col, "age_group")
  expect_true("age_group" %in% names(res$data))
})

test_that("resolve_strat passes through other column names unchanged", {
  survey <- make_mock_survey(20)
  cfg    <- make_mock_config()
  res    <- resolve_strat(survey, "sex", cfg)

  expect_equal(res$col, "sex")
  expect_equal(nrow(res$data), nrow(survey))
})

test_that("parse_redcap_choices returns a named character vector", {
  choice_str <- "1, Male | 2, Female | 3, Other"
  result     <- parse_redcap_choices(choice_str)

  expect_named(result)
  expect_equal(result[["1"]], "Male")
  expect_equal(result[["2"]], "Female")
  expect_equal(result[["3"]], "Other")
})

test_that("parse_redcap_choices handles single-choice strings", {
  result <- parse_redcap_choices("0, No")
  expect_equal(length(result), 1L)
  expect_equal(result[["0"]], "No")
})

test_that("recode_redcap_fields converts numeric codes to factors", {
  dict <- tibble::tibble(
    field_name                     = "colour",
    select_choices_or_calculations = "1, Red | 2, Blue | 3, Green"
  )
  df  <- tibble::tibble(colour = c(1L, 2L, 3L, 1L))
  out <- recode_redcap_fields(df, dict, "colour")

  expect_s3_class(out$colour, "factor")
  expect_equal(as.character(out$colour), c("Red", "Blue", "Green", "Red"))
  expect_equal(levels(out$colour), c("Red", "Blue", "Green"))
})

test_that("recode_redcap_fields warns when a field is missing and skips it gracefully", {
  dict <- tibble::tibble(
    field_name                     = "colour",
    select_choices_or_calculations = "1, Red | 2, Blue"
  )
  df <- tibble::tibble(colour = c(1L, 2L))
  expect_warning(
    recode_redcap_fields(df, dict, c("colour", "nonexistent")),
    "nonexistent"
  )
})

test_that("score_prime_threshold flags correctly", {
  df <- tibble::tibble(
    subject_id   = c("a", "b", "c", "d"),
    prime_sr_v2_1 = c(6L, 5L, 5L, 1L),   # a: any==6 → flag
    prime_sr_v2_4 = c(1L, 5L, 4L, 2L),   # b: 2×5 so far
    prime_sr_v2_5 = c(1L, 5L, 4L, 2L),   # b: 3×5 → flag; c: no flag; d: no flag
    prime_sr_v2_9 = c(1L, 1L, 1L, 1L),
    prime_sr_v2_11= c(1L, 1L, 1L, 1L)
  )
  prime_cols <- c("prime_sr_v2_1", "prime_sr_v2_4", "prime_sr_v2_5",
                  "prime_sr_v2_9", "prime_sr_v2_11")
  out <- score_prime_threshold(df, prime_cols)

  expect_equal(out$scale_name, rep("PRIME-SR Threshold", 4))
  expect_equal(out$score[out$subject_id == "a"], 1)  # flagged: has a 6
  expect_equal(out$score[out$subject_id == "b"], 1)  # flagged: three 5s
  expect_equal(out$score[out$subject_id == "c"], 0)  # not flagged
  expect_equal(out$score[out$subject_id == "d"], 0)  # not flagged
})

# ── completer column (derived in data_load.R, mirrored in helper.R) ───────────

test_that("make_mock_app_data adds completer column to survey", {
  app_data <- make_mock_app_data(n = 40, n_scored = 25)
  expect_true("completer" %in% names(app_data$survey))
  expect_s3_class(app_data$survey$completer, "factor")
  expect_setequal(levels(app_data$survey$completer), c("Completer", "Non-completer"))
})

test_that("completer column correctly identifies scored participants", {
  app_data   <- make_mock_app_data(n = 40, n_scored = 25)
  scored_ids <- unique(app_data$scored$subject_id)

  completers     <- app_data$survey |> dplyr::filter(completer == "Completer")
  non_completers <- app_data$survey |> dplyr::filter(completer == "Non-completer")

  # Every Completer should be in scored
  expect_true(all(completers$subject_id %in% scored_ids))
  # Every Non-completer should NOT be in scored
  expect_false(any(non_completers$subject_id %in% scored_ids))
  # Counts add up
  expect_equal(nrow(completers), 25)
  expect_equal(nrow(non_completers), 15)
})

test_that("resolve_strat works with completer as stratification variable", {
  app_data <- make_mock_app_data(n = 40, n_scored = 25)
  cfg      <- app_data$config

  result <- resolve_strat(app_data$survey, "completer", cfg)

  expect_equal(result$col, "completer")
  expect_true("completer" %in% names(result$data))
  expect_equal(nrow(result$data), 40)
})
