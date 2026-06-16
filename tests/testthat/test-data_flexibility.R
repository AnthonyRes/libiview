# ══════════════════════════════════════════════════════════════════════════════
# test-data_flexibility.R
# Tests for the pluggable-loader / graceful-degradation framework:
#   • has_data() availability logic
#   • load_demo_data() returns the data contract
#   • mod_filter adapts when sex / completer / scored are absent
# ══════════════════════════════════════════════════════════════════════════════

r_dir <- if (dir.exists("R")) "R" else "../../R"
source(file.path(r_dir, "data_load.R"))
source(file.path(r_dir, "mod_filter.R"))

extdata_dir <- if (dir.exists("inst/extdata")) "inst/extdata" else "../../inst/extdata"
demo_paths  <- list(
  survey = file.path(extdata_dir, "demo_survey.csv"),
  scored = file.path(extdata_dir, "demo_scored.csv"),
  cnb    = file.path(extdata_dir, "demo_cnb.csv")
)

# ── has_data() ────────────────────────────────────────────────────────────────

test_that("has_data() detects present, NULL, and empty datasets", {
  ad <- list(
    survey = data.frame(subject_id = 1:3),
    scored = NULL,
    cnb    = data.frame()
  )
  expect_true(has_data(ad, "survey"))
  expect_false(has_data(ad, "scored"))            # NULL
  expect_false(has_data(ad, "cnb"))               # 0 rows
  expect_false(has_data(ad, c("survey", "scored")))
  expect_true(has_data(ad, character(0)))         # no requirement → always TRUE
})

# ── load_demo_data() ──────────────────────────────────────────────────────────

test_that("load_demo_data() returns the full contract", {
  skip_if_not(file.exists(demo_paths$survey), "synthetic demo data not generated")
  d <- load_demo_data(demo_paths)

  expect_s3_class(d$survey, "data.frame")
  expect_true(all(c("subject_id", "age_years", "sex", "completer") %in% names(d$survey)))

  expect_true(all(c("subject_id", "scale_name", "score") %in% names(d$scored)))

  expect_true(!is.null(d$cnb))
  expect_true(any(grepl("_z$", names(d$cnb))))           # z-score columns present
  expect_true("subject_id" %in% names(d$cnb))            # joined key carried through
})

test_that("load_app_data() dispatches to the demo loader and builds config", {
  skip_if_not(file.exists(demo_paths$survey), "synthetic demo data not generated")
  d <- load_app_data(list(data_loader = "demo", paths = demo_paths))

  expect_true(all(c("survey", "scored", "cnb", "config") %in% names(d)))
  expect_true(length(d$config$scale_choices) > 0)
  expect_true("None" %in% d$config$strat_choices)
})

test_that("load_app_data() errors on an unknown loader", {
  expect_error(
    load_app_data(list(data_loader = "nope", paths = list())),
    "Unknown data_loader"
  )
})

test_that("scale_choices is empty when scored data is absent", {
  skip_if_not(file.exists(demo_paths$survey), "synthetic demo data not generated")
  d <- load_app_data(list(
    data_loader = "demo",
    paths = list(survey = demo_paths$survey)   # no scored / cnb
  ))
  expect_null(d$scored)
  expect_null(d$cnb)
  expect_equal(length(d$config$scale_choices), 0)
})

# ── mod_filter adapts to missing columns ──────────────────────────────────────

test_that("mod_filter works when sex and completer columns are absent", {
  app_data <- make_mock_app_data(n = 30, n_scored = 20)
  app_data$survey$sex       <- NULL
  app_data$survey$completer <- NULL

  shiny::testServer(mod_filter_server, args = list(app_data = app_data), {
    session$setInputs(age_range = c(0, 100))
    result <- session$returned()
    expect_equal(nrow(result$survey), 30)
    expect_false("sex" %in% names(result$survey))
  })
})

test_that("mod_filter returns NULL scored when no scored data is present", {
  app_data        <- make_mock_app_data(n = 30, n_scored = 20)
  app_data$scored <- NULL

  shiny::testServer(mod_filter_server, args = list(app_data = app_data), {
    session$setInputs(age_range = c(0, 100), sex = c("Male", "Female"),
                      complete_only = FALSE)
    expect_null(session$returned()$scored)
  })
})
