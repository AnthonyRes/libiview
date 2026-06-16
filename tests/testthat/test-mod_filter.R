# ══════════════════════════════════════════════════════════════════════════════
# test-mod_filter.R
# Unit tests for mod_filter_server using shiny::testServer().
#
# Mock data: 40 survey participants, only 25 with scale data, 2 with NA sex.
# This mirrors the real PFNC situation (290 survey / 74 scored, 2 NA sex).
# ══════════════════════════════════════════════════════════════════════════════

r_dir <- if (dir.exists("R")) "R" else "../../R"
source(file.path(r_dir, "mod_filter.R"))

# ── Shared test fixture ───────────────────────────────────────────────────────
# 40 survey rows, 25 with scale data, 2 with NA sex (subjects 1 and 2)
make_filter_fixture <- function() {
  app_data <- make_mock_app_data(n = 40, n_scored = 25)
  app_data$survey$sex[1:2] <- NA   # inject NA-sex participants
  app_data
}

default_inputs <- list(
  age_range     = c(0, 100),
  sex           = c("Male", "Female"),
  complete_only = FALSE
)

# ── Tests ─────────────────────────────────────────────────────────────────────

test_that("no filters active → all survey rows returned", {
  app_data <- make_filter_fixture()

  shiny::testServer(mod_filter_server, args = list(app_data = app_data), {
    session$setInputs(age_range = c(0, 100), sex = c("Male", "Female"),
                      complete_only = FALSE)
    expect_equal(nrow(session$returned()$survey), 40)
  })
})

test_that("scored always stays a subset of filtered survey", {
  app_data <- make_filter_fixture()

  shiny::testServer(mod_filter_server, args = list(app_data = app_data), {
    session$setInputs(age_range = c(25, 55), sex = "Female",
                      complete_only = FALSE)
    result <- session$returned()
    expect_true(all(result$scored$subject_id %in% result$survey$subject_id))
  })
})

test_that("complete_only restricts survey to scored participants", {
  app_data   <- make_filter_fixture()
  scored_ids <- unique(app_data$scored$subject_id)

  shiny::testServer(mod_filter_server, args = list(app_data = app_data), {
    session$setInputs(age_range = c(0, 100), sex = c("Male", "Female"),
                      complete_only = TRUE)
    result <- session$returned()
    expect_true(all(result$survey$subject_id %in% scored_ids))
    expect_equal(nrow(result$survey), length(scored_ids))
  })
})

test_that("complete_only = FALSE does not drop participants without scale data", {
  app_data   <- make_filter_fixture()
  scored_ids <- unique(app_data$scored$subject_id)

  shiny::testServer(mod_filter_server, args = list(app_data = app_data), {
    session$setInputs(age_range = c(0, 100), sex = c("Male", "Female"),
                      complete_only = FALSE)
    result <- session$returned()
    # Participants 26-40 have no scale data but should still be in survey
    unscored_in_result <- result$survey$subject_id[
      !result$survey$subject_id %in% scored_ids
    ]
    expect_gt(length(unscored_in_result), 0)
  })
})

test_that("sex filter keeps NA-sex participants when sexes are selected", {
  app_data <- make_filter_fixture()   # subjects 1-2 have NA sex

  shiny::testServer(mod_filter_server, args = list(app_data = app_data), {
    session$setInputs(age_range = c(0, 100), sex = c("Male", "Female"),
                      complete_only = FALSE)
    result <- session$returned()
    # Both NA-sex participants should pass through
    expect_true(any(is.na(result$survey$sex)))
  })
})

test_that("sex filter: selecting only Male excludes Female (but keeps NA)", {
  app_data <- make_filter_fixture()

  shiny::testServer(mod_filter_server, args = list(app_data = app_data), {
    session$setInputs(age_range = c(0, 100), sex = "Male",
                      complete_only = FALSE)
    result <- session$returned()
    expect_false(any(result$survey$sex == "Female", na.rm = TRUE))
    # NA-sex participants should still be retained
    expect_true(any(is.na(result$survey$sex)))
  })
})

test_that("age filter restricts to the given range", {
  app_data <- make_filter_fixture()

  shiny::testServer(mod_filter_server, args = list(app_data = app_data), {
    session$setInputs(age_range = c(30, 50), sex = c("Male", "Female"),
                      complete_only = FALSE)
    result <- session$returned()
    expect_true(all(result$survey$age_years >= 30 & result$survey$age_years <= 50))
  })
})

test_that("combining complete_only + age + sex filters all apply", {
  app_data   <- make_filter_fixture()
  scored_ids <- unique(app_data$scored$subject_id)

  shiny::testServer(mod_filter_server, args = list(app_data = app_data), {
    session$setInputs(age_range = c(25, 55), sex = "Female",
                      complete_only = TRUE)
    result <- session$returned()
    expect_true(all(result$survey$subject_id %in% scored_ids))
    expect_false(any(result$survey$sex == "Male", na.rm = TRUE))
    expect_true(all(result$survey$age_years >= 25 & result$survey$age_years <= 55))
  })
})

test_that("config is always passed through unchanged", {
  app_data <- make_filter_fixture()

  shiny::testServer(mod_filter_server, args = list(app_data = app_data), {
    session$setInputs(age_range = c(0, 100), sex = "Male",
                      complete_only = TRUE)
    expect_identical(session$returned()$config, app_data$config)
  })
})
