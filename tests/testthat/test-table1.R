# ══════════════════════════════════════════════════════════════════════════════
# test-table1.R
# Tests for build_table1() (utils_tables.R) and the mod_table1 server.
# ══════════════════════════════════════════════════════════════════════════════

r_dir <- if (dir.exists("R")) "R" else "../../R"
source(file.path(r_dir, "mod_table1.R"))

test_that("build_table1() returns a flextable, unstratified", {
  survey <- make_mock_survey(40)
  ft <- build_table1(survey, vars = c("age_years", "sex", "dem_race"))
  expect_s3_class(ft, "flextable")
})

test_that("build_table1() works stratified, with overall + p-values", {
  survey <- make_mock_survey(60)
  ft <- build_table1(
    survey, vars = c("age_years", "dem_race"),
    strat_var = sex, include_overall = TRUE, include_pvalues = TRUE
  )
  expect_s3_class(ft, "flextable")
})

test_that("build_table1() honours the requested variable subset", {
  survey <- make_mock_survey(40)
  ft1 <- build_table1(survey, vars = c("sex"))
  ft2 <- build_table1(survey, vars = c("sex", "dem_race", "age_years"))
  # More requested variables ⇒ more rows in the rendered table body.
  expect_gt(nrow(ft2$body$dataset), nrow(ft1$body$dataset))
})

test_that("mod_table1 server renders without error, ungrouped and grouped", {
  app_data <- make_mock_app_data(n = 50, n_scored = 30)

  shiny::testServer(mod_table1_server, args = list(app_data = app_data), {
    # Ungrouped (success path — regression test for eager need() message:
    # accessing output$table must not raise, and must produce content)
    session$setInputs(vars = c("age_years", "dem_race"),
                      group = "None", overall = TRUE, pvalues = FALSE)
    expect_true(length(output$table) > 0)

    # Grouped by sex, with overall column + p-values
    session$setInputs(vars = c("age_years", "dem_race"),
                      group = "sex", overall = TRUE, pvalues = TRUE)
    expect_true(length(output$table) > 0)

    # No variables selected → a friendly validate() message, not a crash
    session$setInputs(vars = character(0), group = "None")
    expect_error(output$table, "at least one variable")
  })
})
