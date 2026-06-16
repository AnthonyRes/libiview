# ══════════════════════════════════════════════════════════════════════════════
# tests/testthat.R
# Test runner.
#
# Run all tests:
#   testthat::test_dir("tests/testthat")          # from project root
#   devtools::test()                               # if package is loadable
#
# The helper file (tests/testthat/helper.R) sources all R/ utility files and
# creates shared mock data so tests work without a real data connection.
# ══════════════════════════════════════════════════════════════════════════════

library(testthat)
test_check("libiview")
