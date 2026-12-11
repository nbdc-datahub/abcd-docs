# Run from the repository root:
#   Rscript tests/testthat.R
# (needs the testthat package: install.packages("testthat"))
testthat::test_dir(file.path("tests", "testthat"), stop_on_failure = TRUE)
