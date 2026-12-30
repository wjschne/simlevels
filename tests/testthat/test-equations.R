test_that("equations are written level by level or combined", {
  expect_snapshot(print(get_equations(quiet(example_models$reading))))
  expect_snapshot(print(get_equations(quiet(example_models$reading), combined = TRUE)))
  expect_snapshot(print(get_equations(quiet(example_models$three_levels))))
})

test_that("only correlated residuals share a distribution", {
  x <- as.character(get_equations(quiet(two("Y ~ 1*X\n X ~~ .5*Z\n Z ~~ 1*Z", "Y ~ 1*C"))))
  expect_match(x, "\\begin{bmatrix} \\text{X}_{ij} \\\\ \\text{Z}_{ij} \\end{bmatrix}", fixed = TRUE)
  expect_match(x, "e_{ij}^{\\text{Y}} &\\sim N(0, 1)", fixed = TRUE)
})

test_that("cluster means and signs are written correctly", {
  x <- as.character(get_equations(quiet(two("Y ~ -1*X", "Y ~ -2*X + 1*C"))))
  expect_match(x, "- \\text{X}_{ij}", fixed = TRUE)
  expect_match(x, "= -2\\mu_{j}^{\\text{X}}", fixed = TRUE)
  expect_no_match(x, "+ -", fixed = TRUE)
})

test_that("equations are math in a knitr document and plain text elsewhere", {
  skip_if_not_installed("knitr")
  x <- get_equations(quiet(example_models$reading))
  expect_match(as.character(knitr::knit_print(x)), "^\n\\$\\$\n.*\n\\$\\$\n$")
  expect_type(as.character(x), "character")
  expect_null(attributes(as.character(x)))
  expect_error(get_equations(example_models$reading, combined = 1), "`combined`")
})
