test_that("equations are written level by level or combined", {
  expect_snapshot(print(get_equations(quiet(example_models$reading))))
  expect_snapshot(print(get_equations(quiet(example_models$reading), combined = TRUE)))
  expect_snapshot(print(get_equations(quiet(example_models$three_levels))))
})

test_that("only correlated residuals share a distribution", {
  x <- as.character(get_equations(quiet(two("Y ~ 1*X\n X ~~ .5*Z\n Z ~~ 1*Z", "Y ~ 1*C"))))
  expect_match(x, "\\begin{bmatrix} \\text{X}_{ij} \\\\ \\text{Z}_{ij} \\end{bmatrix}", fixed = TRUE)
  expect_match(x, "e_{\\text{Y},ij} &\\sim N(0, 1)", fixed = TRUE)
})

test_that("cluster means and signs are written correctly", {
  x <- as.character(get_equations(quiet(two("Y ~ -1*X", "Y ~ -2*X + 1*C"))))
  expect_match(x, "- \\text{X}_{ij}", fixed = TRUE)
  expect_match(x, "= -2\\mu_{\\text{X},j}", fixed = TRUE)
  expect_no_match(x, "+ -", fixed = TRUE)
})

test_that("superscripts are only powers", {
  for (m in example_models) for (combined in c(TRUE, FALSE)) {
    x <- suppressMessages(as.character(get_equations(quiet(m), combined)))
    expect_no_match(gsub("^{2}", "", x, fixed = TRUE), "^", fixed = TRUE)
  }
})

test_that("coefficients can be numbered", {
  m <- quiet(example_models$reading)
  expect_snapshot(print(get_equations(m, numbered = TRUE)))
  expect_snapshot(print(get_equations(m, combined = TRUE, numbered = TRUE)))
})

test_that("numbers have a digit for each level above the outcome", {
  m <- quiet("
    level: a
      Y ~ 2*F + rv('s')*X + rv('r')*Z
    level: b
      Y ~ rv('q')*W
      s ~ 3*W + rv('t')*W2
      Y ~~ 1*Y
      s ~~ 1*s
    level: c
      Y ~ 5*1
      q ~ 6*1
      s ~ 7*1
      t ~ 8*1
      r ~ 9*1
      t ~~ 1*t
      X ~~ 1*X")
  expect_snapshot(print(get_equations(m, numbered = TRUE)))
})

test_that("numbers need one outcome", {
  expect_error(get_equations(quiet(example_models$path), numbered = TRUE), "this one has [0-9]+: .*Reading")
  expect_error(get_equations(quiet("level: a\nX ~~ 1*X"), numbered = TRUE), "has none")
  expect_error(get_equations(quiet(example_models$reading), numbered = "yes"), "`numbered`")
  # A model with no predictors
  x <- as.character(get_equations(quiet(two("Y ~~ 1*Y", "Y ~ 3*1\nY ~~ 2*Y")), numbered = TRUE))
  expect_match(x, "\\text{Y}_{ij} &= \\beta_{0j} + e_{ij}", fixed = TRUE)
  expect_match(x, "\\beta_{0j} &= 3 + u_{0j}", fixed = TRUE)
  # A binary outcome
  m <- quiet(two("B ~ .5*X", "B ~~ 1*B"), family = list(B = binomial))
  expect_match(as.character(get_equations(m, numbered = TRUE)), "\\text{logit}(\\pi_{ij}) &= \\beta_{0j} + 0.5", fixed = TRUE)
})

test_that("equations are math in a knitr document and plain text elsewhere", {
  skip_if_not_installed("knitr")
  x <- get_equations(quiet(example_models$reading))
  expect_match(as.character(knitr::knit_print(x)), "^\n\\$\\$\n.*\n\\$\\$\n$")
  expect_type(as.character(x), "character")
  expect_null(attributes(as.character(x)))
  expect_error(get_equations(example_models$reading, combined = 1), "`combined`")
})
