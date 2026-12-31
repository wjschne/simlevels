test_that("terms are read as written", {
  m <- quiet(two(
    'Y ~ rv("s")*X + -2*X:X + 1e-1*X:Z # comment\n Y ~~ 5^2*Y',
    "Y ~ 500*1 + 20*C ! comment\n s ~ 30*1 + (5-9)*C"
  ))
  expect_equal(m$levels, c("student", "class"))
  expect_equal(m$terms$outcome, c("Y", "Y", "Y", "Y", "Y", "s", "s"))
  expect_equal(m$terms$value, c(NA, -2, .1, 500, 20, 30, -4))
  expect_equal(m$terms$slope, c("s", rep("", 6)))
  expect_equal(
    m$terms$vars,
    list("X", c("X", "X"), c("X", "Z"), character(), "C", character(), "C")
  )
  expect_equal(m$cov$student["Y", "Y"], 25)
})

test_that("subtraction is refused, because lavaan would misread it", {
  expect_error(quiet(two("Y ~ 1*X", "Y ~ 500*1 - 4*C")), "subtracted.*500\\*1 - 4\\*C")
  expect_error(quiet(two("Y ~ 1*X -2*Z")), "subtracted")
  expect_error(quiet(two("Y ~ 1*X\n - 2*Z")), "subtracted|could not be read")
  expect_no_error(quiet(two("Y ~ -1*X + -2*Z")))
  expect_no_error(quiet(two("Y ~~ cor(-.4)*X")))
})

test_that("a name without rv() is refused with a suggestion", {
  expect_error(quiet(two("Y ~ s*X", "s ~ 1*1")), 'rv("s")*X', fixed = TRUE)
  expect_error(quiet(two("Y ~~ v*Y")), "must be a number")
})

test_that("missing values are refused and listed", {
  expect_error(quiet(two("Y ~ X + 2*Z\n Y ~~ Y")), "Y ~ X\n  Y ~~ Y")
  expect_error(quiet(two("Y ~ 1*X", "Y ~ 1")), "Y ~ 1")
})

test_that("cor() is read, and misuse is refused", {
  m <- quiet(two("Y ~~ 4*Y + cor(.5)*X\n X ~~ 9*X\n Z ~~ cor( -.2 )*X"))
  expect_equal(m$cov$student["X", "Y"], .5 * 2 * 3)
  expect_equal(m$cov$student["X", "Z"], -.2 * 3)
  expect_error(quiet(two("Y ~~ cor(1.2)*X")), "between -1 and 1")
  expect_error(quiet(two("Y ~~ cor(a)*X")), "one number")
  expect_error(quiet(two("Y ~ cor(.2)*X")), "only be used with")
  expect_error(quiet(two("Y ~~ cor(1)*Y")), "two different variables")
})

test_that("terms given twice are refused", {
  expect_error(quiet(two("Y ~ 1*X + 2*X")), "read as written")
  expect_error(quiet(two("Y ~ 1*X\n Y ~ 2*X")), "read as written")
  expect_error(quiet(two("Y ~ 1*A:B + 2*B:A")), "A:B.*twice at the student level")
  expect_error(quiet(two("A ~~ .1*B\n B ~~ .2*A")), "A ~~ B.*twice")
  # but the same term at two levels is fine
  expect_no_error(quiet(two("Y ~ 1*X", "Y ~ 2*X")))
})

test_that("unsupported syntax is refused", {
  expect_error(quiet(two("F =~ 1*X")), "Only `~`, `~~`, and `|`")
  expect_error(quiet(two("Y ~ 1*X\n b := 2")), "not supported")
  expect_error(quiet("group: a\n Y ~ 1*X"), "Only `level:`")
  expect_error(quiet("Y ~ 1*X"), "Start the model")
  expect_error(quiet("Y ~ 1*X\nlevel: class\n Y ~ 1*C"), "Start the model")
  expect_error(quiet(two("X:Z ~~ 1*Y")), "product cannot have")
  expect_error(quiet(two("X:Z ~ 1*Y")), "product cannot have")
  expect_error(quiet(two("Y ~~ 1*X:Z")), "product cannot have")
})

test_that("levels are named", {
  expect_equal(quiet("level: 1\n Y ~ 1*X\nlevel: 2\n Y ~ 1*C")$levels, c("level1", "level2"))
  expect_error(quiet("level: a\n Y ~ 1*X\nlevel: a\n Y ~ 1*C"), "Two levels|read as written|could not be read")
  expect_equal(quiet("level: person\n Y ~ 1*X")$levels, "person")
})

test_that("only a single string is accepted", {
  expect_error(ml_model(1), "single string")
  expect_error(ml_model(c("a", "b")), "single string")
  expect_error(ml_model("  "), "single string")
})

test_that("lavaan's explanations are passed on once", {
  msg <- tryCatch(quiet(two("Y ~ 1*X + 2*X")), error = conditionMessage)
  expect_match(msg, "^The model could not be read as written: ")
  expect_no_match(msg, "lavaan->|could not be read: ")
})

test_that("text that lavaan would misread without an error is refused", {
  expect_error(quiet(two("Y ~ 1*X, Z")), "comma")
  expect_error(quiet(two("Y ~ 1*(X")), "parenthesis")
  expect_error(quiet(two('Y ~ 2*rv("s")*X', "s ~ 1*1")), "not both")
  expect_error(quiet(two("Y ~ 1*0")), "by 1 for a mean")
  # nothing here should be mistaken for a problem
  m <- quiet(two("Y ~ ((2 + 1)*2)*X + 1.5e-1*Z + 0*W; Z ~ 1/2*W\n Y ~~ 10*Y"))
  expect_equal(m$terms$value, c(6, .15, 0, .5))
})

test_that("habits from R formulas get a hint", {
  expect_error(quiet(two("Y ~ X*Z")), "0.5*X:Z", fixed = TRUE)
  expect_error(quiet(two("Y ~ 1*X^2")), "0.5*X:X", fixed = TRUE)
  expect_error(quiet(two("Y ~ 1*I(X^2)")), "0.5*X:X", fixed = TRUE)
})
