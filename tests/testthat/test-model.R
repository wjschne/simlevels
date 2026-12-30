where <- function(m) stats::setNames(m$variables$level, m$variables$name)

test_that("the worked examples are read", {
  for (x in example_models) expect_s3_class(quiet(x), "ml_model")
  m <- quiet(example_models$three_levels)
  expect_equal(m$levels, c("student", "class", "school"))
  expect_equal(
    where(m)[c("Skill", "Practice", "Consc", "Resources", "s_prac")],
    c(Skill = "student", Practice = "student", Consc = "class", Resources = "school", s_prac = "class")
  )
  m <- quiet(example_models$path)
  expect_equal(where(m)[["n_student"]], "class")
})

test_that("a model is returned as is", {
  m <- quiet(example_models$reading)
  expect_identical(ml_model(m), m)
})

test_that("covariance matrices hold the residuals of each level", {
  m <- quiet(example_models$reading)
  square <- \(x) `dimnames<-`(diag(x), list(names(x), names(x)))
  expect_equal(m$cov$student, square(c(Reading = 2500, Vocab = 1)))
  s <- square(c(Consc = 1, Reading = 625, Vocab = 0, s_vocab = 100))
  s["Reading", "s_vocab"] <- s["s_vocab", "Reading"] <- -.4 * 25 * 10
  expect_equal(m$cov$class, s)
})

test_that("assumed variances are reported", {
  expect_message(
    m <- ml_model(two('Y ~ rv("s")*X\n Y ~~ 2*Y', "s ~ 1*C")),
    "1 at the student level: X\n  1 at the class level: C\n  0 at the class level: X, Y, s"
  )
  expect_equal(nrow(m$assumed), 5)
  expect_equal(diag(m$cov$class), c(C = 1, X = 0, Y = 0, s = 0))
  expect_no_message(ml_model("level: a\n Y ~ 1*X\n Y ~~ 1*Y\n X ~~ 1*X"))
})

test_that("the order of equations does not matter", {
  a <- quiet(two('Y ~ rv("s")*X\n X ~~ 2*X', "s ~ 1*C\n Y ~~ 3*Y"))
  b <- quiet(two('X ~~ 2*X\n Y ~ rv("s")*X', "Y ~~ 3*Y\n s ~ 1*C"))
  expect_equal(a$cov, b$cov)
})

test_that("random slopes need an equation at a higher level", {
  expect_error(quiet(two('Y ~ rv("s")*X', "Y ~ 1*C")), "no equation.*s ~ 0.5\\*1.*class")
  expect_error(quiet(two('Y ~ rv("s")*X\n s ~ 1*1')), "belongs at a higher level")
  expect_error(quiet(two("Y ~ 1*X", 'Y ~ rv("s")*C')), "highest level")
  expect_error(
    quiet("level: a\n Y ~ rv('s')*X\nlevel: b\n Y ~ rv('s')*C\nlevel: c\n s ~ 1*1"),
    "more than one level|equation belongs"
  )
  # a variance is enough, and it may be more than one level up
  expect_no_error(quiet(two('Y ~ rv("s")*X', "s ~~ 1*s")))
  m <- quiet("level: a\n Y ~ rv('s')*X\nlevel: b\n Y ~ 1*C\nlevel: c\n s ~ 1*1\n s ~~ 1*s")
  expect_equal(where(m)[["s"]], "b")
  # a random slope can have a random slope
  expect_no_error(quiet("level: a\n Y ~ rv('s')*X\nlevel: b\n s ~ rv('g')*C\nlevel: c\n g ~ 1*F"))
})

test_that("cluster sizes are predictors at their own level only", {
  expect_error(quiet(two("Y ~ 1*n_student")), "belongs to the class level")
  expect_error(quiet(two("Y ~ 1*X", "n_student ~ 1*C")), "cannot have its own equation")
  expect_error(quiet(two("Y ~ 1*X", "C ~~ .1*n_student")), "cannot have its own equation")
})

test_that("ID columns cannot be variables", {
  expect_error(quiet(two("Y ~ 1*X", "Y ~ 1*class")), "ID column")
  expect_error(quiet(two("Y ~ 1*rep")), "ID column")
})

test_that("impossible variances and covariances are refused", {
  expect_error(quiet(two("Y ~~ -1*Y")), "negative")
  expect_error(quiet(two("Y ~~ 2*X")), "correlation of 2")
  expect_error(quiet(two("Y ~~ .9*X\n X ~~ .9*Z\n Y ~~ -.9*Z")), "not possible together")
  expect_error(quiet(two('Y ~ rv("s")*X', "s ~ 1*1\n s ~~ cor(.3)*Y\n Y ~~ 1*Y")), "needs `s` to vary")
  # perfect correlations are possible
  expect_no_error(quiet(two("Y ~~ cor(1)*X\n Y ~~ 7*Y\n X ~~ .3*X")))
})

test_that("feedback loops are refused and named", {
  expect_error(quiet(two("Y ~ 1*X\n X ~ 1*Z\n Z ~ 1*Y")), "feedback loop.*(Y -> |X -> |Z -> ){3}")
  expect_error(quiet(two("Y ~ 1*X", "C ~ 1*D\n D ~ 1*C")), "feedback loop")
  # through a class mean: Y affects M among students, and the mean of M affects Y
  expect_error(quiet(two("M ~ 1*Y", "Y ~ 1*M")), "feedback loop.*(Y -> M -> Y|M -> Y -> M)")
  # through a slope
  expect_error(quiet(two('Y ~ rv("s")*X', "s ~ 1*Y")), "feedback loop")
  # a predictor at both levels is not a loop
  expect_no_error(quiet(two("Y ~ 1*X", "Y ~ 2*X")))
})

test_that("cluster means that cannot be computed yet are refused", {
  expect_error(quiet(two("M ~ 1*X:X", "C ~ 1*M")), "true class mean of `M`.*X:X")
  expect_error(
    quiet("level: a\n M ~ rv('s')*X\nlevel: b\n s ~ 1*1\nlevel: c\n F ~ 1*M"),
    "true c mean of `M`.*random slope `s`"
  )
  expect_error(
    quiet("level: a\n Y ~ 1*X\nlevel: b\n C ~ 1*n_a\nlevel: c\n F ~ 1*C"),
    "true c mean of `C`.*cluster size `n_a`"
  )
  expect_no_error(quiet(two('M ~ rv("s")*X', "s ~ 1*1\n C ~ 1*M")))
})

test_that("models print", {
  expect_snapshot(print(quiet(example_models$reading)))
  expect_snapshot(print(quiet(example_models$three_levels)))
})
