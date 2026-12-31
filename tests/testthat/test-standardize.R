std <- function(...) quiet(..., standardized = TRUE)
psi <- function(m, x, level = "student") m$cov[[level]][x, x]

test_that("residual variances give a total variance of 1", {
  # Vocab: .2 + .8 = 1. Reading: .4^2 + .2^2 + .1 + .7 = 1
  m <- std(two(
    "Reading ~ .4*Vocab",
    "Reading ~ .2*Consc\nReading ~~ .1*Reading\nVocab ~~ .2*Vocab"
  ))
  expect_equal(psi(m, "Vocab"), .8)
  expect_equal(psi(m, "Reading"), .7)
  expect_equal(psi(m, "Consc", "class"), 1)
  expect_equal(psi(m, "Reading", "class"), .1)
  expect_true(m$standardized)
})

test_that("indirect effects are counted", {
  # cov(M, X) = .5, so Y is .3^2 + .4^2 + 2 * .3 * .4 * .5 + psi
  m <- std("level: a\nY ~ .3*X + .4*M\nM ~ .5*X")
  expect_equal(psi(m, "M", "a"), .75)
  expect_equal(psi(m, "Y", "a"), 1 - (.09 + .16 + .12))
})

test_that("contextual effects depend on centering", {
  text <- two("Y ~ .3*X", "Y ~ .4*X\nX ~~ .2*X\nY ~~ .1*Y")
  # Raw: the effect of the class part of X is .3 + .4
  expect_equal(psi(std(text), "Y"), 1 - (.7^2 * .2 + .3^2 * .8 + .1))
  centered <- read_model(text, standardized = TRUE, center = TRUE)
  expect_equal(psi(centered, "Y"), 1 - (.4^2 * .2 + .3^2 * .8 + .1))
})

test_that("correlations stay correlations, and covariances stay covariances", {
  # .5^2 + .2 + 2 * .5 * .3 * s + s^2 = 1
  m <- std(two("Y ~ .5*X\nY ~~ cor(.3)*X", "Y ~~ .2*Y"))
  s <- (-.3 + sqrt(.3^2 + 4 * .55)) / 2
  expect_equal(psi(m, "Y"), s^2)
  expect_equal(m$cov$student["X", "Y"], .3 * s)
  # .5^2 + .2 + 2 * .5 * .3 + psi = 1
  m <- std(two("Y ~ .5*X\nY ~~ .3*X", "Y ~~ .2*Y"))
  expect_equal(psi(m, "Y"), .25)
  expect_equal(m$cov$student["X", "Y"], .3)
  # Between an outcome and a random intercept that is given
  m <- std(two("Y ~ .5*X", "C ~ .6*D\nY ~~ .2*Y + cor(.5)*C"))
  expect_equal(psi(m, "C", "class"), .64)
  expect_equal(m$cov$class["C", "Y"], .5 * .8 * sqrt(.2))
})

test_that("a variable with no residual is possible", {
  m <- std("level: a\nY ~ .6*X + .8*Z")
  expect_equal(psi(m, "Y", "a"), 0)
})

test_that("random slopes add variance, and keep the values that were given", {
  # E(s^2) * var(X) = (.3^2 + .09) * 1
  m <- std(two("Y ~ rv('s')*X", "s ~ .3*1\ns ~~ .09*s\nX ~~ .2*X\nY ~~ .1*Y"))
  expect_equal(psi(m, "Y"), 1 - (.09 + .09) - .1)
  expect_equal(psi(m, "s", "class"), .09)
  # Correlated with the random intercept, which does not matter if X has a mean of 0
  m <- std(two("Y ~ rv('s')*X", "s ~ .3*1\ns ~~ .09*s\nX ~~ .2*X\nY ~~ .1*Y + cor(.6)*s"))
  expect_equal(psi(m, "Y"), 1 - .18 - .1)
  # Centered: only the variance of X within classes
  m <- read_model(two("Y ~ rv('s')*X", "s ~ .3*1\ns ~~ .09*s\nX ~~ .2*X\nY ~~ .1*Y"), standardized = TRUE, center = TRUE)
  expect_equal(psi(m, "Y"), 1 - .18 * .8 - .1)
})

test_that("intercepts make means 0", {
  # s = .3 + .2W and X = .5W + e, so E(sX) = .2 * .5. Then
  # var(sX) = .3^2 + .2^2 * E(W^2 X^2) - .1^2, where E(W^2 X^2) = 1 + 2 * .5^2
  m <- std(two("Y ~ rv('s')*X", "s ~ .3*1 + .2*W\nX ~ .5*W"))
  p <- get_parameters(m)
  intercept <- p$value[p$outcome == "Y" & p$type == "mean"]
  expect_equal(intercept, -.1)
  expect_equal(psi(m, "Y"), 1 - (.09 + .04 * 1.5 - .01))
  p <- get_parameters(m, "Y")
  expect_equal(p$value[p$term %in% "(Intercept)"], -.1)
  # The mean of an outcome is 0 when it is a predictor
  m <- std("level: a\nM ~ .3*X:X\nY ~ .4*M")
  p <- get_parameters(m)
  expect_equal(p$value[p$type == "mean"], -.3)
  expect_equal(p$outcome[p$type == "mean"], "M")
})

test_that("powers and products are counted", {
  # var(X^2) = 2, and X^2 and X:Z have no correlation with X
  m <- std("level: a\nY ~ .3*X + .2*X:X + .4*X:Z\nX ~~ .5*Z")
  # X and Z have a correlation of .5: var(XZ) = 1 + .5^2, cov(X^2, XZ) = 2 * .5
  expect_equal(psi(m, "Y", "a"), 1 - (.09 + .04 * 2 + .16 * 1.25 + 2 * .2 * .4 * 1))
})

test_that("a mean is found before what it affects, even as a cluster mean", {
  # C depends on the class mean of X, which has a mean of 0 only with an intercept
  m <- std("
    level: student
      X ~ rv('s')*Z
    level: class
      s ~ .4*W
      Z ~ .5*W
      C ~ .3*X")
  p <- get_parameters(m)
  expect_equal(p$outcome[p$type == "mean"], "X")
})

test_that("moments of normal variables are right", {
  sigma <- matrix(c(2, .5, .5, 1), 2)
  e <- function(key) poly_mean(stats::setNames(1, key), sigma)
  expect_equal(e(""), 1)
  expect_equal(e("1"), 0)
  expect_equal(e("1,1"), 2)
  expect_equal(e("1,1,1,1"), 3 * 2^2)
  expect_equal(e("1,1,2,2"), 2 * 1 + 2 * .5^2)
  expect_equal(e("2,2,2,2,2,2"), 15)
  # (1 + a)(1 - a) = 1 - a^2
  expect_equal(poly_times(c(1, "1" = 1) |> stats::setNames(c("", "1")), stats::setNames(c(1, -1), c("", "1"))),
               stats::setNames(c(1, -1), c("", "1,1")))
})

test_that("the order of the equations does not matter", {
  a <- "M ~ .5*X\nY ~ .3*X + .4*M"
  b <- "Y ~ .4*M + .3*X\nM ~ .5*X"
  a <- std(paste0("level: a\n", a))
  b <- std(paste0("level: a\n", b))
  expect_equal(a$cov, b$cov)
})

test_that("impossible models are refused", {
  expect_error(std(two("Y ~ .8*X + .7*Z", "Y ~~ .3*Y")), "`Y` cannot have a total variance of 1.*1.43")
  expect_error(std(two("Y ~ .1*X", "X ~~ 1.2*X")), "`X` cannot")
  expect_error(std("level: a\nY ~ .9*X\nY ~~ .01*Z\nZ ~~ .9*W\nZ ~ .9*X"), "too large.*cor\\(\\)")
})

test_that("what cannot be standardized is refused", {
  expect_error(std(two("Y ~ .5*X\nY ~~ .7*Y")), "variance of `Y` at the student level is solved for")
  expect_error(std(two("Y ~ .5*X", "C ~~ 1*C\nY ~ .1*C")), "variance of `C` at the class level is solved for")
  expect_error(std(two("Y ~ rv('s')*X", "s ~ .3*1 + .1*n_student")), "cluster sizes.*`n_student` predicts `s`")
  expect_error(std(two("Y ~ .5*X", "Y ~ .1*n_student")), "`n_student`")
  expect_error(std(two("Y ~ .5*X", "Y ~ 3*1")), "intercept of `Y` is solved for.*class level")
  expect_error(std(two("Y ~ .5*B\nB ~ .5*X"), family = list(B = binomial)), "`B` predicts `Y`")
  expect_error(std(two("Y ~ .5*X:B"), family = list(B = binomial)), "`B` predicts `Y`")
  expect_no_error(std(two("Y ~ 0*1 + .5*X")))
})

test_that("binary and count variables keep their own scale", {
  text <- two(
    "Y ~ .4*X
     missing ~ -1*1 + rv('s')*Y + .3*X:X
     visits ~ .5*missing",
    "X ~~ .2*X
     Y ~~ .1*Y
     C ~ .6*D
     s ~ .7*1 + .2*C
     s ~~ .1*s
     missing ~ .3*C + .01*n_student
     missing ~~ .5*missing + cor(.5)*C
     visits ~ 1*1"
  )
  family <- list(missing = binomial("probit"), visits = "poisson")
  m <- std(text, family = family)
  # The others are the same as without them
  alone <- std(two("Y ~ .4*X", "X ~~ .2*X\nY ~~ .1*Y\nC ~ .6*D"))
  for (x in c("X", "Y")) expect_equal(psi(m, x), psi(alone, x))
  expect_equal(psi(m, "Y"), 1 - .16 - .1)
  expect_equal(psi(m, "C", "class"), .64)
  # What was given for them is as it was given
  expect_equal(psi(m, "missing", "class"), .5)
  expect_equal(psi(m, "s", "class"), .1)
  expect_equal(m$cov$class["missing", "C"], .5 * sqrt(.5) * .8)
  p <- get_parameters(m)
  expect_equal(p$value[p$outcome == "missing" & p$type == "mean"], -1)
  # The link is kept when the variances are solved for again
  expect_identical(check_family(as_family_list(m$family), m$variables), m$family)
  set.seed(1)
  d <- sim(m, list(class = 10, student = 5), center = TRUE)
  expect_true(all(d$missing %in% 0:1))
})

test_that("a missing data equation has the coefficients that were given", {
  skip_on_cran()
  m <- std(
    two("Y ~ .4*X\nmissing ~ -1*1 + .8*Y", "Y ~~ .1*Y\nX ~~ .2*X"),
    family = list(missing = binomial)
  )
  set.seed(4)
  d <- sim(m, list(class = 4000, student = 5), errors = FALSE)
  expect_lt(abs(var(d$Y) - 1), .03)
  fit <- summary(glm(missing ~ Y, family = binomial, data = d))$coefficients
  expect_true(all(abs(fit[, 1] - c(-1, .8)) < 3 * fit[, 2]))
})

test_that("arguments are checked", {
  text <- two("Y ~ .5*X", "Y ~~ .2*Y")
  expect_error(ml_model(text, standardized = NA), "TRUE or FALSE")
  expect_error(ml_model(quiet(text), standardized = TRUE), "already an `ml_model`")
  m <- std(text)
  expect_identical(ml_model(m), m)
  expect_identical(ml_model(m, standardized = TRUE), m)
  expect_error(sim(m, list(class = 5, student = 4), values = list(X = 1:4)), "Add it to `supplied`")
})

growth_std <- "
level: occasion
  Stress ~ .2*time
  Y ~ rv('s')*time + .3*Stress + .1*Stress:time
level: person
  Y ~ .5*group + .2*Trait
  s ~ .3*1 + .1*group
  Y ~~ .4*Y + cor(.3)*s
  s ~~ .04*s
  Stress ~~ .25*Stress"

test_that("variances are 1 when supplied values are 0", {
  m <- std(growth_std, supplied = c("time", "group"))
  # The times, groups, and slopes do not add to the variance at time 0
  expect_equal(m$cov$occasion["Y", "Y"], 1 - .3^2 - .2^2 - .4)
  expect_equal(m$cov$occasion["Stress", "Stress"], .75)
  expect_equal(m$cov$person["Trait", "Trait"], 1)
  expect_equal(m$cov$person["Y", "s"], .3 * sqrt(.4 * .04))
  expect_true(all(m$cov$occasion["time", ] == 0))
  expect_true(all(m$cov$person[c("time", "group"), ] == 0))
  expect_false(any(c("time", "group") %in% m$assumed$name))
  # No intercept is needed
  expect_false(any(lengths(m$terms$vars) == 0 & m$terms$outcome != "s"))
  # Powers of supplied values do not need one either, but those of others do
  p <- std("level: a\nY ~ .3*time:time + .2*X:X + .4*X:time", supplied = "time")
  expect_equal(p$terms$value[lengths(p$terms$vars) == 0], -.2)
  expect_equal(p$cov$a["Y", "Y"], 1 - 2 * .2^2)
})

test_that("standardized models with supplied values follow their equations", {
  m <- std(growth_std, supplied = c("time", "group"))
  v <- list(time = 0:3, group = \(k) rep_len(0:1, k))
  set.seed(1)
  d <- sim(m, list(person = 20, occasion = 4), values = v)
  expect_equal(d$time, rep(0:3, 20))
  expect_equal(d$s, .3 + .1 * d$group + d$u_s_person)
  expect_equal(d$Stress, .2 * d$time + d$u_Stress_person + d$e_Stress)
  expect_equal(d$Y, .5 * d$group + .2 * d$Trait + d$u_Y_person + d$s * d$time + .3 * d$Stress + .1 * d$Stress * d$time + d$e_Y)
})

test_that("centered standardized models can have supplied values", {
  text <- two("Y ~ .3*X + .5*time", "Y ~ .6*X\nX ~~ .2*X")
  m <- read_model(text, standardized = TRUE, center = TRUE, supplied = "time")
  expect_equal(m$cov$student["Y", "Y"], 1 - .3^2 * .8 - .6^2 * .2)
  d <- sim(std(text, supplied = "time"), list(class = 5, student = 3), values = list(time = 0:2), center = TRUE)
  expect_equal(d$Y, .3 * d$e_X + .5 * d$time + .6 * d$u_X_class + d$e_Y)
})

test_that("the condition of the variances is announced", {
  expect_snapshot(m <- ml_model(growth_std, standardized = TRUE, supplied = c("time", "group")))
  expect_snapshot(print(m))
})

test_that("the variances are announced and printed", {
  text <- two("Y ~ .5*X", "Y ~ .2*C\nY ~~ .2*Y")
  expect_snapshot(m <- ml_model(text, standardized = TRUE))
  expect_snapshot(print(quiet(text, standardized = TRUE)))
  expect_snapshot(m <- ml_model("level: a\nY ~ .5*X\nB ~ .5*Y", list(B = binomial), standardized = TRUE))
  expect_snapshot(m <- ml_model("level: a\nY ~ .3*X:X\nlevel: b\nY ~~ .1*Y\nX ~~ .2*X", standardized = TRUE))
})

test_that("a standardized model is simulated like one with the same variances", {
  s <- std(two("Y ~ .4*X", "Y ~ .2*C\nY ~~ .1*Y\nX ~~ .2*X"))
  u <- quiet(two("Y ~ .4*X\nY ~~ .7*Y\nX ~~ .8*X", "Y ~ .2*C\nY ~~ .1*Y\nX ~~ .2*X\nC ~~ 1*C"))
  n <- list(class = 20, student = 5)
  set.seed(1)
  a <- sim(s, n)
  set.seed(1)
  b <- sim(u, n)
  expect_equal(a, b)
  expect_equal(get_parameters(s), get_parameters(u))
  expect_equal(get_formula(s, "Y"), get_formula(u, "Y"))
})

test_that("simulated variables with random slopes have a mean of 0 and a variance of 1", {
  skip_on_cran()
  m <- std("
    level: student
      M ~ rv('s1')*X
      Y ~ .2*X + rv('s2')*M + .1*X:X
    level: class
      s1 ~ .4*1 + .2*W
      s2 ~ rv('t')*W
      s1 ~~ .05*s1 + cor(.5)*s2
      s2 ~~ .05*s2
      X ~ .3*W
      Y ~ .2*M
      Y ~~ .1*Y + cor(-.4)*s2
    level: school
      s2 ~ .3*1
      t ~ .1*1
      t ~~ .02*t
      X ~~ .1*X")
  for (center in c(FALSE, TRUE)) {
    set.seed(5)
    d <- sim(m, list(school = 8000, class = 3, student = 4), errors = FALSE, center = center)
    expect_true(all(abs(colMeans(d[c("M", "Y")])) < .04))
    expect_true(all(abs(vapply(d[c("M", "Y")], var, 1) - 1) < .06))
  }
})

test_that("simulated variables have a variance of 1", {
  skip_on_cran()
  m <- std("
    level: student
      Skill ~ .4*Practice
      Skill ~~ cor(.2)*Practice
    level: class
      Skill ~ .3*Consc + .2*Practice
      Practice ~~ .1*Practice
      Skill ~~ .1*Skill
    level: school
      Consc ~ .5*Resources
      Skill ~ .2*Resources
      Skill ~~ .05*Skill")
  for (center in c(FALSE, TRUE)) {
    set.seed(3)
    d <- sim(m, list(school = 8000, class = 3, student = 4), errors = FALSE, center = center)
    one_class <- !duplicated(d$class)
    v <- c(var(d$Skill), var(d$Practice), var(d$Consc[one_class]), var(d$Resources[!duplicated(d$school)]))
    expect_true(all(abs(v - 1) < .05))
    expect_true(all(abs(colMeans(d[c("Skill", "Practice")])) < .05))
  }
})
