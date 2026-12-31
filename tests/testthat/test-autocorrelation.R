# The covariance matrix of ar_series(), found exactly by giving it each
# independent variable in turn. Rows are units, for each variable in turn.
exact_cov <- function(set, cluster, time = NULL) {
  n <- length(cluster)
  k <- length(set$names)
  a <- vapply(seq_len(n * k), \(i) as.vector(ar_series(matrix(seq_len(n * k) == i, n) * 1, set, cluster, time)), numeric(n * k))
  tcrossprod(a)
}
one_set <- function(phi, s = matrix(4), time = "") list(names = letters[seq_along(phi)], s = s, phi = phi, time = time)
same <- function(cluster) outer(cluster, cluster, `==`)

test_that("residuals have exactly the autocorrelations in the model", {
  cluster <- c(1, 1, 1, 1, 2, 3, 3)
  lag <- abs(outer(1:7, 1:7, `-`))
  for (phi in c(.6, -.4, 0)) {
    expect_equal(exact_cov(one_set(phi), cluster), 4 * phi^lag * same(cluster))
  }
  # Times that are uneven, not whole numbers, and not in order
  time <- c(3, 0, 1, 7.5, 2, -1, 4)
  expected <- 4 * .6^abs(outer(time, time, `-`)) * same(cluster)
  expect_equal(exact_cov(one_set(.6, time = "t"), cluster, time), expected)
})

test_that("correlated residuals keep their covariances in every unit", {
  s <- matrix(c(4, 1.5, 1.5, 1), 2)
  cluster <- c(1, 1, 1, 2, 2)
  for (phi in list(c(.6, .3), c(.5, 0), c(-.3, .2), c(.5, .5))) {
    v <- exact_cov(one_set(phi, s), cluster)
    lag <- outer(1:5, 1:5, `-`)
    a <- 1:5
    b <- 6:10
    expect_equal(v[a, a], 4 * phi[1]^abs(lag) * same(cluster))
    expect_equal(v[b, b], phi[2]^abs(lag) * same(cluster))
    # The later of two residuals has decayed from the earlier one
    expect_equal(v[a, b], 1.5 * ifelse(lag >= 0, phi[1]^abs(lag), phi[2]^abs(lag)) * same(cluster))
  }
  # Perfectly correlated residuals are possible with the same autocorrelation
  v <- exact_cov(one_set(c(.5, .5), matrix(1, 2, 2)), cluster)
  expect_equal(v[1:5, 1:5], v[1:5, 6:10])
  expect_error(exact_cov(one_set(c(.5, .1), matrix(c(1, .999, .999, 1), 2)), cluster), "so highly correlated")
})

ar_growth <- "
level: occasion
  Y ~ rv('s')*time + .5*X
  Y ~~ 9*Y + ar(.5, time)*Y
  X ~~ 4*X + ar(-.3)*X
level: person
  Y ~ 50*1
  s ~ 2*1
  Y ~~ 25*Y
  s ~~ 1*s"

test_that("models with autocorrelations are simulated", {
  m <- quiet(ar_growth, supplied = "time")
  expect_equal(m$ar$name, c("Y", "X"))
  expect_equal(m$ar$value, c(.5, -.3))
  expect_equal(m$ar$time, c("time", ""))
  times <- c(0, 1, 3, 6)
  set.seed(1)
  d <- sim(m, list(person = 20000, occasion = 4), values = list(time = times))
  expect_equal(d$Y, 50 + d$u_Y_person + d$s * d$time + .5 * d$X + d$e_Y)
  near <- \(x, r) expect_lt(max(abs(cor(t(matrix(x, 4))) - r)), .035)
  near(d$e_Y, .5^abs(outer(times, times, `-`)))
  near(d$X, (-.3)^abs(outer(1:4, 1:4, `-`)))
  expect_equal(var(d$e_Y), 9, tolerance = .03)
})

test_that("an autocorrelation of 0 leaves residuals independent", {
  z <- matrix(rnorm(10))
  expect_equal(unname(ar_series(z, one_set(0), rep(1:2, 5:5))), 2 * z)
})

test_that("random effects and single series can be autocorrelated", {
  m <- quiet("
    level: beep
      Y ~~ 1*Y
    level: day
      Y ~~ 2*Y + ar(.7)*Y
    level: person
      Y ~~ 1*Y")
  set.seed(2)
  d <- sim(m, list(person = 20000, day = 3, beep = 1))
  r <- cor(t(matrix(d$u_Y_day, 3)))
  expect_lt(max(abs(r - .7^abs(outer(1:3, 1:3, `-`)))), .035)
  p <- get_parameters(m, "Y")
  expect_equal(p$group[p$type == "autocorrelation"], "day")
  expect_equal(p$term[p$type == "autocorrelation"], "(Intercept)")
  y <- sim(quiet("level: day\n Y ~~ 1*Y + ar(.8)*Y"), list(day = 20000))$Y
  expect_equal(cor(y[-1], y[-20000]), .8, tolerance = .03)
})

test_that("autocorrelations do not change standardized variances", {
  text <- "level: a\n Y ~ .3*X + .2*time%s\nlevel: b\n Y ~~ .4*Y"
  a <- quiet(sprintf(text, ""), standardized = TRUE, supplied = "time")
  b <- quiet(sprintf(text, "\n Y ~~ ar(.5, time)*Y"), standardized = TRUE, supplied = "time")
  expect_equal(a$cov, b$cov)
  d <- sim(b, list(b = 10, a = 3), values = list(time = 0:2), center = TRUE)
  expect_equal(d$Y, .3 * d$X + .2 * d$time + d$u_Y_b + d$e_Y)
})

test_that("autocorrelations are described", {
  m <- quiet(ar_growth, supplied = "time")
  expect_snapshot(print(m))
  expect_snapshot(print(get_equations(m)))
  p <- get_parameters(m)
  p <- p[p$type == "autocorrelation", ]
  expect_equal(as.list(p[c("outcome", "term", "value")]), list(outcome = c("Y", "X"), term = c("time", NA), value = c(.5, -.3)))
  p <- get_parameters(m, "Y")
  expect_equal(unlist(p[nrow(p), c("type", "group", "term", "term2")], use.names = FALSE), c("autocorrelation", "Residual", NA, "time"))
  expect_message(get_formula(m, "Y"), "nlme::lme")
  expect_no_message(get_formula(quiet(two("Y ~~ 1*Y", "Y ~~ 1*Y")), "Y"))
  # Singular fits are approximated only for independent residuals
  expect_no_warning(sim_multilevel(m, list(person = 5, occasion = 3), values = list(time = 0:2)))
})

test_that("autocorrelations are in tables", {
  skip_if_not_installed("apa7")
  m <- quiet(ar_growth, supplied = "time")
  expect_match(apa_population(m)$Variable, "Residual autocorrelation", all = FALSE)
  expect_match(apa_population(m, "Y")$Variable, "Residual autocorrelation", all = FALSE)
  skip_if_not_installed("lme4")
  skip_if_not_installed("pbkrtest")
  d <- sim(m, list(person = 30, occasion = 5), values = list(time = 0:4))
  fit <- suppressMessages(lme4::lmer(Y ~ time + X + (1 + time | person), d))
  expect_match(trimws(apa_population(m, fit = fit)$Population), "3.00", all = FALSE)
})

test_that("problems with ar() are refused", {
  refuse <- function(student, message, class = "Y ~~ 1*Y", ...) expect_error(quiet(two(student, class), ...), message)
  refuse("Y ~~ ar(1)*Y", "between -1 and 1")
  refuse("Y ~~ ar(x)*Y", "needs one number")
  refuse("Y ~~ ar(.5, 2)*Y", "needs one number")
  refuse("Y ~~ ar(.5, a, b)*Y", "needs one number")
  refuse("Y ~~ ar(-.5, time)*Y", "cannot be negative")
  refuse("Y ~~ ar(.5)", "must be multiplied")
  refuse("Y ~ ar(.5)*Y", "about a variable's own residuals")
  refuse("Y ~~ 1*Y\nX ~~ ar(.5)*Y", "about a variable's own residuals")
  refuse("Y ~~ ar(.5)*Y + ar(.4)*Y", "more than one ar")
  refuse("Y ~~ 0*Y + ar(.5)*Y", "needs residuals of `Y`")
  refuse("Y ~~ ar(.5)*Y", "needs residuals of `Y`", family = list(Y = binomial))
  refuse("Y ~ 1*X\nX ~~ ar(.5)*X", "has an autocorrelation", supplied = "X")
  refuse("Y ~ 1*W", "`W` belongs to the student level", "Y ~~ 1*Y + ar(.5, W)*Y")
  refuse("Y ~ rv('s')*X\nY ~~ ar(.5, s)*Y", "random slope", "s ~ 1*1")
  refuse("time ~ 1*Y\nY ~~ ar(.5, time)*Y", "feedback loop")
  refuse("Y ~~ ar(.5, time)*Y + .3*time", "feedback loop|cannot be correlated with them")
  refuse("Y ~~ ar(.5, time)*Y + .3*X\nX ~~ ar(.5)*X", "same time variable")
  refuse("Y ~~ 1*Y + ar(.9)*Y + .9*X\nX ~~ 1*X", "so highly correlated")
  m <- quiet(two("Y ~~ ar(.5, time)*Y"), supplied = "time")
  expect_error(sim(m, list(class = 2, student = 3), values = list(time = c(0, 1, 1))), "same value for two units")
})
