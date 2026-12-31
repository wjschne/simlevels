growth <- quiet('
level: occasion
  Y ~ rv("s")*time + -1*time:time
  Y ~~ 9*Y
level: person
  Y ~ 50*1 + 2*group
  s ~ 10*1 + 5*group
  Y ~~ 25*Y + cor(.2)*s
  s ~~ 2*s
')
sizes <- list(person = 30, occasion = 4)

test_that("supplied values are used in the equations", {
  set.seed(1)
  d <- sim_multilevel(growth, sizes, values = list(time = \(k) seq_len(k) - 1, group = \(k) rbinom(k, 1, .5)))
  expect_equal(d$time, rep(0:3, 30))
  expect_setequal(d$group, 0:1)
  expect_true(all(tapply(d$group, d$person, \(x) length(unique(x))) == 1))
  expect_equal(d$s, 10 + 5 * d$group + d$u_s_person)
  expect_equal(d$Y, 50 + 2 * d$group + d$u_Y_person + d$s * d$time - d$time^2 + d$e_Y)
  expect_false(any(c("e_time", "e_group") %in% names(d)))
})

test_that("vectors have the values of every cluster", {
  group <- rep(0:1, 15)
  d <- sim_multilevel(growth, sizes, values = list(time = c(0, 1, 3, 6), group = group), reps = 2)
  expect_equal(d$time, rep(c(0, 1, 3, 6), 60))
  expect_equal(d$group, rep(rep(group, each = 4), 2))
})

test_that("functions are called once per cluster, and once at the highest level", {
  given <- list(time = NULL, group = NULL, X = NULL)
  spy <- function(name) \(k) {
    given[[name]] <<- c(given[[name]], k)
    seq_len(k)
  }
  m <- quiet("level: a\n Y ~ 1*time\nlevel: b\n Y ~ 1*X\nlevel: c\n Y ~ 1*group")
  d <- sim(m, list(c = 2, b = c(1, 2), a = c(3, 1, 4)),
           values = list(time = spy("time"), X = spy("X"), group = spy("group")))
  expect_equal(given, list(time = c(3, 1, 4), group = 2, X = c(1, 2)))
  expect_equal(d$time, c(1:3, 1, 1:4))
  expect_equal(d$X, rep(c(1, 1, 2), c(3, 1, 4)))
  expect_equal(d$group, d$c)
})

test_that("a model with one level can have supplied values", {
  d <- sim_multilevel(quiet("level: a\n Y ~ 2*X"), list(a = 10), values = list(X = 1:10))
  expect_equal(d$Y, 2 * (1:10) + d$e_Y)
})

test_that("the order of `values` does not change the data", {
  v <- list(time = \(k) runif(k), group = \(k) rnorm(k))
  set.seed(2); a <- sim(growth, sizes, values = v)
  set.seed(2); b <- sim(growth, sizes, values = rev(v))
  expect_identical(a, b)
})

test_that("supplied variables are not listed as having an assumed variance", {
  text <- "level: a\n Y ~ 2*X + 1*Z\n Y ~~ 1*Y"
  msg <- capture_messages(sim_multilevel(text, list(a = 5), values = list(X = 1:5)))
  expect_match(msg, "1 at the a level: Z\n")
  expect_no_message(sim_multilevel("level: a\n Y ~ 2*X\n Y ~~ 1*Y", list(a = 5), values = list(X = 1:5)))
})

test_that("supplied values are not centered", {
  m <- quiet(two("Y ~ 2*X + 1*time", "X ~~ 1*X"))
  d <- sim(m, list(class = 5, student = 3), values = list(time = 1:3), center = TRUE)
  expect_equal(d$Y, 2 * d$e_X + d$time + d$e_Y)
})

test_that("true means of supplied values are refused", {
  n <- list(class = 5, student = 3)
  v <- list(X = 1:3)
  expect_error(sim(two("Y ~ 1*X", "Y ~ 1*X"), n, v), "true class mean of `X`, which is not known")
  through <- two("M ~ 1*X\n Y ~ 0*M", "Y ~ 1*M")
  expect_error(sim(through, n, v), "true class mean of `X`")
  expect_error(sim(through, n, v, center = TRUE), "true class mean of `X`")
})

test_that("problems with `values` are refused", {
  refuse <- function(v, message, m = growth) expect_error(sim_multilevel(m, sizes, values = v), message)
  refuse(1:4, "must be a list named by variable")
  refuse(list(1:4), "must be a list named by variable")
  refuse(list(time = 0:3, time = 0:3), "must be a list named by variable")
  refuse(list(tine = 0:3), "`tine` is not a variable")
  refuse(list(s = 0:3), "is a random slope")
  refuse(list(Y = 0:3), "`Y` has an equation")
  refuse(list(time = 0:2), "has 3 values, but there is a group of 4 units at the occasion level")
  refuse(list(time = \(k) 1), "returned 1 values for a group of 4 units")
  refuse(list(time = \(k) rep(NA_real_, k)), "returned missing or infinite")
  refuse(list(time = c(0, 1, 2, NA)), "has missing or infinite")
  refuse(list(group = \(k) rep("a", k)), "class character, not numbers")
  refuse(list(group = factor(1:30)), "class factor, not numbers")
  own <- \(x) quiet(paste0("level: occasion\n Y ~ 1*time + 1*Z\n ", x, "\nlevel: person\n Y ~ 1*n_occasion\n Y ~~ 1*Y"))
  refuse(list(n_occasion = 1:30), "Set sizes with `n`", own(""))
  refuse(list(time = 0:3), "has a variance at the occasion level", own("time ~~ 2*time"))
  refuse(list(time = 0:3), "has a covariance with `Z`", own("time ~~ .2*Z"))
})
