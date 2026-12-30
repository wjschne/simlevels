sim <- function(...) no_singular(suppressMessages(sim_multilevel(...)))
constant_within <- function(x, id) all(tapply(x, id, \(v) length(unique(v))) == 1)

test_that("a two-level path model equals its equations", {
  set.seed(1)
  d <- sim(example_models$path, list(class = 40, student = \(k) rpois(k, 6)))
  expect_equal(d$Consc, .5 * d$Resources + d$e_Consc)
  expect_equal(d$s_vocab, 30 - 4 * d$Consc)
  expect_equal(d$Vocab, .3 * d$Consc + d$s_ses * d$SES + d$e_Vocab)
  expect_equal(
    d$Reading,
    500 + 20 * d$Consc - d$n_student + d$u_Reading_class + 5 * d$SES + d$s_vocab * d$Vocab + d$e_Reading
  )
  for (v in c("Resources", "Consc", "s_vocab", "u_Reading_class", "n_student")) {
    expect_true(constant_within(d[[v]], d$class))
  }
})

test_that("a three-level model with a quadratic equals its equations", {
  set.seed(2)
  d <- sim(example_models$three_levels, list(school = 9, class = \(k) rpois(k, 4), student = \(k) sample(3:7, k, TRUE)))
  expect_named(d, c(
    "school", "class", "Skill", "Practice", "Consc", "Resources", "n_student", "n_class", "s_prac",
    "u_Skill_school", "u_s_prac_school", "u_Skill_class", "e_Consc", "u_s_prac_class", "e_Skill"
  ))
  expect_equal(d$Consc, .5 * d$Resources + d$e_Consc)
  expect_equal(d$s_prac, 5 + d$Resources + d$u_s_prac_school + 1.5 * d$Consc + d$u_s_prac_class)
  expect_equal(
    d$Skill,
    50 + 4 * d$Resources + d$u_Skill_school + 3 * d$Consc + d$u_Skill_class +
      d$s_prac * d$Practice - 2 * d$Practice^2 + d$e_Skill
  )
  # classes are nested in schools, and IDs are unique
  expect_true(constant_within(d$school, d$class))
  expect_equal(as.vector(table(d$class)), d$n_student[!duplicated(d$class)])
  expect_equal(as.vector(tapply(d$class, d$school, \(x) length(unique(x)))), d$n_class[!duplicated(d$school)])
})

test_that("four levels, a slope with a slope, and interactions work", {
  set.seed(3)
  d <- sim("
    level: a
      Y ~ rv('s')*X + 2*X:Z
    level: b
      s ~ rv('g')*B
    level: c
      Y ~ 3*C:C2
    level: d
      g ~ 1*1 + 2*D
      g ~~ 1*g
  ", list(d = 3, c = 2, b = 4, a = 3))
  expect_equal(nrow(d), 3 * 2 * 4 * 3)
  expect_equal(d$g, 1 + 2 * d$D + d$u_g_d)
  expect_equal(d$s, d$g * d$B)
  expect_equal(d$Y, d$s * d$X + 2 * d$X * d$Z + 3 * d$C * d$C2 + d$e_Y)
})

test_that("a model with one level works", {
  set.seed(4)
  d <- sim("level: person\n Y ~ 10*1 + 2*X", list(person = 50))
  expect_named(d, c("Y", "X", "e_Y"))
  expect_equal(d$Y, 10 + 2 * d$X + d$e_Y)
})

test_that("effects of a lower-level variable are contextual unless centered", {
  m <- two("Y ~ 2*X", "X ~ 7*1\n X ~~ 1*X\n Y ~ 3*X")
  set.seed(5); raw <- sim(m, list(class = 20, student = 3))
  x_mean <- 7 + raw$u_X_class
  expect_equal(raw$Y, 2 * raw$X + 3 * x_mean + raw$e_Y)
  set.seed(5); centered <- sim(m, list(class = 20, student = 3), center = TRUE)
  expect_equal(centered$X, raw$X)
  expect_equal(centered$Y, 2 * (raw$X - x_mean) + 3 * x_mean + raw$e_Y)
})

test_that("true cluster means include what reaches a variable through its predictors", {
  m <- "
    level: a
      M ~ rv('s')*X
      Y ~ 0*X
    level: b
      X ~~ 1*X
      s ~ 2*1
      s ~~ 1*s
      Y ~ 3*M
    level: c
      X ~ 5*1
      X ~~ 1*X
      Y ~ 4*X"
  set.seed(6); d <- sim(m, list(c = 6, b = 3, a = 2))
  x_b <- 5 + d$u_X_c + d$u_X_b
  expect_equal(d$Y, 3 * d$s * x_b + 4 * (5 + d$u_X_c) + d$e_Y)
  # Centered: the b mean of M is only its own intercept, 0, and X is not a predictor at b
  set.seed(6); d <- sim(m, list(c = 6, b = 3, a = 2), center = TRUE)
  expect_equal(d$Y, 4 * (5 + d$u_X_c) + d$e_Y)
})

test_that("a true cluster mean is the mean of a very large cluster", {
  m <- "level: a\n M ~ rv('s')*X + 1*1\nlevel: b\n X ~~ 1*X\n s ~ 2*1\n s ~~ 1*s\n C ~ 1*M\n C ~~ 0*C"
  set.seed(7); d <- sim(m, list(b = 5, a = 40000))
  expect_lt(max(abs(tapply(d$M, d$b, mean) - tapply(d$C, d$b, mean))), .08)
})

test_that("the residuals have the covariances of the model", {
  set.seed(8)
  d <- sim(example_models$reading, list(class = 40000, student = 1))
  s <- cov(cbind(d$u_Reading_class, d$u_s_vocab_class))
  expect_equal(s, matrix(c(625, -100, -100, 100), 2), tolerance = .04)
  expect_equal(var(d$e_Reading), 2500, tolerance = .04)
})

test_that("the order of equations does not change the data", {
  flip <- function(m) {
    blocks <- strsplit(trimws(gsub("\nlevel:", "@level:", trimws(m))), "@")[[1]]
    paste(vapply(blocks, function(b) {
      x <- strsplit(trimws(b), "\n")[[1]]
      paste(c(x[1], rev(x[-1])), collapse = "\n")
    }, ""), collapse = "\n")
  }
  n <- list(school = 4, class = 3, student = 5)
  m <- example_models$three_levels
  expect_false(flip(m) == m)
  set.seed(9); a <- sim(m, n)
  set.seed(9); b <- sim(flip(m), n)
  expect_equal(a, b[names(a)])
})

test_that("replications are data sets in one tibble", {
  m <- quiet(example_models$reading)
  set.seed(10)
  d <- no_singular(sim_multilevel(m, list(class = 5, student = \(k) rpois(k, 6)), reps = 3))
  expect_s3_class(d, "tbl_df")
  expect_equal(names(d)[1:2], c("rep", "class"))
  expect_equal(unique(d$rep), 1:3)
  expect_equal(as.vector(tapply(d$class, d$rep, max)), c(5, 5, 5))
  # the first is what one replication gives, and the others differ
  set.seed(10); one <- no_singular(sim_multilevel(m, list(class = 5, student = \(k) rpois(k, 6))))
  expect_equal(d[d$rep == 1, -1], one)
  expect_equal(length(unique(d$Consc)), 15)
  expect_false("rep" %in% names(one))
})

test_that("residuals are returned for variables with any other source of variation", {
  # X has a random effect but no predictors, and Z has neither
  d <- sim(two("Y ~ 1*X + 1*Z", "X ~ 3*1\n X ~~ 1*X"), list(class = 5, student = 4))
  expect_equal(d$X, 3 + d$u_X_class + d$e_X)
  expect_false("e_Z" %in% names(d))
})

test_that("errors = FALSE leaves out only the errors", {
  n <- list(class = 5, student = 4)
  set.seed(11); a <- sim(example_models$reading, n)
  set.seed(11); b <- sim(example_models$reading, n, errors = FALSE)
  expect_named(b, c("class", "Reading", "Vocab", "Consc", "n_student"))
  expect_equal(a[names(b)], b)
})

test_that("column names cannot clash", {
  m <- two("Y ~ 1*X\n e_Y ~ 1*X", "Y ~ 1*C")
  expect_error(sim(m, list(class = 5, student = 4)), "named `e_Y`")
  expect_no_error(sim(m, list(class = 5, student = 4), errors = FALSE))
})

test_that("arguments are checked", {
  m <- quiet(example_models$reading)
  n <- list(class = 5, student = 4)
  expect_error(sim_multilevel(m, n, reps = 0), "`reps`")
  expect_error(sim_multilevel(m, n, errors = NA), "`errors`")
  expect_error(sim_multilevel(m, n, center = "yes"), "`center`")
  expect_error(sim_multilevel(m, n, min_size = 0), "`min_size`")
  # centering makes a mean necessary that is not supported yet
  m <- quiet(two("Y ~ 1*M\n M ~ 1*X:X", "Y ~ 1*C"))
  expect_no_error(sim_multilevel(m, n))
  expect_error(sim_multilevel(m, n, center = TRUE), "true class mean of `M`")
})
