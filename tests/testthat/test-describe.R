formula_text <- function(...) paste(trimws(deparse(get_formula(...), width.cutoff = 500)), collapse = " ")

# With no random effects or residuals for the outcome and its slopes, the
# design matrix times the population values must equal the simulated outcome
expect_exact <- function(m, outcome, n) {
  d <- suppressMessages(sim_multilevel(m, n, errors = FALSE))
  p <- get_parameters(m, outcome)
  x <- stats::model.matrix(get_formula(m, outcome), d)
  expect_equal(colnames(x), p$term[p$type == "fixed"])
  expect_equal(as.vector(x %*% p$value[p$type == "fixed"]), d[[outcome]])
}

test_that("formulas have cross-level interactions and random slopes", {
  reading <- quiet(example_models$reading)
  expect_equal(formula_text(reading, "Reading"), "Reading ~ Vocab + Consc + Vocab:Consc + (1 + Vocab | class)")
  path <- quiet(example_models$path)
  expect_equal(formula_text(path, "Consc"), "Consc ~ Resources")
  expect_equal(formula_text(quiet(two("Y ~~ 1*Y", "Y ~~ 1*Y")), "Y"), "Y ~ 1 + (1 | class)")
  # a random slope without a random intercept
  expect_equal(formula_text(quiet(two("Y ~ rv('s')*X", "s ~~ 1*s")), "Y"), "Y ~ X + (0 + X | class)")
  expect_equal(
    formula_text(quiet(example_models$three_levels), "Skill"),
    paste(
      "Skill ~ Practice + Consc + Resources + I(Practice^2) + Practice:Consc + Practice:Resources +",
      "(1 + Practice | class) + (1 + Practice | school)"
    )
  )
})

test_that("lower-order terms are added with values of 0", {
  p <- get_parameters(quiet(two("Y ~ 3*X:X:Z", "Y ~ 1*1")), "Y")
  fixed <- p[p$type == "fixed", ]
  expect_equal(fixed$term, c("(Intercept)", "X", "Z", "I(X^2)", "X:Z", "Z:I(X^2)"))
  expect_equal(fixed$value, c(1, 0, 0, 0, 0, 3))
})

test_that("the formula and population values reproduce the outcome exactly", {
  set.seed(1)
  zero <- function(m, q) {
    m$cov <- lapply(m$cov, function(s) {
      here <- rownames(s) %in% q
      s[here, ] <- s[, here] <- 0
      s
    })
    m
  }
  three <- zero(quiet(example_models$three_levels), c("Skill", "s_prac"))
  expect_exact(three, "Skill", list(school = 8, class = 4, student = 6))
  path <- zero(quiet(example_models$path), c("Reading", "s_vocab", "s_ses", "Vocab"))
  expect_exact(path, "Reading", list(class = 30, student = \(k) sample(2:9, k, TRUE)))
  expect_exact(path, "Vocab", list(class = 30, student = 4))
  four <- zero(quiet("
    level: a
      Y ~ rv('s')*X + 2*X:Z + 1*X:X
    level: b
      s ~ rv('g')*B + 3*X2
      Y ~ 2*B:B
    level: c
      Y ~ 3*C:C2
    level: d
      g ~ 1*1 + 2*D
      g ~~ 1*g"), c("Y", "s", "g"))
  expect_exact(four, "Y", list(d = 4, c = 3, b = 4, a = 3))
  # the same term from equations at two levels has the sum of the values
  twice <- zero(quiet("
    level: a
      Y ~ rv('s')*X
    level: b
      s ~ 1*1 + 3*C
      Y ~ 4*1
    level: c
      s ~ 2*1 + 1*D
      Y ~ 5*1"), c("Y", "s"))
  expect_exact(twice, "Y", list(c = 4, b = 3, a = 3))
  expect_equal(get_parameters(twice, "Y")$value[1:2], c(9, 3))
  # a cluster mean, for a variable that does not vary within clusters
  mean_m <- zero(quiet(two("Y ~ 2*X", "X ~ 7*1\n X ~~ 1*X\n Y ~ 3*X")), "Y")
  mean_m$cov$student["X", "X"] <- 0
  expect_message(expect_exact(mean_m, "Y", list(class = 10, student = 3)), "observed cluster means")
})

test_that("cluster means are ave() in the formula", {
  m <- quiet(two("Y ~ 2*X", "Y ~ 3*X"))
  expect_equal(suppressMessages(formula_text(m, "Y")), "Y ~ X + ave(X, class)")
  expect_error(get_formula(quiet(two("X ~~ 1*X", "C ~ 3*X")), "C"), "true mean of a lower-level variable")
})

test_that("population values have the names that lme4 gives", {
  skip_if_not_installed("lme4")
  set.seed(2)
  m <- quiet(example_models$three_levels)
  d <- no_singular(suppressMessages(sim_multilevel(m, list(school = 15, class = 5, student = 8), errors = FALSE)))
  fit <- suppressWarnings(suppressMessages(lme4::lmer(get_formula(m, "Skill"), d)))
  p <- get_parameters(m, "Skill")
  expect_equal(p$term[p$type == "fixed"], names(lme4::fixef(fit)))
  v <- as.data.frame(lme4::VarCorr(fit))
  expect_equal(p$group[p$type != "fixed"], v$grp)
  expect_equal(p$term[p$type != "fixed"], v$var1)
  expect_equal(p$term2[p$type != "fixed"], v$var2)
})

test_that("the values of every equation are returned as written", {
  p <- get_parameters(quiet(example_models$reading))
  expect_s3_class(p, "tbl_df")
  expect_named(p, c("level", "outcome", "type", "term", "value"))
  get <- \(o, ty, te = NA) p$value[p$outcome == o & p$type == ty & (p$term %in% te)]
  expect_equal(get("s_vocab", "effect", "Consc"), -4)
  expect_equal(get("Reading", "mean"), 500)
  expect_equal(get("Reading", "variance"), c(2500, 625))
  expect_equal(p$value[p$type == "covariance"], -100)
})

test_that("random effect covariances are combined for the mixed model", {
  p <- get_parameters(quiet(example_models$reading), "Reading")
  expect_equal(p$value, c(500, 30, 20, -4, 625, 100, -100, 2500))
})

test_that("outcomes are checked", {
  m <- quiet(example_models$reading)
  expect_error(get_formula(m, "s_vocab"), "Reading, Vocab, Consc")
  expect_error(get_formula(m, c("Reading", "Vocab")), "one variable")
  expect_error(get_parameters(m, "Nope"), "one variable")
})
