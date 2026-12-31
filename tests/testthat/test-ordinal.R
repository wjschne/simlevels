rating <- two(
  "Rating | -1*t1 + 0*t2 + 1.5*t3
   Rating ~ rv('s')*Vocab
   Y ~ .5*Rating",
  "Rating ~ .4*Consc
   s ~ .5*1 + .2*Consc
   Rating ~~ .3*Rating + cor(.2)*s
   s ~~ .1*s"
)
m <- quiet(rating)
probabilities <- function(eta, cuts, f = plogis) diff(c(0, f(cuts - eta), 1))

test_that("the linear predictor equals the equations, and values are used as numbers", {
  set.seed(1)
  d <- sim(m, list(class = 30, student = 20))
  expect_setequal(d$Rating, 1:4)
  expect_equal(d$eta_Rating, .4 * d$Consc + d$u_Rating_class + d$s * d$Vocab)
  expect_equal(d$Y, .5 * d$Rating + d$e_Y)
  expect_false("e_Rating" %in% names(d))
})

test_that("categories have the probabilities of the model", {
  # Uniform numbers that are evenly spaced give the exact proportions
  u <- (seq_len(1e5) - .5) / 1e5
  cuts <- c(-1, 0, 1.5)
  inverse <- list(logit = plogis, probit = pnorm, cauchit = pcauchy)
  for (link in names(inverse)) {
    for (eta in c(-2, 0, .7)) {
      y <- draw_categories(u, rep(eta, length(u)), list(link = link), cuts)
      expect_equal(tabulate(y, 4) / length(u), probabilities(eta, cuts, inverse[[link]]), tolerance = 1e-4)
    }
  }
  set.seed(2)
  d <- sim(quiet("level: a\n R | -1*t1 + 0*t2 + 1.5*t3"), list(a = 1e5))
  expect_equal(tabulate(d$R) / 1e5, probabilities(0, cuts), tolerance = .02)
})

test_that("one threshold at 0 gives the data of a binary variable", {
  text <- \(cut) two(paste0("Y ~ .8*X\n X ~~ 1*X", cut), "Y ~ .5*C\n Y ~~ 1*Y\n C ~~ 1*C")
  for (link in ordinal_links) {
    set.seed(3); a <- sim(quiet(text(""), list(Y = binomial(link))), list(class = 20, student = 10))
    set.seed(3); b <- sim(quiet(text("\n Y | 0*t1"), list(Y = binomial(link))), list(class = 20, student = 10))
    expect_equal(b$Y, a$Y + 1)
    expect_equal(b[names(b) != "Y"], a[names(a) != "Y"])
  }
})

test_that("the probit link cuts a normal variable, as in lavaan", {
  set.seed(4)
  d <- sim(quiet("level: a\n Y | -.5*t1 + 1*t2\n Y ~ .6*X\n X ~~ 1*X", list(Y = binomial("probit"))), list(a = 2e5))
  # The latent variable has a variance of .6^2 + 1
  expect_equal(tabulate(d$Y) / 2e5, probabilities(0, c(-.5, 1) / sqrt(1.36), pnorm), tolerance = .01)
})

test_that("a cumulative model recovers the thresholds and effects", {
  skip_if_not_installed("MASS")
  set.seed(5)
  d <- sim(quiet("level: a\n Y | -1*t1 + .5*t2 + 2*t3\n Y ~ .7*X\n X ~~ 1*X"), list(a = 50000))
  fit <- MASS::polr(factor(Y) ~ X, d)
  expect_equal(unname(c(coef(fit), fit$zeta)), c(.7, -1, .5, 2), tolerance = .05)
})

test_that("variables above the lowest level can be ordinal", {
  high <- quiet(two("Y ~ 1*X", "R | 0*t1 + 1*t2\n R ~ .5*C\n Y ~ 2*R"))
  d <- sim(high, list(class = 50, student = 3))
  expect_setequal(d$R, 1:3)
  expect_equal(d$eta_R, .5 * d$C)
  expect_true(all(tapply(d$R, d$class, \(x) length(unique(x))) == 1))
})

test_that("neither the order of the equations nor of the thresholds changes the data", {
  text <- \(a, b) paste("level: a\n", a, "\n", b, "\n X ~~ 1*X")
  a <- quiet(text("R | 0*t1 + 1*t2\n R ~ .3*X", "B ~ .5*R"), list(B = binomial))
  b <- quiet(text("B ~ .5*R\n R ~ .3*X", "R | 1*t2\n R | 0*t1"), list(B = binomial))
  set.seed(6); x <- sim(a, list(a = 50))
  set.seed(6); y <- sim(b, list(a = 50))
  expect_equal(x, y[names(x)])
})

test_that("standardized models can have ordinal outcomes, and keep their links when centered", {
  s <- quiet(two("Read ~ .4*Vocab\n R | -1*t1 + 1*t2\n R ~ .5*Read", "Vocab ~~ .2*Vocab\n R ~~ .3*R"),
             list(R = binomial("probit")), standardized = TRUE)
  expect_equal(diag(s$cov$student)[["Read"]], 1 - .16)
  set.seed(7)
  d <- sim(s, list(class = 10, student = 10), center = TRUE)
  expect_setequal(d$R, 1:3)
  expect_error(quiet(two("R | 0*t1\n Read ~ .4*R"), standardized = TRUE), "binary, ordinal, and count variables")
})

test_that("problems with thresholds are refused", {
  refuse <- function(student, message, class = "", ...) expect_error(quiet(two(student, class), ...), message)
  refuse("R | 1*x1", "named t1, t2, and so on, not `x1`")
  refuse("R | 1*t1:t2", "named t1, t2")
  refuse("R | t1", "needs a number. Missing in `R \\| t1`")
  refuse("R | a*t1", "needs a number")
  refuse("R | cor(.2)*t1", "needs a number")
  refuse("R | rv('a')*t1", "needs a number")
  refuse("R | 1*t1\n R | 2*t1", "specified multiple times")
  refuse("R | 1*t1 + 2*t3", "none left out. `t2` is missing")
  refuse("R | 1*t1 + 1*t2", "must increase, but t1 is 1 and t2 is 1")
  refuse("R | 2*t1 + 1*t2", "must increase")
  refuse("R | 1*t1 - 2*t2", "cannot be subtracted")
  refuse("R | 1*t1", "more than one level: student, class", "R | 2*t2")
  refuse("R ~ 1*X", "must be at the student level, where `R` belongs", "R | 1*t1")
  refuse("R | 1*t1\n R ~ 2*1", "cannot have an intercept \\(`R ~ 2\\*1`\\)")
  refuse("R | 1*t1", "cannot have an intercept", "R ~ 2*1 + 1*C")
  refuse("Y ~ rv('s')*X", "it is a random slope", "s ~ 1*1\n s | 1*t1")
  refuse("Y ~ 1*X", "it is a cluster size", "Y ~ 1*n_student\n n_student | 1*t1")
  refuse("R | 1*t1\n R ~~ 1*R", "no residual at the student level")
  refuse("R | 1*t1\n Y ~ 1*R", "true class mean of `R`", "Y ~ 1*R")
  refuse("R | 1*t1", "must be `binomial` with one of the links", family = list(R = poisson))
  refuse("R | 1*t1", "logit, probit, cauchit", family = list(R = binomial("cloglog")))
  expect_error(sim(quiet(two("R | 1*t1")), list(class = 2, student = 3), values = list(R = 1:3)), "has thresholds in the model")
})

test_that("a two-category variable has the information of a binary one", {
  eta <- c(-2, 0, 1.3)
  for (link in ordinal_links) {
    expect_equal(category_information(eta, list(link = link), 0), unit_information(eta, list(family = "binomial", link = link)))
  }
  # The expected squared slope of the log-likelihood
  cuts <- c(-1, .5, 2)
  h <- 1e-5
  by_hand <- vapply(eta, function(x) {
    slope <- (log(probabilities(x + h, cuts)) - log(probabilities(x - h, cuts))) / (2 * h)
    sum(probabilities(x, cuts) * slope^2)
  }, 1)
  expect_equal(category_information(eta, list(link = "logit"), cuts), by_hand, tolerance = 1e-6)
  weak <- quiet(two("Y | 0*t1 + 1*t2", "Y ~~ .01*Y"))
  expect_warning(sim_multilevel(weak, list(class = 20, student = 10)), class = "simlevels_singular")
})

test_that("ordinal variables are described with their thresholds", {
  expect_snapshot(print(m))
  expect_snapshot(print(get_equations(m)))
  one <- quiet(two("R | 0*t1 + 1*t2\n R ~ .5*X", "R ~~ 1*R"), list(R = binomial("probit")))
  expect_snapshot(print(get_equations(one, numbered = TRUE)))
  p <- get_parameters(m)
  expect_equal(p$value[p$type == "threshold"], c(-1, 0, 1.5))
  expect_equal(p$term[p$type == "threshold"], c("t1", "t2", "t3"))
})

test_that("tables have thresholds after the effects, as apa7 does", {
  skip_if_not_installed("apa7")
  d <- apa_population(m, "Rating")
  label <- trim_spaces(d$Variable)
  expect_equal(label[5:7], c("1|2", "2|3", "3|4"))
  expect_equal(trim_spaces(gsub("\u2212", "-", d$Population[5:7])), c("-1.00", "0.00", "1.50"))
  expect_equal(sum(grepl("^[0-9]\\|[0-9]$", trim_spaces(apa_population(m)$Variable))), 3)
  only <- apa_population(quiet("level: a\n R | 0*t1 + 1*t2"), "R")
  expect_equal(trim_spaces(only$Variable), c("1|2", "2|3"))
})

test_that("population values have the names that clmm gives", {
  skip_if_not_installed("ordinal")
  set.seed(8)
  d <- sim(m, list(class = 60, student = 20), errors = FALSE)
  fit <- suppressWarnings(ordinal::clmm(get_formula(m, "Rating"), data = d, nAGQ = 1))
  p <- get_parameters(m, "Rating")
  expect_equal(p$term[p$type %in% c("threshold", "fixed")], names(coef(fit)))
  expect_equal(p$term[p$type == "variance"], rownames(ordinal::VarCorr(fit)$class))
})
