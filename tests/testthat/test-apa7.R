skip_if_not_installed("apa7")
plain <- function(x) trim_spaces(gsub("\u2212", "-", x))
value_of <- function(d, label) plain(d$Population[plain(d$Variable) == label])

test_that("the table of a model has every value, on the SD scale", {
  m <- quiet(example_models$reading)
  d <- apa_population(m)
  expect_s3_class(d, "apa7_tbl")
  expect_named(d, c("Variable", "Population"))
  expect_equal(value_of(d, "Constant"), c("500.00", "30.00"))
  expect_equal(value_of(d, "Consc"), c("20.00", "-4.00"))
  expect_equal(value_of(d, "Residual (*SD*)"), c("50.00", "25.00", "10.00"))
  expect_equal(value_of(d, "*r* (Reading, Vocab slope)"), "-.40")
  expect_equal(value_of(d, "Vocab"), "random")
  expect_equal(apa7::apa_parameters(m), d)
  # apa7 pads numbers by the width of a font, which differs across computers
  three <- as.data.frame(apa_population(quiet(example_models$three_levels)))
  three$Population <- gsub("[\u2007\u2008\u200a]", "", three$Population)
  expect_snapshot(three)
})

test_that("the table of an outcome has the mixed model", {
  m <- quiet(example_models$three_levels)
  d <- apa_population(m, "Skill")
  expect_equal(value_of(d, "Practice"), c("5.00", "1.00", "0.71"))
  expect_equal(value_of(d, "Practice^2^"), "-2.00")
  expect_equal(value_of(d, "Practice \u00d7 Consc"), "1.50")
  expect_equal(value_of(d, "*r* (Constant, Practice)"), c(".00", ".00"))
  expect_equal(value_of(d, "Residual"), "5.00")
  # without random effects
  d <- apa_population(quiet(example_models$path), "Consc")
  expect_equal(plain(d$Variable), c("Constant", "Resources", "Residual (*SD*)"))
})

test_that("population values are beside the estimates of the same terms", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("pbkrtest")
  m <- quiet(example_models$three_levels)
  set.seed(1)
  d <- no_singular(suppressMessages(sim_multilevel(m, list(school = 20, class = 4, student = 8), errors = FALSE)))
  # The terms are in another order than in get_formula(), and one is missing
  fit <- suppressMessages(suppressWarnings(lme4::lmer(
    Skill ~ Consc * Practice + I(Practice^2) + (1 + Practice | class) + (1 + Practice | school), d
  )))
  x <- apa_population(m, fit = fit)
  theirs <- apa7::apa_parameters(fit)
  expect_equal(as.data.frame(x)[names(x) != "Population"], as.data.frame(theirs), ignore_attr = TRUE)
  expect_equal(apa7::apa_note(x), apa7::apa_note(theirs))
  expect_equal(value_of(x, "Consc"), "3.00")
  expect_equal(value_of(x, "Practice"), c("5.00", "1.00", "0.71"))
  expect_equal(value_of(x, "Consc \u00d7 Practice"), "1.50")
  expect_equal(value_of(x, "Residual"), "5.00")
  # A term that is not in the population model has no value
  d$Extra <- rnorm(nrow(d))
  fit <- suppressMessages(suppressWarnings(lme4::lmer(Skill ~ Practice + Extra + (1 | class), d)))
  x <- apa_population(m, fit = fit)
  expect_equal(value_of(x, "Extra"), "")
  expect_equal(value_of(x, "Practice"), "5.00")
})

test_that("lm() fits work", {
  m <- quiet(example_models$path)
  set.seed(1)
  d <- sim_multilevel(m, list(class = 20, student = 8))
  x <- apa_population(m, fit = lm(get_formula(m, "Vocab"), d))
  expect_equal(plain(x$Population), c("0.00", "0.40", "0.30"))
})

test_that("glmer() fits work, on the scale of the link", {
  skip_if_not_installed("lme4")
  m <- quiet(two(
    "Pass ~ rv('s')*X\nVisits ~ .3*X\nX ~~ 1*X",
    "Pass ~ -.5*1 + .6*C\ns ~ .7*1 + .3*C\nPass ~~ .49*Pass + cor(.3)*s\ns ~~ .25*s
     Visits ~ 1*1\nVisits ~~ .16*Visits\nC ~~ 1*C"
  ), family = list(Pass = binomial, Visits = poisson))
  set.seed(1)
  d <- no_singular(sim_multilevel(m, list(class = 40, student = 15), errors = FALSE))
  fit <- suppressMessages(suppressWarnings(lme4::glmer(get_formula(m, "Pass"), d, family = binomial)))
  x <- apa_population(m, fit = fit)
  theirs <- apa7::apa_parameters(fit)
  expect_equal(as.data.frame(x)[names(x) != "Population"], as.data.frame(theirs), ignore_attr = TRUE)
  expect_equal(apa7::apa_note(x), apa7::apa_note(theirs))
  expect_true("*OR*" %in% names(x))
  expect_equal(value_of(x, "Constant"), c("-0.50", "0.70"))
  expect_equal(value_of(x, "X"), c("0.70", "0.50"))
  expect_equal(value_of(x, "X \u00d7 C"), "0.30")
  expect_equal(value_of(x, "*r* (Constant, X)"), ".30")
  fit <- lme4::glmer(get_formula(m, "Visits"), d, family = poisson)
  x <- apa_population(m, fit = fit)
  expect_equal(value_of(x, "Constant"), c("1.00", "0.40"))
  expect_equal(value_of(x, "X"), "0.30")
})

test_that("glm() fits work", {
  m <- quiet("level: a\nB ~ -.5*1 + .7*X + .2*X:Z\nK ~ 1*1 + .3*X", family = list(B = binomial, K = poisson))
  set.seed(1)
  d <- sim_multilevel(m, list(a = 300))
  x <- apa_population(m, fit = glm(B ~ X * Z, binomial, d))
  expect_equal(plain(x$Population), c("-0.50", "0.70", "0.00", "0.20"))
  for (f in list(poisson, quasipoisson)) {
    x <- apa_population(m, fit = glm(K ~ X, f, d))
    expect_equal(plain(x$Population), c("1.00", "0.30"))
  }
  # A normal variable can be fit with glm(), too
  expect_equal(plain(apa_population(m, fit = glm(X ~ 1, gaussian, d))$Population)[1], "0.00")
})

test_that("a fit on another scale than the model is refused", {
  m <- quiet("level: a\nB ~ -.5*1 + .7*X\nY ~ .3*X", family = list(B = binomial("probit")))
  set.seed(1)
  d <- sim_multilevel(m, list(a = 50))
  expect_error(apa_population(m, fit = lm(B ~ X, d)), "different scales.*`B` is binomial with the probit link.*gaussian")
  expect_error(apa_population(m, fit = glm(B ~ X, binomial, d)), "binomial with the logit link")
  expect_no_error(apa_population(m, fit = glm(B ~ X, binomial("probit"), d)))
  expect_error(apa_population(m, fit = lm(Y ~ X, d), random_scale = "variance"), "standard deviations")
})

test_that("labels replace names, including those of slopes", {
  m <- quiet(example_models$reading)
  d <- apa_population(m, labels = c(Consc = "Conscientiousness", s_vocab = "Payoff", class = "Teacher"))
  expect_true(all(c("Teacher level", "Payoff", "Conscientiousness") %in% plain(d$Variable)))
  # Two slopes of the same predictor are told apart
  d <- apa_population(quiet(two("Y ~ rv('a')*X\n Z ~ rv('b')*X", "a ~ 1*1\n b ~ 1*1")))
  expect_true(all(c("X slope for Y", "X slope for Z") %in% plain(d$Variable)))
})

test_that("problems are explained", {
  m <- quiet(example_models$reading)
  expect_error(apa_population(m, "Nope"), "one variable")
  expect_error(apa_population(m, labels = "a"), "named character vector")
  expect_error(apa_population(m, labels = c(Nope = "a")), "not in the model: Nope")
  expect_error(apa_population(m, fit = 1), "lmer")
  expect_error(apa_population(m, "Reading", starred = "p"), "only with `fit`")
  expect_error(apa_population(m, "Vocab", fit = lm(Reading ~ 1, data.frame(Reading = 1:3))), "outcome of `fit` is Reading")
})
