dropout <- '
level: student
  Absences ~ 5*1 + -.9*GPA
  Dropout ~ rv("s")*Absences + -.6*GPA
level: school
  Dropout ~ -4*1 + -1*Group
  s ~ .7*1
  Dropout ~~ 4*Dropout + cor(.3)*s
  s ~~ .1*s
  Group ~~ 1*Group
'
families <- list(Absences = poisson("identity"), Dropout = binomial)
m <- quiet(dropout, families)
gpa <- list(GPA = \(k) runif(k, 0, 4))
n <- list(school = 60, student = 30)

test_that("linear predictors equal the equations", {
  set.seed(1)
  d <- sim(m, n, values = gpa)
  expect_equal(d$eta_Absences, 5 - .9 * d$GPA)
  expect_equal(d$eta_Dropout, -4 - d$Group + d$u_Dropout_school + d$s * d$Absences - .6 * d$GPA)
  expect_setequal(d$Dropout, 0:1)
  expect_true(all(d$Absences >= 0 & d$Absences == round(d$Absences)))
  expect_false(any(c("e_Dropout", "e_Absences") %in% names(d)))
  expect_named(sim(m, n, values = gpa, errors = FALSE), c("school", "Absences", "Dropout", "Group", "GPA", "n_student"))
})

test_that("values have the expected value and variance of each family and link", {
  draw <- function(family, mean) {
    d <- sim(quiet(paste0("level: a\n Y ~ ", mean, "*1"), list(Y = family)), list(a = 1e5))
    c(mean(d$Y), var(d$Y))
  }
  set.seed(2)
  p <- c(logit = plogis(-.5), probit = pnorm(-.5), cloglog = 1 - exp(-exp(-.5)), cauchit = pcauchy(-.5), log = exp(-.5))
  for (link in names(p)) {
    expect_equal(draw(binomial(link), -.5), unname(c(p[link], p[link] * (1 - p[link]))), tolerance = .02)
  }
  mu <- c(log = exp(1.2), identity = 1.2, sqrt = 1.2^2)
  for (link in names(mu)) expect_equal(draw(poisson(link), 1.2), unname(mu[c(link, link)]), tolerance = .02)
})

test_that("a glm recovers the effects on and of binary and count variables", {
  one <- quiet("level: a\n C ~ .5*1 + .3*X\n B ~ -1*1 + .5*C\n Y ~ 2*B + 1*C\n X ~~ 1*X\n Y ~~ 1*Y",
               list(B = "binomial", C = "poisson"))
  set.seed(3)
  d <- sim(one, list(a = 50000))
  expect_equal(unname(coef(glm(C ~ X, poisson, d))), c(.5, .3), tolerance = .05)
  expect_equal(unname(coef(glm(B ~ C, binomial, d))), c(-1, .5), tolerance = .05)
  expect_equal(unname(coef(lm(Y ~ B + C, d))), c(0, 2, 1), tolerance = .05)
})

test_that("variables above the lowest level can be binary or counts", {
  high <- quiet(two("Y ~ 1*X", "Y ~ 2*B\n B ~ .5*C"), list(B = binomial))
  d <- sim(high, list(class = 50, student = 3))
  expect_setequal(d$B, 0:1)
  expect_equal(d$eta_B, .5 * d$C)
  expect_equal(d$Y, d$X + 2 * d$B + d$e_Y)
})

test_that("neither the order of the equations nor of `family` changes the data", {
  text <- \(a, b) paste("level: a\n", a, "\n", b, "\n X ~~ 1*X")
  a <- quiet(text("C ~ .3*X", "B ~ .5*C"), list(B = binomial, C = poisson))
  b <- quiet(text("B ~ .5*C", "C ~ .3*X"), list(C = poisson, B = binomial))
  set.seed(4); x <- sim(a, list(a = 50))
  set.seed(4); y <- sim(b, list(a = 50))
  expect_equal(x, y[names(x)])
})

test_that("binary and count predictors are not centered", {
  d <- sim(quiet(two("Y ~ 2*C + 1*X", "X ~~ 1*X"), list(C = poisson)), list(class = 5, student = 4), center = TRUE)
  expect_equal(d$Y, 2 * d$C + d$e_X + d$e_Y)
})

test_that("true means of binary and count variables are refused", {
  expect_error(quiet(two("Y ~ 1*C", "Y ~ 1*C"), list(C = poisson)), "true class mean of `C`, which is not supported yet")
  expect_error(quiet(two("X ~ 1*C\n Y ~ 0*X", "Y ~ 1*X"), list(C = poisson)), "true class mean of `C`")
  through <- quiet(two("X ~ 1*C\n Y ~ 1*X", ""), list(C = poisson))
  expect_error(sim(through, list(class = 3, student = 3), center = TRUE), "true class mean of `C`")
})

test_that("problems with `family` are refused", {
  text <- two("Y ~ rv('s')*X + 1*Z", "s ~ 1*1\n Y ~ 1*n_student")
  refuse <- function(family, message, m = text) expect_error(quiet(m, family), message)
  refuse(binomial, "must be a list named by variable")
  refuse(binomial(), "must be a list named by variable")
  refuse(list(binomial), "must be a list named by variable")
  refuse(list(Q = binomial), "`Q` is not a variable")
  refuse(list(s = binomial), "is a random slope")
  refuse(list(n_student = poisson), "is a cluster size")
  refuse(list(Y = gaussian), "must be `binomial` or `poisson`")
  refuse(list(Y = "normal"), "must be `binomial` or `poisson`")
  refuse(list(Y = quasipoisson), "must be `binomial` or `poisson`")
  refuse(list(Y = poisson(link = make.link("inverse"))), "links for poisson are log, identity, sqrt")
  refuse(list(Y = binomial), "no residual at the student level. Remove `Y ~~ Y`", two("Y ~ 1*X\n Y ~~ 2*Y"))
  refuse(list(Y = binomial), "no residual at the student level", two("Y ~ 1*Z\n X ~~ .2*Y"))
  expect_no_error(quiet(two("Y ~ 1*X\n Y ~~ 0*Y"), list(Y = binomial)))
  expect_error(ml_model(m, families), "already an `ml_model`")
  expect_error(sim(m, n, values = list(Absences = 1:30)), "has a family")
  negative <- quiet("level: a\n Y ~ -1*1", list(Y = poisson("identity")))
  expect_error(sim(negative, list(a = 4)), "expected value of `Y` is impossible for 4 of 4 units \\(e.g., -1\\)")
})

test_that("the message does not list residual variances that cannot exist", {
  msg <- capture_messages(ml_model("level: a\n Y ~ 1*X", list(Y = binomial)))
  expect_match(msg, "1 at the a level: X\n")
})

test_that("models with families are described on the scale of the link", {
  expect_snapshot(print(m))
  expect_snapshot(print(get_equations(m)))
  expect_snapshot(print(get_equations(m, combined = TRUE)))
  p <- get_parameters(m)
  expect_false(any(p$type == "variance" & p$level == "student" & p$outcome != "GPA"))
  expect_false("Residual" %in% get_parameters(m, "Dropout")$group)
})

test_that("tables of binary outcomes have no residual", {
  skip_if_not_installed("apa7")
  expect_false(any(grepl("Residual", apa_population(m, "Dropout")$Variable)))
  expect_no_error(apa_population(m))
})

test_that("population values have the names that glmer gives", {
  skip_if_not_installed("lme4")
  set.seed(5)
  d <- sim(m, list(school = 80, student = 25), values = gpa, errors = FALSE)
  fit <- suppressWarnings(suppressMessages(lme4::glmer(
    get_formula(m, "Dropout"), d, family = binomial, nAGQ = 0
  )))
  p <- get_parameters(m, "Dropout")
  expect_equal(p$term[p$type == "fixed"], names(lme4::fixef(fit)))
  v <- as.data.frame(lme4::VarCorr(fit))
  expect_equal(p$term[p$type != "fixed"], v$var1)
})

test_that("the risk of a singular fit uses the information of the family", {
  weak <- quiet(two("Y ~ 0*1", "Y ~~ .01*Y"), list(Y = binomial))
  expect_warning(sim_multilevel(weak, list(class = 20, student = 10)), class = "simlevels_singular")
  strong <- quiet(two("Y ~ 0*1", "Y ~~ 2*Y"), list(Y = binomial))
  expect_no_warning(sim_multilevel(strong, list(class = 50, student = 20)))
  # At a probability of .5, a unit has 1/4 of the information of one with a residual variance of 1
  expect_equal(unit_information(0, list(family = "binomial", link = "logit")), .25)
  expect_equal(unit_information(log(3), list(family = "poisson", link = "log")), 3)
})
