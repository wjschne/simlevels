slope_model <- function(v) {
  quiet(two("Y ~ rv('s')*X\n Y ~~ 2500*Y", paste0("s ~ 30*1\n Y ~~ 625*Y\n s ~~ ", v, "*s")))
}
n <- list(class = 200, student = 28)

test_that("a design that is likely to give singular fits has a warning", {
  set.seed(1)
  expect_warning(sim_multilevel(slope_model(.16), n), "singular fits:\n  Y: about [45][0-9]% of data sets",
                 class = "simlevels_singular")
  expect_no_warning(sim_multilevel(slope_model(100), n))
  # once, however many data sets there are
  w <- capture_warnings(sim_multilevel(slope_model(.16), list(class = 20, student = 10), reps = 3))
  expect_length(w, 1)
  expect_no_warning(sim_multilevel(slope_model(.16), n, center = TRUE))
  expect_no_warning(sim_multilevel("level: a\n Y ~ 1*X\n Y ~~ 1*Y\n X ~~ 1*X", list(a = 5)))
})

test_that("the check does not change the random numbers", {
  m <- slope_model(.16)
  small <- list(class = 10, student = 5)
  set.seed(2); a <- no_singular(sim_multilevel(m, small)); after_a <- runif(1)
  set.seed(2); b <- with_mocked_bindings(sim_multilevel(m, small), warn_singular = \(...) NULL); after_b <- runif(1)
  expect_identical(a, b)
  expect_identical(after_a, after_b)
})

test_that("the risk of a random intercept in a balanced design is exact", {
  # ANOVA estimate: negative if the F ratio is less than 1
  m <- quiet(two("Y ~ 0*1\n Y ~~ 1*Y", "Y ~~ .05*Y"))
  d <- no_singular(sim_multilevel(m, list(class = 30, student = 10)))
  expect_equal(singular_risk(m, d)$risk, pchisq(29 / 1.5, 29))
})

test_that("the joint risk agrees with simulated covariance matrices", {
  g <- matrix(c(.5, .1, .1, .3), 2)
  info <- matrix(c(2, .3, .3, 1.5), 2)
  v <- solve(info)
  set.seed(3)
  w <- rWishart(4000, 20, (g + v) / 20)
  singular <- apply(w, 3, \(b) min(eigen(b - v, TRUE, TRUE)$values) < 0)
  expect_equal(wishart_risk(g, info, 20), mean(singular), tolerance = .1)
})

test_that("the risk does not depend on the scale of a predictor", {
  m <- slope_model(25)
  set.seed(4)
  d <- no_singular(sim_multilevel(m, list(class = 20, student = 10)))
  m2 <- slope_model(25e-12)
  d2 <- d
  d2$X <- d$X * 1e6
  expect_equal(singular_risk(m2, d2)$risk, singular_risk(m, d)$risk)
})

test_that("each level with random effects has a risk", {
  m <- quiet(example_models$three_levels)
  set.seed(5)
  d <- no_singular(sim_multilevel(m, list(school = 15, class = 4, student = 10)))
  risk <- singular_risk(m, d)
  expect_equal(risk$level[risk$outcome == "Skill"], c("class", "school"))
  expect_true(all(risk$risk >= 0 & risk$risk <= 1))
  # clusters with one unit are not checked
  d <- no_singular(sim_multilevel(slope_model(1), list(class = 20, student = 1)))
  expect_null(singular_risk(slope_model(1), d))
})
