# Does singular_risk() predict how often lmer() has a singular fit?
# Not run by the tests (TEST-2). Usage, from the package folder:
#   Rscript dev/checks/singular.R <data sets> <seed> [pattern to choose designs]
args <- commandArgs(TRUE)
pkgload::load_all(quiet = TRUE)
source("tests/testthat/helper-models.R")
reps <- as.integer(args[1])
reading <- function(slope_var, int_var = 625, r = "cor(-.4)") {
  paste0("level: student\n Reading ~ rv('s')*Vocab\n Reading ~~ 2500*Reading\n Vocab ~~ 1*Vocab\n",
         "level: class\n Reading ~ 500*1 + 20*Consc\n s ~ 30*1 + -4*Consc\n Consc ~~ 1*Consc\n",
         " Reading ~~ ", int_var, "*Reading + ", r, "*s\n s ~~ ", slope_var, "*s")
}
intercept <- function(v) paste0("level: student\n Y ~ 1*X\n Y ~~ 1*Y\nlevel: class\n Y ~ 0*1\n Y ~~ ", v, "*Y")
discrete <- function(mean, v) paste0("level: student\n Y ~ .3*X\nlevel: class\n Y ~ ", mean, "*1\n Y ~~ ", v, "*Y")
two_slopes <- "level: student\n Y ~ rv('a')*X + rv('b')*Z\n Y ~~ 1*Y\nlevel: class\n a ~ 1*1\n b ~ 1*1\n Y ~~ .2*Y\n a ~~ .05*a\n b ~~ .05*b"
uneven <- \(k) 2 + stats::rnbinom(k, 1, mu = 18)
designs <- list(
  "slope SD 0.4 (blog post)" = list(reading(.16), list(class = 200, student = 28)),
  "slope SD 10" = list(reading(100), list(class = 200, student = 28)),
  "slope SD 5" = list(reading(25), list(class = 200, student = 28)),
  "slope SD 10, 30 classes of 10" = list(reading(100), list(class = 30, student = 10)),
  "slope SD 10, 20 classes of 25" = list(reading(100), list(class = 20, student = 25)),
  "slope SD 10, r = -.95" = list(reading(100, r = "cor(-.95)"), list(class = 50, student = 25)),
  "intercept .05, 30 of 10" = list(intercept(.05), list(class = 30, student = 10)),
  "intercept .02, 30 of 10" = list(intercept(.02), list(class = 30, student = 10)),
  "intercept .1, 10 of 10" = list(intercept(.1), list(class = 10, student = 10)),
  "intercept .05, uneven" = list(intercept(.05), list(class = 30, student = uneven)),
  "slope SD 10, uneven" = list(reading(100), list(class = 50, student = uneven)),
  "two slopes, 30 of 10" = list(two_slopes, list(class = 30, student = 10)),
  "two slopes, 60 of 20" = list(two_slopes, list(class = 60, student = 20)),
  "three levels, 40 schools" = list(example_models$three_levels, list(school = 40, class = 6, student = 20)),
  "three levels, 15 schools" = list(example_models$three_levels, list(school = 15, class = 4, student = 10)),
  "binary, .5, 30 of 20" = list(discrete(0, .1), list(class = 30, student = 20), binomial),
  "binary, .5, 30 of 20, larger" = list(discrete(0, .5), list(class = 30, student = 20), binomial),
  "binary, rare, 50 of 20" = list(discrete(-3, .3), list(class = 50, student = 20), binomial),
  "count, 30 of 10" = list(discrete(.5, .03), list(class = 30, student = 10), poisson)
)
if (length(args) > 2) designs <- designs[grepl(args[3], names(designs))]
check <- function(i, designs, reps, seed) {
  suppressMessages(pkgload::load_all(quiet = TRUE))
  set.seed(seed)
  family <- if (length(designs[[i]]) > 2) list(Y = designs[[i]][[3]])
  m <- suppressMessages(ml_model(designs[[i]][[1]], family))
  outcome <- intersect(c("Reading", "Skill", "Y"), m$variables$name)
  f <- suppressMessages(get_formula(m, outcome))
  d <- suppressWarnings(suppressMessages(sim_multilevel(m, designs[[i]][[2]], reps = reps, errors = FALSE)))
  sets <- split(d, d$rep)
  fit <- function(x) {
    if (is.null(family)) return(lme4::lmer(f, x, control = lme4::lmerControl(calc.derivs = FALSE)))
    lme4::glmer(f, x, family = family$Y)
  }
  singular <- vapply(sets, \(x) lme4::isSingular(suppressWarnings(suppressMessages(fit(x)))), NA)
  # Again, for the linear predictors
  one <- suppressWarnings(suppressMessages(sim_multilevel(m, designs[[i]][[2]])))
  risk <- singular_risk(m, one, list(Y = one$eta_Y))
  risk <- risk$risk[risk$outcome == outcome]
  p <- mean(singular)
  data.frame(design = i, predicted = round(1 - prod(1 - risk), 2), observed = round(p, 2),
             se = round(sqrt(p * (1 - p) / reps), 2))
}
# Designs are independent, so they run at the same time
cl <- parallel::makeCluster(min(8, max(1, parallel::detectCores() - 2)))
out <- parallel::parLapplyLB(cl, names(designs), check, designs = designs, reps = reps,
                             seed = as.integer(args[2]), chunk.size = 1)
parallel::stopCluster(cl)
print(do.call(rbind, out), row.names = FALSE)
