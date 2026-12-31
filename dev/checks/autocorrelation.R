# Evidence for MOD-12: does nlme::lme() recover autocorrelations and the other
# values, and what happens if lme4::lmer() ignores them? Not part of the package.
# With 150 people, lme() overestimates the residual variance by about 2%. So it
# does with data from MASS::mvrnorm() (2026-12-31), and less with 1,500 people.
# Usage, from the package folder: Rscript dev/checks/autocorrelation.R <data sets>
reps <- as.integer(c(commandArgs(TRUE), 200)[1])
setup <- quote({
  suppressMessages(pkgload::load_all(quiet = TRUE))
  model <- function(ar) suppressMessages(ml_model(sprintf("
    level: occasion
      Y ~ rv('s')*time + .5*X
      Y ~~ 9*Y + %s*Y
      X ~~ 4*X
    level: person
      Y ~ 50*1 + 3*group
      s ~ 2*1
      Y ~~ 25*Y
      s ~~ 1*s", ar), supplied = c("time", "group")))
  designs <- list(
    order = list(m = model("ar(.5)"), time = 0:7, cor = nlme::corAR1(form = ~ 1 | person)),
    time = list(m = model("ar(.6, time)"), time = c(0, .5, 1, 2, 3.5, 4, 6, 9), cor = nlme::corCAR1(form = ~ time | person))
  )
  one <- function(i, name) {
    set.seed(i)
    x <- designs[[name]]
    d <- as.data.frame(sim_multilevel(x$m, list(person = 150, occasion = 8),
                                      values = list(time = x$time, group = \(k) rep_len(0:1, k)), errors = FALSE))
    fit <- tryCatch(nlme::lme(Y ~ time + X + group, d, ~ time | person, correlation = x$cor), error = \(e) NULL)
    ignored <- suppressMessages(lme4::lmer(Y ~ time + X + group + (1 + time | person), d))
    v <- lme4::VarCorr(ignored)$person
    out <- rep(NA, 9)
    if (!is.null(fit)) {
      g <- nlme::getVarCov(fit)
      out <- c(nlme::fixef(fit), g[1, 1], g[2, 2], g[1, 2], fit$sigma^2, coef(fit$modelStruct$corStruct, unconstrained = FALSE))
    }
    rbind(lme = out, lmer = c(lme4::fixef(ignored), v[1, 1], v[2, 2], v[1, 2], sigma(ignored)^2, NA))
  }
})
eval(setup)
cl <- parallel::makeCluster(min(8, max(1, parallel::detectCores() - 2)))
parallel::clusterExport(cl, "setup")
invisible(parallel::clusterEvalQ(cl, eval(setup, globalenv())))
names <- c("(Intercept)", "time", "X", "group", "var intercept", "var slope", "cov", "var residual", "autocorrelation")
for (name in names(designs)) {
  x <- simplify2array(parallel::parLapplyLB(cl, seq_len(reps), \(i, name) one(i, name), name = name))
  true <- c(50, 2, .5, 3, 25, 1, 0, 9, designs[[name]]$m$ar$value)
  lme <- x["lme", , ]
  ok <- colSums(is.na(lme)) == 0
  lme <- lme[, ok]
  cat("\n", name, ": ", sum(ok), " of ", reps, " fits of lme() converged\n", sep = "")
  print(data.frame(parameter = names, true = true, lme = round(rowMeans(lme), 3),
                   z = round((rowMeans(lme) - true) / (apply(lme, 1, sd) / sqrt(sum(ok))), 2),
                   lmer = round(rowMeans(x["lmer", , ]), 3)), row.names = FALSE)
}
parallel::stopCluster(cl)
