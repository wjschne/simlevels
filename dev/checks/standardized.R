# Evidence for MOD-9: does every variable in a standardized model have a mean of
# 0 and a total variance of 1? Not part of the package. Usage, from the package
# folder: Rscript dev/checks/standardized.R <random models>
pkgload::load_all(quiet = TRUE)
reps <- as.integer(c(commandArgs(TRUE), 60)[1])

# Variances of the simulated variables over the units of each one's own level,
# with a z that takes the clusters into account: each data set is one of 10
check <- function(text, center, sizes) {
  m <- if (center) read_model(text, standardized = TRUE, center = TRUE) else suppressMessages(ml_model(text, standardized = TRUE))
  home <- home_levels(m)
  v <- names(home)
  one <- function(i) {
    d <- suppressWarnings(sim_multilevel(m, sizes, errors = FALSE, center = center))
    vapply(v, \(x) mean((if (home[[x]] == 1) d[[x]] else d[[x]][!duplicated(d[[m$levels[home[[x]]]]])])^2), 1)
  }
  s <- matrix(vapply(1:10, one, numeric(length(v))), length(v))
  data.frame(variable = v, residual = vapply(v, \(x) m$cov[[home[[x]]]][x, x], 1),
             simulated = rowMeans(s), z = (rowMeans(s) - 1) / (apply(s, 1, sd) / sqrt(10)))
}

models <- list(
  "two-level path" = "
    level: student
      Vocab ~ .3*SES
      Reading ~ .2*SES + .4*Vocab
    level: class
      Consc ~ .5*Resources
      Vocab ~ .3*Consc
      Reading ~ .2*Consc
      Vocab ~~ .1*Vocab
      Reading ~~ .1*Reading + cor(.4)*Vocab",
  "contextual" = "
    level: student
      Reading ~ .3*Vocab
    level: class
      Reading ~ .4*Vocab
      Vocab ~~ .2*Vocab
      Reading ~~ .1*Reading",
  "three levels" = "
    level: student
      Skill ~ .4*Practice
    level: class
      Skill ~ .3*Consc
      Practice ~~ .1*Practice
      Skill ~~ .1*Skill
    level: school
      Consc ~ .5*Resources
      Skill ~ .2*Resources
      Skill ~~ .05*Skill",
  "residual correlated with a predictor" = "
    level: student
      Y ~ .5*X
      Y ~~ cor(.3)*X
    level: class
      Y ~~ .2*Y"
)
n <- list(two = list(class = 2000, student = 8), three = list(school = 1000, class = 4, student = 5))
set.seed(1)
for (i in names(models)) for (center in c(FALSE, TRUE)) {
  cat("\n", i, if (center) " (centered)", ":\n", sep = "")
  x <- check(models[[i]], center, n[[1 + grepl("school", models[[i]])]])
  print(cbind(x[1], round(x[-1], 3)), row.names = FALSE)
}

# Random models: 4 student variables and 2 class variables in 3 levels, with
# random effects, correlations, contextual effects, and centering
random_model <- function() {
  b <- \(k = 1) round(runif(k, -.35, .35), 2)
  some <- \(x, p = .6) paste(x[runif(length(x)) < p], collapse = "\n")
  paste0(
    "level: student\n A ~~ ", b(), "*B\n",
    some(paste0("C ~ ", b(2), "*", c("A", "B"))), "\n", some(paste0("D ~ ", b(3), "*", c("A", "B", "C"))), "\n",
    " D ~~ cor(", b(), ")*C",
    "\nlevel: class\n A ~~ .2*A\n B ~~ .1*B\n A ~~ cor(", b(), ")*B\n P ~~ cor(", b(), ")*A\n",
    some(paste0("Q ~ ", b(2), "*", c("P", "A"))), "\n",
    some(paste0("D ~ ", b(5), "*", c("A", "B", "C", "P", "Q"))), "\n C ~ ", b(), "*P\n D ~~ .1*D",
    "\nlevel: school\n A ~~ .05*A\n P ~~ .1*P\n R ~~ cor(", b(), ")*P\n D ~ ", b(), "*R\n D ~~ .05*D"
  )
}
one <- function(i) {
  set.seed(i)
  text <- random_model()
  out <- tryCatch(check(text, i %% 2 == 0, list(school = 1000, class = 4, student = 5)), error = conditionMessage)
  if (is.character(out)) data.frame(model = i, variable = out, residual = NA, simulated = NA, z = NA) else cbind(model = i, out)
}
cl <- parallel::makeCluster(min(8, max(1, parallel::detectCores() - 2)))
invisible(parallel::clusterEvalQ(cl, suppressMessages(pkgload::load_all(quiet = TRUE))))
parallel::clusterExport(cl, c("check", "random_model"))
x <- do.call(rbind, parallel::parLapplyLB(cl, seq_len(reps), one))
parallel::stopCluster(cl)
refused <- is.na(x$z)
cat("\n", reps, " random models, ", sum(refused), " refused:\n", sep = "")
print(unique(x$variable[refused]))
x <- x[!refused, ]
cat(nrow(x), "variances: mean =", round(mean(x$simulated), 4), "; range =", round(range(x$simulated), 3),
    "\nSD of z =", round(sd(x$z), 2), "(1.13 expected, for t with 9 df); largest |z| =", round(max(abs(x$z)), 2), "\n")

# For later: random slopes are not supported yet
cat("\nRandom slope with mean .3 and SD .3: variance of Y other than its residual, by the mean of X\n")
for (mu in c(0, 1, 3)) {
  m <- suppressMessages(ml_model(paste0(
    "level: a\n Y ~ rv('s')*X\n Y ~~ 0*Y\n X ~~ 1*X\nlevel: b\n X ~ ", mu, "*1\n s ~ .3*1\n s ~~ .09*s")))
  y <- suppressWarnings(sim_multilevel(m, list(b = 40000, a = 5), errors = FALSE))$Y
  cat("  mean", mu, ": simulated", round(var(y), 3), " formula", .3^2 + .09 * (1 + mu^2), "\n")
}
