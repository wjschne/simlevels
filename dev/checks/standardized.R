# Evidence for MOD-9: does every variable in a standardized model have a mean of
# 0 and a total variance of 1? Not part of the package. Usage, from the package
# folder: Rscript dev/checks/standardized.R <random models>
# With supplied values, the means and variances are those of units whose supplied
# values are all 0.
pkgload::load_all(quiet = TRUE)
reps <- as.integer(c(commandArgs(TRUE), 60)[1])

# Means and variances of the simulated variables over the units of each one's own
# level, with a z that takes the clusters into account: each data set is one of 10
check <- function(text, center, sizes, values = NULL) {
  m <- read_model(text, standardized = TRUE, center = center, supplied = names(values))
  v <- standardized_names(m$variables, c(m$family$name, m$supplied))
  home <- home_levels(m)[v]
  one <- function(i) {
    d <- suppressWarnings(sim_multilevel(m, sizes, values = values, errors = FALSE, center = center))
    for (x in names(values)) d <- d[d[[x]] == 0, ]
    vapply(v, \(x) {
      y <- if (home[[x]] == 1) d[[x]] else d[[x]][!duplicated(d[[m$levels[home[[x]]]]])]
      c(mean(y), mean(y^2))
    }, c(0, 0))
  }
  s <- array(vapply(1:10, one, matrix(0, 2, length(v))), c(2, length(v), 10))
  z <- \(a, expected) (rowMeans(a) - expected) / (apply(a, 1, sd) / sqrt(10))
  part <- \(k) matrix(s[k, , ], length(v))
  data.frame(variable = v, residual = vapply(v, \(x) m$cov[[home[[x]]]][x, x], 1),
             mean = rowMeans(part(1)), variance = rowMeans(part(2)), z_mean = z(part(1), 0), z_var = z(part(2), 1))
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
      Y ~~ .2*Y",
  "cross-level interaction" = "
    level: student
      Y ~ rv('s')*X
    level: class
      X ~ .4*W
      X ~~ .1*X
      s ~ .3*1 + .3*W
      s ~~ .05*s
      Y ~ .3*W
      Y ~~ .1*Y",
  "chain of random slopes" = "
    level: student
      M ~ rv('s1')*X
      Y ~ .2*X + rv('s2')*M
    level: class
      s1 ~ .4*1 + .2*W
      s2 ~ .3*1 + -.2*W
      s1 ~~ .08*s1 + cor(.5)*s2
      s2 ~~ .08*s2
      X ~~ .2*X
      Y ~ .2*M"
)
n <- list(two = list(class = 2000, student = 8), three = list(school = 1000, class = 4, student = 5))
set.seed(1)
for (i in names(models)) for (center in c(FALSE, TRUE)) {
  cat("\n", i, if (center) " (centered)", ":\n", sep = "")
  x <- check(models[[i]], center, n[[1 + grepl("school", models[[i]])]])
  print(cbind(x[1], round(x[-1], 3)), row.names = FALSE)
}

growth <- list(
  "growth, with a mediator that depends on time" = "
    level: occasion
      Stress ~ .2*time
      Y ~ rv('s')*time + .3*Stress + .1*Stress:time + .1*Stress:Stress
    level: person
      Y ~ .5*group + .2*Trait
      s ~ .3*1 + .1*group + .2*Trait
      Y ~~ .4*Y + cor(.3)*s
      s ~~ .04*s
      Stress ~~ .25*Stress",
  "growth, with a random slope of a covariate" = "
    level: occasion
      Y ~ rv('s')*time + rv('r')*Stress
    level: person
      Y ~ .5*group + .2*Stress
      s ~ .3*1 + .1*group
      r ~ .2*1 + .2*group + .1*Trait
      r ~~ .05*r + cor(.4)*Y
      Y ~~ .3*Y
      s ~~ .04*s
      Stress ~~ .25*Stress + cor(.3)*Trait"
)
for (i in names(growth)) for (center in c(FALSE, if (!grepl("depends", i)) TRUE)) {
  cat("\n", i, if (center) " (centered)", ":\n", sep = "")
  x <- check(growth[[i]], center, list(person = 6000, occasion = 5), list(time = c(-1, 0, 0, 1, 2), group = \(k) rep_len(0:1, k)))
  print(cbind(x[1], round(x[-1], 3)), row.names = FALSE)
}

# Random models: 4 student variables and 2 class variables in 3 levels, with
# random effects, correlations, contextual effects, random slopes, cross-level
# interactions, products, and centering
random_model <- function() {
  b <- \(k = 1) round(runif(k, -.35, .35), 2)
  some <- \(x, p = .6) paste(x[runif(length(x)) < p], collapse = "\n")
  paste0(
    "level: student\n A ~~ ", b(), "*B\n",
    some(paste0("C ~ ", b(2), "*", c("A", "B"))), "\n", some(paste0("D ~ ", b(), "*B")), "\n",
    " D ~~ cor(", b(), ")*C\n D ~ rv('s')*A + rv('t')*C\n", some(paste0("D ~ ", b(2) / 2, "*", c("A:B", "A:A"))),
    "\nlevel: class\n A ~~ .2*A\n B ~~ .1*B\n A ~~ cor(", b(), ")*B\n P ~~ cor(", b(), ")*A\n",
    some(paste0("Q ~ ", b(2), "*", c("P", "A"))), "\n",
    some(paste0("D ~ ", b(5), "*", c("A", "B", "C", "P", "Q"))), "\n C ~ ", b(), "*P\n D ~~ .1*D",
    "\n s ~ ", b(), "*P\n s ~~ .04*s + cor(", b(), ")*A\n t ~ ", b(), "*Q\n t ~~ .03*t + cor(", b(), ")*s + cor(", b(), ")*D",
    "\nlevel: school\n A ~~ .05*A\n P ~~ .1*P\n R ~~ cor(", b(), ")*P\n D ~ ", b(), "*R\n D ~~ .05*D\n",
    " s ~ ", b(), "*1 + ", b() / 2, "*R\n t ~ ", b(), "*1\n t ~~ .02*t"
  )
}
one <- function(i) {
  set.seed(i)
  text <- random_model()
  out <- tryCatch(check(text, i %% 2 == 0, list(school = 1000, class = 4, student = 5)), error = conditionMessage)
  if (is.character(out)) data.frame(model = i, variable = out, residual = NA, mean = NA, variance = NA, z_mean = NA, z_var = NA) else cbind(model = i, out)
}
cl <- parallel::makeCluster(min(8, max(1, parallel::detectCores() - 2)))
invisible(parallel::clusterEvalQ(cl, suppressMessages(pkgload::load_all(quiet = TRUE))))
parallel::clusterExport(cl, c("check", "random_model"))
x <- do.call(rbind, parallel::parLapplyLB(cl, seq_len(reps), one))
parallel::stopCluster(cl)
refused <- is.na(x$variance)
cat("\n", reps, " random models, ", sum(refused), " refused:\n", sep = "")
print(unique(x$variable[refused]))
x <- x[!refused, ]
for (k in c("mean", "variance")) {
  z <- x[[if (k == "mean") "z_mean" else "z_var"]]
  cat(nrow(x), " ", k, "s: average = ", round(mean(x[[k]]), 4), "; range = ", paste(round(range(x[[k]]), 3), collapse = " to "),
      "; SD of z = ", round(sd(z), 2), " (1.13 expected, for t with 9 df); largest |z| = ", round(max(abs(z)), 2), "\n", sep = "")
}
y <- x[x$variable == "D", ]
cat("Of these, for the outcome with random slopes: average variance =", round(mean(y$variance), 4), "; SD of z =", round(sd(y$z_var), 2), "\n")
cat("Seconds to standardize one random model:", round(system.time(for (i in 1:10) {
  set.seed(i)
  try(read_model(random_model(), standardized = TRUE), silent = TRUE)
})[[3]] / 10, 2), "\n")
