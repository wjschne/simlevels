# Evidence for MOD-9: can every variable have a total variance of 1?
# A prototype for models with fixed slopes and no products. Not part of the
# package. Usage, from the package folder: Rscript dev/checks/standardized.R
pkgload::load_all(quiet = TRUE)

# Scores are linear in the residuals. Gives the coefficients of one level's
# residuals in every variable, by following the rule in dev/ARCHITECTURE.md
# with one residual set to 1 and the rest to 0.
loadings <- function(m, from, center = FALSE) {
  home <- home_levels(m)
  top <- length(m$levels)
  terms <- m$terms
  at <- match(terms$level, m$levels)
  v <- m$variables$name[m$variables$type == "variable"]
  one <- function(source) {
    equation <- function(q, l, x_value) {
      i <- which(terms$outcome == q & at == l & lengths(terms$vars) > 0)
      sum(vapply(i, \(i) terms$value[i] * x_value(terms$vars[[i]]), 1))
    }
    value <- function(q, l) {
      if (l > top) return(0)
      value(q, l + 1) + (l == from && q == source) + equation(q, l, \(x) predictor(x, l))
    }
    average <- function(q, l) {
      if (l > top) return(0)
      value(q, l) + if (center) 0 else sum(vapply(seq_len(l - 1), \(k) equation(q, k, \(x) average(x, l)), 1))
    }
    score <- \(x, l) if (home[[x]] < l) average(x, l) else value(x, l)
    predictor <- \(x, l) score(x, l) - if (center) average(x, l + 1) else 0
    vapply(v, \(q) value(q, home[[q]]), 1)
  }
  sources <- rownames(m$cov[[from]])
  matrix(vapply(sources, one, numeric(length(v))), length(v), dimnames = list(v, sources))
}

# Solves for the residual variance of each variable at the level where it
# belongs. Residual correlations are kept.
standardize <- function(m, center = FALSE) {
  stopifnot(all(lengths(m$terms$vars) <= 1), !any(nzchar(m$terms$slope)), !any(m$variables$type == "size"))
  home <- home_levels(m)
  load <- lapply(seq_along(m$levels), \(l) loadings(m, l, center))
  r <- lapply(m$cov, \(s) {
    d <- sqrt(ifelse(diag(s) > 0, diag(s), 1))
    s / outer(d, d)
  })
  for (i in 1:200) {
    parts <- mapply(\(b, s) rowSums((b %*% s) * b), load, m$cov)
    parts <- matrix(parts, ncol = length(load), dimnames = list(names(home), m$levels))
    gap <- 1 - rowSums(parts)
    if (max(abs(gap)) < 1e-10) break
    for (q in names(gap)) {
      s <- m$cov[[home[[q]]]]
      psi <- s[q, q] + gap[[q]]
      if (psi < 0) return(list(impossible = q, needs = psi))
      sd <- sqrt(diag(s))
      sd[q] <- sqrt(psi)
      s[] <- r[[home[[q]]]] * outer(sd, sd)
      m$cov[[home[[q]]]] <- s
    }
  }
  list(m = m, parts = parts, iterations = i)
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
n <- list(two = list(class = 20000, student = 8), three = list(school = 4000, class = 5, student = 8))
set.seed(1)
for (i in names(models)) for (center in c(FALSE, TRUE)) {
  m <- suppressMessages(ml_model(models[[i]]))
  s <- standardize(m, center)
  d <- suppressMessages(sim_multilevel(s$m, n[[length(m$levels) - 1]], errors = FALSE, center = center))
  v <- rownames(s$parts)
  home <- home_levels(m)[v]
  # Variances over the units of each variable's own level
  sample <- vapply(v, \(x) var(if (home[[x]] == 1) d[[x]] else d[[x]][!duplicated(d[[m$levels[home[[x]]]]])]), 1)
  cat("\n", i, if (center) " (centered)", ": ", s$iterations, " passes\n", sep = "")
  psi <- vapply(v, \(x) s$m$cov[[home[[x]]]][x, x], 1)
  print(round(cbind(s$parts, total = rowSums(s$parts), simulated = sample, residual = psi), 3))
}

cat("\nEffects that are too large:\n")
m <- suppressMessages(ml_model("level: a\n Y ~ .8*X + .7*Z\nlevel: b\n Y ~~ .3*Y"))
str(standardize(m))

cat("\nRandom slope with mean .3 and SD .3: variance of Y other than its residual, by the mean of X\n")
for (mu in c(0, 1, 3)) {
  m <- suppressMessages(ml_model(paste0(
    "level: a\n Y ~ rv('s')*X\n Y ~~ 0*Y\n X ~~ 1*X\nlevel: b\n X ~ ", mu, "*1\n s ~ .3*1\n s ~~ .09*s")))
  y <- suppressWarnings(sim_multilevel(m, list(b = 40000, a = 5), errors = FALSE))$Y
  cat("  mean", mu, ": simulated", round(var(y), 3), " formula", .3^2 + .09 * (1 + mu^2), "\n")
}
