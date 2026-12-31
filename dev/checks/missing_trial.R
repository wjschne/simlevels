# Trial: how can simlevels data be made MCAR, MAR, and MNAR?
# Compares mice::ampute() with a missingness equation in the model itself.
# Not part of the package. Usage, from the package folder:
#   Rscript dev/checks/missing_trial.R <data sets> <seed>
# 400 data sets take about 3 minutes with 8 processes.
# Mixed models (maximum likelihood) should be unbiased if Y is MCAR or MAR and
# what missingness depends on is in the model, and biased if Y is MNAR.
args <- commandArgs(TRUE)
reps <- as.integer(args[1])

one <- function(i, seed) {
  suppressMessages(pkgload::load_all(quiet = TRUE))
  set.seed(seed + i)
  estimates <- function(f, data) {
    fit <- suppressWarnings(suppressMessages(lme4::lmer(f, data)))
    v <- as.data.frame(lme4::VarCorr(fit))
    c(lme4::fixef(fit), stats::setNames(v$vcov, gsub(" NA", "", paste(v$grp, v$var1, v$var2))))
  }
  ampute <- function(...) suppressWarnings(mice::ampute(...))$amp
  row <- function(design, how, mech, est, missing) {
    data.frame(design, how, mech, term = names(est), est = unname(est), missing)
  }
  out <- list()

  # Students in classes: 30% of Reading is missing -----------------------------
  # -0.99 is the intercept that gives 30% when a predictor has mean 0, SD 1,
  # and a slope of 1. Reading has a total variance of 1.
  m <- suppressMessages(ml_model("
    level: student
      Reading ~ .4*Vocab
      Reading ~~ .7*Reading
      Vocab ~~ .8*Vocab
      MCAR ~ -0.847*1
      MAR ~ -0.99*1 + 1*Vocab
      MNAR ~ -0.99*1 + 1*Reading
    level: class
      Reading ~ .2*Consc
      Reading ~~ .1*Reading
      Vocab ~~ .2*Vocab
      Consc ~~ 1*Consc", family = list(MCAR = binomial, MAR = binomial, MNAR = binomial)))
  d <- sim_multilevel(m, list(class = 100, student = 20), errors = FALSE)
  f <- suppressMessages(get_formula(m, "Reading"))
  out[[1]] <- row("classes", "complete", "none", estimates(f, d), 0)
  for (mech in c("MCAR", "MAR", "MNAR")) {
    e <- d
    e$Reading[d[[mech]] == 1] <- NA
    out <- c(out, list(row("classes", "equation", mech, estimates(f, e), mean(is.na(e$Reading)))))
    x <- d[c("Reading", "Vocab")]
    w <- if (mech == "MNAR") c(1, 0) else c(0, 1)
    e$Reading <- ampute(x, prop = .3, patterns = c(0, 1), mech = mech, weights = w)$Reading
    out <- c(out, list(row("classes", "ampute", mech, estimates(f, e), mean(is.na(e$Reading)))))
  }

  # Dropout: 5 occasions in people. Once missing, always missing ---------------
  g <- suppressMessages(ml_model("
    level: occasion
      Score ~ rv('s_time')*time
      Score ~~ 1*Score
      drop ~ -2.5*1 + 1*Score
    level: person
      s_time ~ .3*1
      Score ~~ 1*Score
      s_time ~~ .1*s_time", family = list(drop = binomial)))
  d <- sim_multilevel(g, list(person = 200, occasion = 5), values = list(time = 0:4), errors = FALSE)
  f <- suppressMessages(get_formula(g, "Score"))
  out <- c(out, list(row("dropout", "complete", "none", estimates(f, d), 0)))
  previous <- stats::ave(d$Score, d$person, FUN = \(x) c(NA, x[-length(x)]))
  p <- list(MCAR = rep(.12, nrow(d)), MAR = stats::plogis(-2.5 + previous))
  drop <- lapply(p, \(p) stats::rbinom(length(p), 1, ifelse(d$time == 0, 0, p)))
  drop$MNAR <- ifelse(d$time == 0, 0, d$drop)
  wide <- as.data.frame(matrix(d$Score, ncol = 5, byrow = TRUE))
  patterns <- t(sapply(2:5, \(k) as.numeric(1:5 < k)))
  for (mech in names(drop)) {
    e <- d
    e$Score[stats::ave(drop[[mech]], d$person, FUN = cummax) == 1] <- NA
    out <- c(out, list(row("dropout", "equation", mech, estimates(f, e), mean(is.na(e$Score)))))
    w <- t(sapply(2:5, \(k) as.numeric(1:5 == k - (mech != "MNAR"))))
    e$Score <- c(t(ampute(wide, prop = .5, patterns = patterns, mech = mech, weights = w)))
    out <- c(out, list(row("dropout", "ampute", mech, estimates(f, e), mean(is.na(e$Score)))))
  }
  do.call(rbind, out)
}

# What ampute() does with multilevel data --------------------------------------
suppressMessages(pkgload::load_all(quiet = TRUE))
set.seed(as.integer(args[2]))
cat("Mean probability with intercept -0.99 and slope 1:",
    round(stats::integrate(\(z) stats::plogis(-.99 + z) * stats::dnorm(z), -8, 8)$value, 3), "\n")
z <- data.frame(y = rnorm(2e5), x = rnorm(2e5))
for (w in c(.2, 1, 5)) {
  a <- mice::ampute(z, prop = .3, patterns = c(0, 1), mech = "MAR", weights = c(0, w))$amp
  cat("ampute, weight", w, ": log odds of missing per SD of x =",
      round(coef(glm(is.na(a$y) ~ z$x, family = binomial))[[2]], 2), "; proportion =", mean(is.na(a$y)), "\n")
}
m <- suppressMessages(ml_model("
  level: student
    Y ~ .5*X
    Y ~~ 1*Y
    X ~~ 1*X
  level: class
    Y ~ .5*C
    C ~~ 1*C
    Y ~~ .5*Y"))
d <- sim_multilevel(m, list(class = 50, student = 10), errors = FALSE)
a <- suppressWarnings(mice::ampute(d))$amp
cat("Default ampute(), number missing in each column:\n")
print(colSums(is.na(a)))
partly <- tapply(is.na(a$C), d$class, \(x) any(x) && !all(x))
cat("Classes with C missing for only some students:", sum(partly), "of 50\n")
m <- suppressMessages(ml_model("
  level: student
    Y ~ .5*X
    Y ~~ 1*Y
    X ~~ 1*X
  level: class
    Y ~ .5*C
    C ~~ 1*C
    Y ~~ .5*Y
    C_missing ~ -1*1 + 1*D
    D ~~ 1*D", family = list(C_missing = binomial)))
d <- sim_multilevel(m, list(class = 5000, student = 5), errors = FALSE)
partly <- tapply(d$C_missing, d$class, \(x) length(unique(x)) > 1)
k <- d[!duplicated(d$class), ]
cat("Equation at the class level (intercept -1, slope 1), 5,000 classes: partly missing =", sum(partly),
    "; estimates =", round(coef(glm(C_missing ~ D, binomial, k)), 2), "\n")
wide <- data.frame(t1 = rnorm(20), t2 = c(NA, rnorm(19)))
cat("ampute() with a person who has fewer occasions:",
    tryCatch({suppressWarnings(mice::ampute(wide)); "runs"}, error = conditionMessage), "\n\n")

cl <- parallel::makeCluster(min(8, max(1, parallel::detectCores() - 2)))
x <- do.call(rbind, parallel::parLapplyLB(cl, seq_len(reps), one, seed = as.integer(args[2]) * 1000))
parallel::stopCluster(cl)
x$term <- factor(x$term, unique(x$term))
for (g in unique(x$design)) {
  s <- droplevels(x[x$design == g, ])
  cat("== ", g, ": mean estimates\n", sep = "")
  key <- paste(s$mech, s$how)
  key <- factor(key, unique(key))
  print(round(cbind(tapply(s$est, list(key, s$term), mean), missing = tapply(s$missing, key, mean)), 3))
  cat("Standard errors of these means, at most:\n")
  print(round(apply(tapply(s$est, list(key, s$term), \(v) sd(v) / sqrt(length(v))), 2, max), 3))
}
