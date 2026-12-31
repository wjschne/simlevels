# Trial: can simlevels data go through item scores to a multilevel model?
# Not part of the package. Usage, from the package folder:
#   Rscript dev/checks/mirt_trial.R <data sets> <seed>
# Both variables have a total variance of 1 (MOD-9), so they can be used as
# mirt's Theta as they are.
args <- commandArgs(TRUE)
reps <- as.integer(args[1])

one <- function(i, seed) {
  suppressMessages(pkgload::load_all(quiet = TRUE))
  set.seed(seed + i)
  # Vocab: .8 + .2 = 1. Reading: .4^2 + .2^2 + .1 + .7 = 1
  m <- suppressMessages(ml_model("
    level: student
      Reading ~ .4*Vocab
      Reading ~~ .7*Reading
      Vocab ~~ .8*Vocab
    level: class
      Reading ~ .2*Consc
      Reading ~~ .1*Reading
      Vocab ~~ .2*Vocab
      Consc ~~ 1*Consc"))
  d <- sim_multilevel(m, list(class = 100, student = 20), errors = FALSE)
  f <- suppressMessages(get_formula(m, "Reading"))
  true <- get_parameters(m, "Reading")$value

  # Graded items with four categories, for the true scores of one variable
  items <- function(theta, k) {
    a <- matrix(stats::runif(k, 1, 2))
    b <- t(replicate(k, sort(stats::rnorm(1, 0, .5) + c(-1.2, 0, 1.2))))
    x <- mirt::simdata(a, -b * c(a), itemtype = "graded", Theta = matrix(theta))
    colnames(x) <- paste0("i", seq_len(k))
    x
  }
  estimates <- function(data) {
    fit <- suppressWarnings(suppressMessages(lme4::lmer(f, data)))
    v <- as.data.frame(lme4::VarCorr(fit))
    c(lme4::fixef(fit), v$vcov)
  }
  out <- list(data.frame(items = NA, score = "true scores", t(unname(estimates(d))), r = 1))
  for (k in c(8, 30)) {
    x <- list(Reading = items(d$Reading, k), Vocab = items(d$Vocab, k))
    fits <- lapply(x, mirt::mirt, model = 1, itemtype = "graded", verbose = FALSE)
    scored <- list(
      "sum scores (z)" = lapply(x, \(x) c(scale(rowSums(x)))),
      "EAP" = lapply(fits, \(g) c(mirt::fscores(g, method = "EAP")))
    )
    for (s in names(scored)) {
      e <- d
      e[names(x)] <- scored[[s]]
      out <- c(out, list(data.frame(items = k, score = s, t(unname(estimates(e))), r = cor(e$Reading, d$Reading))))
    }
  }
  out <- do.call(rbind, out)
  names(out)[3:7] <- c("intercept", "Vocab", "Consc", "class_var", "residual_var")
  attr(out, "true") <- true
  attr(out, "terms") <- get_parameters(m, "Reading")$term
  out
}
cl <- parallel::makeCluster(min(8, max(1, parallel::detectCores() - 2)))
all <- parallel::parLapplyLB(cl, seq_len(reps), one, seed = as.integer(args[2]) * 1000)
parallel::stopCluster(cl)
print(stats::setNames(attr(all[[1]], "true"), attr(all[[1]], "terms")))
x <- do.call(rbind, all)
x$items[is.na(x$items)] <- 0
means <- stats::aggregate(x[-(1:2)], x[c("items", "score")], mean)
print(cbind(means[1:2], round(means[-(1:2)], 3)), row.names = FALSE)
cat("Standard errors of these means, at most:\n")
ses <- stats::aggregate(x[-(1:2)], x[c("items", "score")], \(v) sd(v) / sqrt(reps))
print(round(apply(ses[-(1:2)], 2, max), 3))
