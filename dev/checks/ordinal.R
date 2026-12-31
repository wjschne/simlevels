# Does ordinal::clmm() recover the thresholds, effects, and variances of ordinal
# outcomes (MOD-13)? Usage, from the package folder:
#   Rscript dev/checks/ordinal.R <data sets> <processes>
# clmm() needs about 12 seconds for each fit with random slopes, so that model has
# a quarter of the data sets. 160 with 6 processes take about 2 minutes.
suppressMessages(pkgload::load_all(".", quiet = TRUE))
arguments <- as.integer(commandArgs(TRUE))
total <- if (length(arguments) > 0) arguments[1] else 160L
workers <- parallel::makeCluster(if (length(arguments) > 1) arguments[2] else 6L)
invisible(parallel::clusterEvalQ(workers, suppressMessages(pkgload::load_all(".", quiet = TRUE))))
check <- function(title, m, outcome, n, link, reps) {
  p <- get_parameters(m, outcome)
  p <- p[p$type != "covariance", ]
  out <- parallel::parLapplyLB(workers, seq_len(reps), chunk.size = 1, function(i, m, outcome, n, link) {
    set.seed(5000 + i)
    d <- suppressWarnings(sim_multilevel(m, n, errors = FALSE))
    fit <- suppressWarnings(do.call(ordinal::clmm, list(get_formula(m, outcome), data = d, link = link)))
    c(coef(fit), diag(ordinal::VarCorr(fit)[[1]]))
  }, m = m, outcome = outcome, n = n, link = link)
  out <- do.call(cbind, out)
  mean <- rowMeans(out)
  se <- apply(out, 1, sd) / sqrt(reps)
  cat("\n", title, "\n", sep = "")
  print(data.frame(term = paste(p$type, p$term), population = p$value, mean = round(mean, 3), z = round((mean - p$value) / se, 1)), row.names = FALSE)
}
slopes <- suppressMessages(ml_model("
level: student
  Rating | -1*t1 + 0*t2 + 1.5*t3
  Rating ~ rv('s')*Vocab
level: class
  Rating ~ .4*Consc
  s ~ .5*1 + .2*Consc
  Rating ~~ .5*Rating
  s ~~ .2*s"))
check("Logit, random slopes, 100 classes of 20", slopes, "Rating", list(class = 100, student = 20), "logit", ceiling(total / 4))
probit <- suppressMessages(ml_model("
level: student
  Rating | -1.5*t1 + .5*t2
  Rating ~ .5*Vocab
level: class
  Rating ~~ .3*Rating", family = list(Rating = binomial("probit"))))
check("Probit, random intercepts, 100 classes of 20", probit, "Rating", list(class = 100, student = 20), "probit", total)
parallel::stopCluster(workers)
