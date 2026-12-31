# Do mixed models recover the parameters that data were simulated from?
# Not run by the tests (TEST-2). Usage, from the package folder:
#   Rscript dev/checks/recovery.R <two|three|growth|dropout> <data sets> <seed> [file to save estimates]
# Then compare the means of the estimates with the population values.
args <- commandArgs(TRUE)
suppressMessages({
  pkgload::load_all(quiet = TRUE)
  library(lme4)
})
source("tests/testthat/helper-models.R")
control <- lmerControl(calc.derivs = FALSE)
# Estimates in the order of get_parameters()
estimates <- function(outcome, d) {
  f <- get_formula(m, outcome)
  family <- design$family[[outcome]]
  fit <- if (is.null(family)) lmer(f, d, control = control) else glmer(f, d, family = family)
  v <- as.data.frame(VarCorr(fit))
  p <- get_parameters(m, outcome)
  key <- \(group, a, b) paste(group, ifelse(is.na(a), "", a), ifelse(is.na(b), "", b))
  is_fixed <- p$type == "fixed"
  out <- c(
    fixef(fit)[p$term[is_fixed]],
    v$vcov[match(key(p$group, p$term, p$term2)[!is_fixed], key(v$grp, v$var1, v$var2))]
  )
  stats::setNames(out, paste(outcome, ifelse(is_fixed, p$term, key(p$group, p$term, p$term2))))
}
designs <- list(
  # Random class sizes that are very uneven, and class size as a predictor
  two = list(
    m = paste0(example_models$path, "
  s_vocab ~~ 100*s_vocab
  Reading ~~ cor(-.4)*s_vocab
  Vocab ~~ .2*Vocab
  s_ses ~~ .04*s_ses"),
    n = list(class = 300, student = \(k) 2 + stats::rnbinom(k, 4, mu = 18)),
    outcomes = c("Reading", "Vocab")
  ),
  three = list(
    m = example_models$three_levels,
    n = list(school = 100, class = \(k) stats::rpois(k, 6), student = \(k) sample(5:20, k, TRUE)),
    outcomes = "Skill"
  ),
  # Supplied times and treatment, as in a course script that this replaces
  growth = list(
    m = '
level: occasion
  Vocabulary ~ rv("s_time")*time + -1*time:time
  Vocabulary ~~ 9*Vocabulary
level: person
  Vocabulary ~ 50*1 + 0*intervention
  s_time     ~ 10*1 + 10*intervention
  Vocabulary ~~ 900*Vocabulary + cor(.2)*s_time
  s_time     ~~ 2.25*s_time',
    n = list(person = 200, occasion = 6),
    values = list(time = 0:5, intervention = \(k) stats::rbinom(k, 1, .5)),
    outcomes = "Vocabulary"
  ),
  # A count that predicts a binary outcome, also from a course script
  dropout = list(
    m = '
level: student
  Absences ~ 5*1 + -.9*GPA
  Dropout  ~ .7*Absences + -.6*GPA
level: school
  Dropout  ~ -4.5*1 + -3*Intervention
  Dropout  ~~ 4*Dropout',
    family = list(Absences = poisson("identity"), Dropout = binomial),
    n = list(school = 200, student = \(k) stats::rpois(k, 30)),
    values = list(GPA = \(k) 4 * stats::rbeta(k, 2, 1.2), Intervention = \(k) stats::rbinom(k, 1, .5)),
    outcomes = "Dropout"
  )
)
design <- designs[[args[1]]]
set.seed(as.integer(args[3]))
m <- suppressMessages(ml_model(design$m, design$family))
true <- unlist(lapply(design$outcomes, \(o) get_parameters(m, o)$value))
d <- suppressMessages(sim_multilevel(m, design$n, design$values, reps = as.integer(args[2]), errors = FALSE))
fit_all <- \(d) suppressWarnings(suppressMessages(unlist(lapply(design$outcomes, estimates, d = d))))
# Data sets are independent, so they are fitted at the same time
cl <- parallel::makeCluster(min(8, max(1, parallel::detectCores() - 2)))
parallel::clusterExport(cl, c("m", "design", "estimates", "control"))
invisible(parallel::clusterEvalQ(cl, {
  pkgload::load_all(quiet = TRUE)
  library(lme4)
}))
x <- do.call(rbind, parallel::parLapply(cl, split(d, d$rep), fit_all))
parallel::stopCluster(cl)
if (length(args) > 3) saveRDS(list(x = x, true = true), args[4])
se <- apply(x, 2, sd) / sqrt(nrow(x))
print(round(cbind(true = true, mean = colMeans(x), z = (colMeans(x) - true) / se), 3))
