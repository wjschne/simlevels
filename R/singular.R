# Singular fits ----

# How likely is a mixed model of each outcome to have a singular fit?
#
# The estimated covariance matrix of the random effects is about B - V. V is
# the error variance of one cluster's effects, and B is the covariance matrix
# of the clusters' estimated effects, which is Wishart with mean G + V. The fit
# is singular if B - V is not positive definite. dev/checks/singular.R compares
# the probability of that with fits from lmer().

# Warns if a design is likely to give singular fits. The warning has a class so
# that it can be suppressed alone.
warn_singular <- function(m, data, eta = NULL, limit = .25) {
  x <- singular_risk(m, data, eta)
  if (is.null(x)) return(invisible())
  # The fit of an outcome is singular if it is at any level
  risk <- vapply(split(x$risk, factor(x$outcome, unique(x$outcome))), \(p) 1 - prod(1 - p), 1)
  risk <- risk[risk >= limit]
  if (!length(risk)) return(invisible())
  warning(structure(
    class = c("simlevels_singular", "warning", "condition"),
    list(call = NULL, message = paste0(
      "With this design, mixed models are likely to have singular fits:\n",
      paste0("  ", names(risk), ": about ", round(100 * risk), "% of data sets", collapse = "\n"),
      "\nThe random effects vary too little to estimate well from these clusters. ",
      "Use more clusters, larger clusters, or larger variances of random effects."
    ))
  ))
}

#' @param m an `ml_model`
#' @param data columns of one data set, as made by `sim_once()`
#' @param eta linear predictors of the binary and count variables, for each row
#'   of `data`, named by variable
#' @returns A data frame with one row for each outcome and level with random
#'   effects: `outcome`, `level`, and `risk`
#' @noRd
singular_risk <- function(m, data, eta = NULL) {
  outcomes <- m$variables$name[m$variables$type == "variable"]
  do.call(rbind, lapply(outcomes, \(y) outcome_risk(m, y, data, eta[[y]])))
}

outcome_risk <- function(m, outcome, data, eta = NULL) {
  home <- home_levels(m)
  l0 <- home[[outcome]]
  s2 <- m$cov[[l0]][outcome, outcome]
  random <- Filter(\(x) x$level > l0, expand_outcome(m, outcome)$random)
  f <- m$family[m$family$name == outcome, ]
  # The approximation is for independent residuals
  if (any(m$ar$name %in% c(outcome, vapply(random, `[[`, "", "name")))) return(NULL)
  if (!length(random) || (s2 == 0 && !nrow(f))) return(NULL)
  # What each unit says about the outcome's mean, or its linear predictor
  weight <- if (nrow(f) && f$family == "ordinal") category_information(eta, f, thresholds_of(m, outcome))
  else if (nrow(f)) unit_information(eta, f) else rep(1 / s2, length(data[[outcome]]))
  top <- length(m$levels)
  # One row for each unit of the outcome's level
  if (l0 > 1) {
    keep <- !duplicated(data[[m$levels[l0]]])
    data <- lapply(data, `[`, keep)
    weight <- weight[keep]
  }
  column <- function(x, l) {
    if (home[[x]] < l) stats::ave(data[[x]], data[[m$levels[l]]]) else data[[x]]
  }
  # Random effects with the same predictors have the same column of z
  code <- vapply(random, \(x) factor_code(term_factors(x$vars, m, home)), "")
  codes <- unique(code)
  # Data for an outcome above the lowest level do not have these means
  if (l0 > 1 && any(grepl("^ave\\(|:ave\\(|I\\(ave\\(", codes))) return(NULL)
  z <- vapply(random[match(codes, code)], function(x) {
    out <- rep(1, length(data[[outcome]]))
    for (i in seq_along(x$vars)) out <- out * column(names(x$vars)[i], x$vars[[i]])
    out
  }, numeric(length(data[[outcome]])))
  z <- matrix(z, ncol = length(codes))
  # Predictors on the same scale, for accuracy
  scale <- sqrt(colMeans(z^2))
  scale[scale == 0] <- 1
  z <- sweep(z, 2, scale, `/`)
  level <- vapply(random, `[[`, 1L, "level")
  k <- length(codes)

  # Information about the effects of each cluster, as rows of k^2 values
  pairs <- expand.grid(a = seq_len(k), b = seq_len(k))
  info <- z[, pairs$a, drop = FALSE] * z[, pairs$b, drop = FALSE] * weight
  id <- NULL
  out <- NULL
  for (l in (l0 + 1L):top) {
    if (is.null(id)) {
      group <- data[[m$levels[l]]]
    } else {
      group <- data[[m$levels[l]]][match(id, data[[m$levels[l - 1L]]])]
    }
    units <- nrow(info)
    info <- rowsum(info, group)
    id <- as.integer(rownames(info))
    here <- which(level == l)
    if (!length(here)) next
    load <- outer(codes, code[here], `==`) * scale
    names <- vapply(random[here], `[[`, "", "name")
    g <- load %*% m$cov[[l]][names, names, drop = FALSE] %*% t(load)
    vary <- which(diag(g) > 0)
    parents <- if (l < top) length(unique(data[[m$levels[l + 1L]]])) else 1L
    mean_info <- matrix(colMeans(info), k)[vary, vary, drop = FALSE]
    # lmer() refuses to fit effects of clusters that have only one unit each
    if (length(id) < units) {
      out <- rbind(out, data.frame(
        outcome = outcome, level = m$levels[l],
        risk = wishart_risk(g[vary, vary, drop = FALSE], mean_info, length(id) - parents)
      ))
    }
    # What each cluster says about effects at the next level
    if (l < top) {
      info <- t(apply(info, 1, \(i) {
        i <- matrix(i, k)
        i %*% solve(diag(k) + g %*% i, tol = 0)
      }))
      info <- matrix(info, ncol = k^2)
    }
  }
  out
}

# Probability that B - V is not positive definite. `info` is the inverse of V.
# In the directions of the eigenvectors of V^-1 G, V is an identity matrix and
# the mean of B is diagonal, with values lambda.
wishart_risk <- function(g, info, df, draws = 4000) {
  p <- ncol(g)
  if (df < p) return(1)
  root <- cov_root(g)
  lambda <- 1 + pmax(eigen(root %*% info %*% t(root), TRUE, TRUE)$values, 0)
  if (p == 1) return(stats::pchisq(df / lambda, df))
  # Bartlett's decomposition: B = A A', where A is lower triangular. Each
  # element of `a` and `b` has the values of all the draws.
  keep_seed({
    a <- lapply(seq_len(p), \(i) lapply(seq_len(i), \(j) {
      x <- if (i == j) sqrt(stats::rchisq(draws, df - i + 1)) else stats::rnorm(draws)
      x * sqrt(lambda[i] / df)
    }))
  })
  b <- lapply(seq_len(p), \(i) lapply(seq_len(i), \(j) {
    Reduce(`+`, lapply(seq_len(j), \(h) a[[i]][[h]] * a[[j]][[h]])) - (i == j)
  }))
  # Positive definite if every pivot of Gaussian elimination is positive
  ok <- rep(TRUE, draws)
  for (h in seq_len(p)) {
    pivot <- b[[h]][[h]]
    ok <- ok & pivot > 0
    for (i in seq_len(p)[-seq_len(h)]) {
      for (j in (h + 1L):i) b[[i]][[j]] <- b[[i]][[j]] - b[[i]][[h]] * b[[j]][[h]] / pivot
    }
  }
  1 - mean(ok)
}

# Evaluates `code` with a fixed seed, and leaves the user's random numbers as
# they were (ARG-3, MOD-6)
keep_seed <- function(code) {
  old <- globalenv()$.Random.seed
  on.exit(if (is.null(old)) {
    rm(".Random.seed", envir = globalenv())
  } else {
    assign(".Random.seed", old, envir = globalenv())
  })
  set.seed(1, "Mersenne-Twister", "Inversion", "Rejection")
  force(code)
}
