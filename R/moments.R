# Exact means and variances ----

# Every normal variable is a polynomial in the residuals of all levels: a sum
# of residuals if slopes are fixed, and with products of them if slopes are
# random or predictors are multiplied. A polynomial is a named vector of
# coefficients. A name has the numbers of the residuals that are multiplied, in
# order, such as "2,2,5". The name of the constant is "".

poly_factors <- function(key) as.integer(strsplit(key, ",", fixed = TRUE)[[1]])

poly_add <- function(...) {
  x <- c(...)
  if (!length(x)) return(numeric())
  out <- vapply(split(unname(x), factor(names(x), unique(names(x)))), sum, 1)
  out[out != 0]
}

poly_times <- function(a, b) {
  if (!length(a) || !length(b)) return(numeric())
  i <- rep(seq_along(a), length(b))
  j <- rep(seq_along(b), each = length(a))
  factors <- mapply(c, lapply(names(a), poly_factors)[i], lapply(names(b), poly_factors)[j], SIMPLIFY = FALSE)
  keys <- vapply(factors, \(x) paste(sort(x), collapse = ","), "")
  poly_add(stats::setNames(unname(a)[i] * unname(b)[j], keys))
}

# Expected value of a polynomial in normal variables with means of 0 and the
# covariance matrix `sigma` (Isserlis' theorem): the expected value of a product
# is a sum over all the ways to pair its factors
poly_mean <- function(p, sigma) {
  store <- new.env(parent = emptyenv())
  moment <- function(x) {
    if (!length(x)) return(1)
    if (length(x) %% 2) return(0)
    key <- paste(x, collapse = ",")
    if (is.null(store[[key]])) {
      pairs <- sigma[x[1], x[-1]]
      store[[key]] <- sum(vapply(which(pairs != 0), \(k) pairs[k] * moment(x[-c(1, k + 1)]), 1))
    }
    store[[key]]
  }
  sum(p * vapply(lapply(names(p), poly_factors), moment, 1))
}

poly_var <- function(p, sigma) poly_mean(poly_times(p, p), sigma) - poly_mean(p, sigma)^2

# The residuals of all levels, and their covariance matrix
residual_sources <- function(m) {
  level <- rep(seq_along(m$cov), vapply(m$cov, nrow, 1L))
  sigma <- matrix(0, length(level), length(level))
  for (l in seq_along(m$cov)) sigma[level == l, level == l] <- m$cov[[l]]
  list(name = unlist(lapply(m$cov, rownames), use.names = FALSE), level = level, sigma = sigma)
}

# The polynomial of a variable at the level where it belongs. Follows the rule
# in dev/ARCHITECTURE.md, as sim_once() does. Binary and count variables,
# and cluster sizes are not polynomials. Supplied values are taken to be 0.
variable_polynomial <- function(m, name, center = FALSE) {
  home <- home_levels(m)
  top <- length(m$levels)
  at <- match(m$terms$level, m$levels)
  sources <- residual_sources(m)

  store <- new.env(parent = emptyenv())
  memo <- function(key, f) {
    if (is.null(store[[key]])) store[[key]] <- f()
    store[[key]]
  }
  # Sum of the terms of an equation, with slopes from `slope_level`
  equation <- function(q, l, slope_level, x_value, skip = FALSE) {
    out <- numeric()
    for (i in which(m$terms$outcome == q & at == l)) {
      x <- m$terms$vars[[i]]
      if (skip && length(x)) next
      slope <- m$terms$slope[i]
      term <- if (nzchar(slope)) value(slope, slope_level) else stats::setNames(m$terms$value[i], "")
      for (v in x) term <- poly_times(term, x_value(v))
      out <- poly_add(out, term)
    }
    out
  }
  value <- function(q, l) memo(paste("value", l, q), function() {
    own <- which(sources$level == l & sources$name == q)
    poly_add(
      if (l < top) value(q, l + 1L),
      stats::setNames(rep(1, length(own)), own),
      equation(q, l, l + 1L, \(x) predictor(x, l))
    )
  })
  cluster_mean <- function(q, l) memo(paste("mean", l, q), function() {
    # A centered predictor has an expected value of 0
    lower <- lapply(seq_len(l - 1L), \(k) equation(q, k, l, \(x) cluster_mean(x, l), skip = center))
    do.call(poly_add, c(list(value(q, l)), lower))
  })
  predictor <- function(x, l) {
    score <- if (home[[x]] < l) cluster_mean(x, l) else value(x, l)
    if (center && l < top) poly_add(score, -cluster_mean(x, l + 1L)) else score
  }
  value(name, home[[name]])
}
