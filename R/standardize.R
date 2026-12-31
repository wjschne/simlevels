# Standardized models ----

# What cannot be standardized yet, and what cannot be specified (MOD-9)
check_standardized <- function(terms, variables, levels, family) {
  paths <- terms[terms$type == "path", ]
  stop_unsupported <- function(...) stop_model("With `standardized = TRUE`, ", ...)
  if (length(family)) {
    stop_unsupported("the model cannot have binary or count variables yet, such as `", family[1], "`.")
  }
  if (any(nzchar(paths$slope))) {
    stop_unsupported("the model cannot have random slopes yet, such as `", paths$slope[nzchar(paths$slope)][1], "`.")
  }
  product <- lengths(paths$vars) > 1
  if (any(product)) {
    stop_unsupported("the model cannot have products or powers yet, such as `",
                     paste(paths$vars[product][[1]], collapse = ":"), "`.")
  }
  size <- variables$name[variables$type == "size"]
  if (length(size)) stop_unsupported("cluster sizes cannot be predictors yet, such as `", size[1], "`.")
  intercept <- lengths(paths$vars) == 0 & paths$value != 0
  if (any(intercept)) {
    stop_unsupported("every mean is 0. Remove the intercept of `", paths$lhs[intercept][1], "` at the ",
                     levels[paths$level[intercept][1]], " level.")
  }
  covs <- terms[terms$type == "cov", ]
  home <- variables$level[match(covs$lhs, variables$name)]
  own <- covs$lhs == vapply(covs$vars, `[`, "", 1) & covs$level == home
  if (any(own)) {
    x <- covs$lhs[own][1]
    stop_unsupported("the variance of `", x, "` at the ", levels[home[own][1]], " level is solved for, ",
                     "so that its total variance is 1. Remove `", x, " ~~ ", x, "` there.")
  }
}

# Solves for the residual variance of each variable at the level where it
# belongs, so that its total variance is 1. `is_cor` has a matrix for each
# level that says which covariances were given as correlations.
standardize <- function(m, is_cor, center = FALSE) {
  home <- home_levels(m)
  load <- residual_loadings(m, center)
  # A variable's residual affects itself and what it causes, so this order
  # solves causes first
  own <- vapply(names(home), \(x) load[[home[[x]]]][, x], numeric(length(home)))
  own <- matrix(own, length(home), dimnames = list(names(home), names(home)))
  left <- names(home)
  while (length(left)) {
    q <- left[rowSums(own[left, left, drop = FALSE] != 0) == 1][1]
    left <- setdiff(left, q)
    l <- home[[q]]
    # The variance of q without its residual, which has an SD of `s`, is
    # `other`. With the residual, it is other + 2 * fixed + 2 * s * scaled + s^2
    other <- sum(vapply(seq_along(load), function(k) {
      b <- load[[k]][q, ]
      if (k == l) b[q] <- 0
      sum(b * (m$cov[[k]] %*% b))
    }, 1))
    others <- setdiff(colnames(m$cov[[l]]), q)
    # Until now, the residual of q had a variance of 1
    part <- load[[l]][q, others] * m$cov[[l]][q, others]
    cors <- is_cor[[l]][q, others]
    excess <- other + 2 * sum(part[!cors]) - 1
    if (excess > 1e-10) {
      stop_model(
        "`", q, "` cannot have a total variance of 1, because its predictors and its variances at higher levels ",
        "already give it a variance of ", format(1 + excess, digits = 3), ". Use smaller effects or variances."
      )
    }
    scaled <- sum(part[cors])
    s <- sqrt(scaled^2 + max(-excess, 0)) - scaled
    m$cov[[l]][q, others[cors]] <- m$cov[[l]][others[cors], q] <- s * m$cov[[l]][q, others[cors]]
    m$cov[[l]][q, q] <- s^2
  }
  for (l in seq_along(m$levels)) check_solved(m$cov[[l]], m$levels[l])
  m
}

# Covariances that were possible with a variance of 1 can be impossible with
# the variances that were solved for
check_solved <- function(s, level) {
  sds <- sqrt(diag(s))
  bad <- which(upper.tri(s) & abs(s) > outer(sds, sds) * (1 + 1e-8), arr.ind = TRUE)
  if (nrow(bad)) {
    x <- rownames(s)[bad[1, ]]
    stop_model(
      "The covariance `", x[1], " ~~ ", x[2], "` at the ", level, " level is too large for the residual variances ",
      "that were solved for (", format(s[x[1], x[1]], digits = 3), " and ", format(s[x[2], x[2]], digits = 3),
      "). To set the correlation instead, use `cor()`."
    )
  }
  check_possible(s, level)
}

# Every variable is a weighted sum of the residuals of all levels. Returns a
# matrix of weights for each level, with a row for each variable. Follows the
# rule in dev/ARCHITECTURE.md, as sim_once() does, for models with fixed
# slopes and no products.
residual_loadings <- function(m, center) {
  home <- home_levels(m)
  top <- length(m$levels)
  at <- match(m$terms$level, m$levels)
  sources <- lapply(m$cov, rownames)
  from <- rep(seq_len(top), lengths(sources))
  sources <- unlist(sources, use.names = FALSE)

  store <- new.env(parent = emptyenv())
  memo <- function(key, f) {
    if (is.null(store[[key]])) store[[key]] <- f()
    store[[key]]
  }
  equation <- function(q, l, x_value) {
    out <- numeric(length(sources))
    for (i in which(m$terms$outcome == q & at == l & lengths(m$terms$vars) > 0)) {
      out <- out + m$terms$value[i] * x_value(m$terms$vars[[i]])
    }
    out
  }
  value <- function(q, l) memo(paste("value", l, q), function() {
    above <- if (l < top) value(q, l + 1L) else 0
    above + (from == l & sources == q) + equation(q, l, \(x) predictor(x, l))
  })
  cluster_mean <- function(q, l) memo(paste("mean", l, q), function() {
    out <- value(q, l)
    # A centered predictor has an expected value of 0
    if (!center) for (lower in seq_len(l - 1L)) out <- out + equation(q, lower, \(x) cluster_mean(x, l))
    out
  })
  predictor <- function(x, l) {
    score <- if (home[[x]] < l) cluster_mean(x, l) else value(x, l)
    if (center && l < top) score - cluster_mean(x, l + 1L) else score
  }
  all <- do.call(rbind, lapply(names(home), \(q) value(q, home[[q]])))
  dimnames(all) <- list(names(home), sources)
  lapply(seq_len(top), \(l) all[, from == l, drop = FALSE])
}

announce_solved <- function(m) {
  home <- home_levels(m)
  lines <- vapply(sort(unique(home)), function(l) {
    v <- names(home)[home == l]
    paste0("  at the ", m$levels[l], " level: ", paste(v, "=", format_number(diag(m$cov[[l]])[v]), collapse = ", "))
  }, "")
  message("Residual variances that give every variable a total variance of 1:\n", paste(lines, collapse = "\n"))
}
