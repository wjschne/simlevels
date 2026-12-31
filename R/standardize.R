# Standardized models ----

# Names of the variables with a total variance of 1: all but cluster sizes,
# random slopes, and variables on their own scale, which are binary, ordinal, and count
# variables and those with supplied values
standardized_names <- function(variables, own_scale) {
  setdiff(variables$name[variables$type == "variable"], own_scale)
}

# Random slopes in the equations of standardized variables, and in the
# equations of those slopes
their_slopes <- function(outcome, slope, standardized) {
  found <- standardized
  repeat {
    new <- setdiff(slope[outcome %in% found & nzchar(slope)], found)
    if (!length(new)) return(setdiff(found, standardized))
    found <- c(found, new)
  }
}

# What cannot be standardized yet, and what cannot be specified (MOD-9). The
# equations of binary and count variables can have anything, because no
# standardized variable depends on them.
check_standardized <- function(terms, variables, levels, discrete, supplied = character()) {
  v <- standardized_names(variables, c(discrete, supplied))
  stop_unsupported <- function(...) stop_model("With `standardized = TRUE`, ", ...)
  paths <- terms[terms$type == "path", ]
  sizes <- variables$name[variables$type == "size"]
  for (i in which(paths$lhs %in% c(v, their_slopes(paths$lhs, paths$slope, v)))) {
    x <- intersect(paths$vars[[i]], c(discrete, sizes))
    if (length(x)) {
      stop_unsupported(if (x[1] %in% sizes) "cluster sizes" else "binary, ordinal, and count variables",
                       " can predict only binary, ordinal, and count variables yet, but `", x[1], "` predicts `", paths$lhs[i], "`.")
    }
  }
  paths <- paths[paths$lhs %in% v, ]
  intercept <- lengths(paths$vars) == 0 & paths$value != 0
  if (any(intercept)) {
    stop_unsupported("the intercept of `", paths$lhs[intercept][1], "` is solved for, so that its mean is 0. ",
                     "Remove its intercept at the ", levels[paths$level[intercept][1]], " level.")
  }
  covs <- terms[terms$type == "cov" & terms$lhs %in% v, ]
  home <- variables$level[match(covs$lhs, variables$name)]
  own <- covs$lhs == vapply(covs$vars, `[`, "", 1) & covs$level == home
  if (any(own)) {
    x <- covs$lhs[own][1]
    stop_unsupported("the variance of `", x, "` at the ", levels[home[own][1]], " level is solved for, ",
                     "so that its total variance is 1. Remove `", x, " ~~ ", x, "` there.")
  }
}

# Solves for the residual variance of each variable at the level where it
# belongs, so that its total variance is 1, and for its intercept, so that its
# mean is 0. That is so when supplied values are 0: they have no residuals, so
# they add nothing to either. `is_cor` has a matrix for each level that says which covariances
# were given as correlations.
standardize <- function(m, is_cor, center = FALSE) {
  home <- home_levels(m)
  for (q in causes_first(m)) {
    l <- home[[q]]
    p <- variable_polynomial(m, q, center)
    sources <- residual_sources(m)
    own <- which(sources$name == q & sources$level == l)
    # A variable is its own residual, which has an SD of `s`, plus the rest. Its
    # variance is var(rest) + 2 * fixed + 2 * s * scaled + s^2
    rest <- p[names(p) != own]
    others <- setdiff(colnames(m$cov[[l]]), q)
    cors <- others[is_cor[[l]][q, others]]
    # Covariance of the residual with the rest. Until now, its SD was 1
    with_rest <- function(x) {
      sigma <- sources$sigma
      drop <- sources$level == l & !sources$name %in% x
      sigma[own, drop] <- sigma[drop, own] <- 0
      poly_mean(poly_times(rest, stats::setNames(1, own)), sigma)
    }
    excess <- poly_var(rest, sources$sigma) + 2 * with_rest(setdiff(others, cors)) - 1
    if (excess > 1e-10) {
      stop_model(
        "`", q, "` cannot have a total variance of 1, because its predictors and its variances at higher levels ",
        "already give it a variance of ", format(1 + excess, digits = 3), ". Use smaller effects or variances."
      )
    }
    scaled <- with_rest(cors)
    s <- sqrt(scaled^2 + max(-excess, 0)) - scaled
    m$cov[[l]][q, cors] <- m$cov[[l]][cors, q] <- s * m$cov[[l]][q, cors]
    m$cov[[l]][q, q] <- s^2
    m <- set_intercept(m, q, -poly_mean(p, residual_sources(m)$sigma))
  }
  for (l in seq_along(m$levels)) check_solved(m$cov[[l]], m$levels[l])
  m
}

# Standardized variables, each after those that it depends on. There are no
# feedback loops, because check_loops() has refused them.
causes_first <- function(m) {
  left <- standardized_names(m$variables, c(m$family$name, m$supplied))
  causes <- lapply(stats::setNames(nm = left), function(q) {
    equations <- m$terms$outcome %in% c(q, their_slopes(m$terms$outcome, m$terms$slope, q))
    setdiff(unlist(m$terms$vars[equations]), q)
  })
  out <- character()
  while (length(left)) {
    ready <- vapply(causes[left], \(x) !any(x %in% left), NA)
    out <- c(out, left[if (any(ready)) ready else 1])
    left <- setdiff(left, out)
  }
  out
}

# At the highest level, where intercepts usually are. An intercept of 0 is left
# out.
set_intercept <- function(m, q, value) {
  if (abs(value) < 1e-12) return(m)
  terms <- m$terms[m$terms$outcome != q | lengths(m$terms$vars) > 0, ]
  top <- m$levels[length(m$levels)]
  new <- tibble::tibble(level = top, outcome = q, value = value, slope = "", vars = list(character()))
  before <- c(which(terms$level == top & terms$outcome == q), nrow(terms) + 1)[1] - 1
  m$terms <- rbind(terms[seq_len(before), ], new[names(terms)], terms[seq_len(nrow(terms)) > before, ])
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

announce_solved <- function(m) {
  home <- home_levels(m)[standardized_names(m$variables, c(m$family$name, m$supplied))]
  if (!length(home)) return(invisible())
  lines <- vapply(sort(unique(home)), function(l) {
    v <- names(home)[home == l]
    paste0("  at the ", m$levels[l], " level: ", paste(v, "=", format_number(diag(m$cov[[l]])[v]), collapse = ", "))
  }, "")
  when <- if (length(m$supplied)) paste0(" when ", paste(m$supplied, collapse = " and "), if (length(m$supplied) == 1) " is" else " are", " 0")
  message("Residual variances that give ", if (nrow(m$family) || length(m$supplied)) "normal variables" else "every variable",
          " a total variance of 1", when, ":\n", paste(lines, collapse = "\n"))
  i <- which(lengths(m$terms$vars) == 0 & m$terms$value != 0 & m$terms$outcome %in% names(home))
  if (length(i)) {
    message("Intercepts that give them a mean of 0:\n  at the ", m$terms$level[i[1]], " level: ",
            paste(m$terms$outcome[i], "=", format_number(m$terms$value[i]), collapse = ", "))
  }
}
