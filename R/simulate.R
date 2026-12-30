# Simulate data ----

#' Simulate multilevel data
#'
#' Simulates data from a multilevel path model with any number of nested
#' levels. All the variables are simulated in one call, whatever the order of
#' the equations.
#'
#' @details
#' **Sizes.** `n` has one entry for each level of the model, named by level.
#' For the highest level, it is the number of units. For each lower level, it
#' is the number of units in each cluster of the level above:
#'
#' * a number, if every cluster has the same size
#' * a vector with one size for each cluster
#' * a function that is given the number of clusters and returns a size for
#'   each, such as `\(k) rpois(k, 28)`
#'
#' Sizes are rounded, and those below `min_size` are raised to it, with a
#' message.
#'
#' **Predictors from lower levels.** When a variable of a lower level predicts
#' something at a higher level, the predictor is its true (expected) cluster
#' mean, not the mean of the units that were simulated. By default, a variable
#' also predicts as a raw score at its own level, so that its effect at a
#' higher level is a *contextual* effect: what the cluster mean adds to the
#' effect of the unit's own score. With `center = TRUE`, predictors are
#' centered on their true cluster means in the next level up (except cluster
#' sizes), so that the effect at a higher level is the *between-cluster*
#' effect.
#'
#' **Singular fits.** A mixed model has a singular fit if an estimated variance
#' of a random effect is 0, or if random effects are estimated to be perfectly
#' correlated. A warning says so if at least 25% of data sets from a design are
#' likely to have one, for any outcome with random effects. The percentage is
#' an approximation for the model in [get_formula()], fitted with
#' `lme4::lmer()`, and is worked out from the first data set. The data are not
#' affected. To turn off only this warning, use
#' `suppressWarnings(..., classes = "simlevels_singular")`. There is no check
#' with `center = TRUE`, or of clusters that all have one unit.
#'
#' **Many data sets.** `reps` data sets are held in memory at once. For large
#' studies, use `errors = FALSE`, or simulate in batches.
#'
#' @param m model syntax or an [ml_model()]. To simulate from one model
#'   repeatedly, make the `ml_model()` first, so that it is checked only once.
#' @param n list of sizes, named by level (see Details)
#' @param reps number of data sets. Default is `1`.
#' @param errors include random slopes, random effects, and residuals? Default
#'   is `TRUE`.
#' @param center center predictors on their true cluster means? Default is
#'   `FALSE` (see Details).
#' @param min_size smallest number of units in a cluster. Default is `1`.
#'
#' @returns A tibble with one row for each unit of the lowest level. Its
#'   columns are
#' * `rep`: the number of the data set, if `reps` is more than 1
#' * an ID for each level but the lowest, named by level and highest first. IDs
#'   are unique within a data set.
#' * the variables
#' * `n_` and the name of a level: the number of its units in the cluster
#' * if `errors = TRUE`, the random slopes, by name; the random effect of `Y`
#'   at the class level as `u_Y_class`; and the residual of an outcome `Y` at
#'   the level where it belongs as `e_Y`. Those that do not vary are left out.
#' @export
#'
#' @examples
#' m <- ml_model('
#'   level: student
#'     Reading ~ rv("s_vocab")*Vocab
#'     Reading ~~ 2500*Reading
#'     Vocab ~~ 1*Vocab
#'   level: class
#'     Reading ~ 500*1 + 20*Consc
#'     s_vocab ~ 30*1 + -4*Consc
#'     Consc ~~ 1*Consc
#'     Vocab ~~ 0*Vocab
#'     Reading ~~ 625*Reading + cor(-.4)*s_vocab
#'     s_vocab ~~ 100*s_vocab
#' ')
#'
#' # 20 classes of the same size
#' sim_multilevel(m, n = list(class = 20, student = 25))
#'
#' # Random class sizes
#' sim_multilevel(m, n = list(class = 20, student = \(k) rpois(k, 25)))
#'
#' # Three data sets
#' sim_multilevel(m, n = list(class = 20, student = 25), reps = 3, errors = FALSE)
sim_multilevel <- function(m, n, reps = 1, errors = TRUE, center = FALSE, min_size = 1) {
  m <- ml_model(m)
  n <- check_n(n, m$levels)
  if (!is_count(reps)) stop_model("`reps` must be a whole number of at least 1.")
  if (!is_count(min_size)) stop_model("`min_size` must be a whole number of at least 1.")
  if (!is_switch(errors)) stop_model("`errors` must be TRUE or FALSE.")
  if (!is_switch(center)) stop_model("`center` must be TRUE or FALSE.")

  plan <- make_plan(m, errors)
  sims <- lapply(seq_len(reps), \(i) sim_once(plan, n, center, min_size))
  report_size_changes(do.call(rbind, lapply(sims, `[[`, "changes")), min_size)
  # Mixed models of centered data are not the ones in get_formula()
  if (!center) warn_singular(m, sims[[1]]$data)
  rows <- vapply(sims, `[[`, 1L, "rows")
  columns <- lapply(
    stats::setNames(nm = names(sims[[1]]$data)),
    \(x) unlist(lapply(sims, \(s) s$data[[x]]), use.names = FALSE)
  )
  if (reps > 1) columns <- c(list(rep = rep(seq_len(reps), rows)), columns)
  tibble::new_tibble(columns, nrow = sum(rows))
}

is_switch <- function(x) is.logical(x) && length(x) == 1 && !is.na(x)

# What is the same in every data set ----

make_plan <- function(m, errors) {
  levels <- m$levels
  v <- m$variables
  home <- stats::setNames(match(v$level, levels), v$name)
  is_size <- stats::setNames(v$type == "size", v$name)
  # equations[[level]][[outcome]] is a list of terms
  equations <- lapply(levels, function(l) {
    rows <- which(m$terms$level == l)
    terms <- lapply(rows, \(i) list(value = m$terms$value[i], slope = m$terms$slope[i], vars = m$terms$vars[[i]]))
    split(terms, factor(m$terms$outcome[rows], unique(m$terms$outcome[rows])))
  })
  plan <- list(
    levels = levels, home = home, is_size = is_size, equations = equations,
    roots = lapply(m$cov, cov_root),
    variables = v$name[v$type == "variable"]
  )
  plan$errors <- if (errors) error_columns(m, plan)
  names <- c("rep", rev(levels[-1]), plan$variables, paste0("n_", levels[-length(levels)]), plan$errors$column)
  if (anyDuplicated(names)) {
    stop_model("Two columns would be named `", names[duplicated(names)][1],
               "`. Rename the variable, or use `errors = FALSE`.")
  }
  plan
}

# Random slopes, random effects, and residuals to return (DATA-3)
error_columns <- function(m, plan) {
  slopes <- m$variables$name[m$variables$type == "slope"]
  out <- data.frame(
    column = slopes,
    name = slopes,
    level = unname(plan$home[slopes]),
    what = rep("value", length(slopes))
  )
  # A variable with no predictors or random effects is its own residual
  composite <- c(
    m$terms$outcome[lengths(m$terms$vars) > 0],
    unlist(lapply(seq_along(m$levels), \(l) setdiff(names(which(diag(m$cov[[l]]) > 0)), names(which(plan$home == l)))))
  )
  residual <- function(name, l) {
    at_home <- plan$home[[name]] == l && !name %in% slopes
    if (at_home && !name %in% composite) return(NULL)
    data.frame(
      column = if (at_home) paste0("e_", name) else paste0("u_", name, "_", m$levels[l]),
      name = name, level = l, what = "residual"
    )
  }
  for (l in rev(seq_along(m$levels))) {
    vary <- names(which(diag(m$cov[[l]]) > 0))
    vary <- c(plan$variables, slopes)[c(plan$variables, slopes) %in% vary]
    out <- rbind(out, do.call(rbind, lapply(vary, residual, l = l)))
  }
  out
}

# The matrix that turns independent normal variables into residuals, for the
# quantities that vary
cov_root <- function(s) {
  s <- s[diag(s) > 0, diag(s) > 0, drop = FALSE]
  if (!length(s)) return(s)
  eg <- eigen(s, symmetric = TRUE)
  root <- t(eg$vectors) * sqrt(pmax(eg$values, 0))
  colnames(root) <- colnames(s)
  root
}

# One data set ----

# Implements the rule in dev/ARCHITECTURE.md: the value of a quantity at a
# level is its value one level up, plus its equation, plus its residual.
# Values are computed when first needed. ml_model() has checked for loops.
sim_once <- function(plan, n, center, min_size) {
  levels <- plan$levels
  top <- length(levels)
  units <- make_units(n, levels, min_size)
  # Drawn before anything is computed, so that the order of the equations does
  # not matter (MOD-6)
  residuals <- lapply(seq_len(top), function(l) {
    k <- ncol(plan$roots[[l]])
    matrix(stats::rnorm(units$units[l] * k), ncol = k) %*% plan$roots[[l]]
  })

  store <- new.env(parent = emptyenv())
  memo <- function(key, f) {
    if (is.null(store[[key]])) store[[key]] <- f()
    store[[key]]
  }
  from_above <- \(x, l) x[units$parent[[l]]]

  value <- function(q, l) {
    if (plan$is_size[[q]]) return(units$size[[l - 1L]])
    memo(paste("value", l, q), function() {
      out <- if (l < top) from_above(value(q, l + 1L), l) else numeric(units$units[l])
      if (q %in% colnames(residuals[[l]])) out <- out + residuals[[l]][, q]
      for (term in plan$equations[[l]][[q]]) {
        b <- if (nzchar(term$slope)) from_above(value(term$slope, l + 1L), l) else term$value
        for (x in term$vars) b <- b * predictor(x, l)
        out <- out + b
      }
      out
    })
  }
  score <- \(x, l) if (plan$home[[x]] < l) cluster_mean(x, l) else value(x, l)
  predictor <- function(x, l) {
    if (center && l < top && !plan$is_size[[x]]) {
      score(x, l) - from_above(cluster_mean(x, l + 1L), l)
    } else {
      score(x, l)
    }
  }
  # Expected value of `q`, given everything at level `l` and above
  cluster_mean <- function(q, l) memo(paste("mean", l, q), function() {
    out <- value(q, l)
    for (lower in seq_len(l - 1L)) {
      for (term in plan$equations[[lower]][[q]]) {
        if (length(term$vars) && center) {
          # A centered predictor has an expected value of 0, but products do not
          if (length(term$vars) > 1 || plan$is_size[[term$vars]]) stop_mean(q, levels[l], term, plan$is_size)
          next
        }
        b <- if (nzchar(term$slope)) value(term$slope, l) else term$value
        for (x in term$vars) b <- b * cluster_mean(x, l)
        out <- out + b
      }
    }
    out
  })

  # Position of each lowest-level unit's cluster at every level
  position <- vector("list", top)
  position[[1]] <- seq_len(units$units[1])
  for (l in seq_len(top - 1L)) position[[l + 1L]] <- units$parent[[l]][position[[l]]]
  data <- position[rev(seq_len(top)[-1])]
  names(data) <- rev(levels[-1])
  for (v in plan$variables) data[[v]] <- value(v, plan$home[[v]])[position[[plan$home[[v]]]]]
  for (l in seq_len(top - 1L)) data[[paste0("n_", levels[l])]] <- units$size[[l]][position[[l + 1L]]]
  for (i in seq_len(NROW(plan$errors))) {
    e <- plan$errors[i, ]
    x <- if (e$what == "value") value(e$name, e$level) else residuals[[e$level]][, e$name]
    data[[e$column]] <- x[position[[e$level]]]
  }
  list(data = data, rows = units$units[1], changes = units$changes)
}
