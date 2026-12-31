# Read and check a model ----

#' Read a multilevel path model
#'
#' Reads a multilevel path model in lavaan syntax and checks that data can be
#' simulated from it.
#'
#' @details
#' **Levels.** The model has a block of equations for each level, from lowest
#' to highest. Each starts with the name of its level (e.g., `level: student`).
#'
#' **Equations.** Every term needs a value.
#'
#' | Syntax | Meaning |
#' |---|---|
#' | `Y ~ 10*1` | Mean or intercept |
#' | `Y ~ 0.5*X` | Effect of `X` |
#' | `Y ~ 0.5*X:Z` | Interaction |
#' | `Y ~ 0.5*X:X` | Quadratic effect (`X:X:X` for a cubic effect) |
#' | `Y ~ rv("s")*X` | Random slope named `s`, with its own equation at a higher level |
#' | `Y ~~ 2*Y` | Variance, or residual variance if `Y` has predictors |
#' | `Y ~~ 0.3*X` | Covariance (of residuals) |
#' | `Y ~~ cor(.3)*X` | Correlation (of residuals). This is not lavaan syntax. |
#' | `Y ~~ ar(.5)*Y` | Autocorrelation (of residuals). This is not lavaan syntax. |
#'
#' To subtract, add a negative value: `Y ~ 10*1 + -4*X`. An ordinal variable has
#' thresholds, as in `Y | -1*t1 + 1*t2`.
#'
#' **Where variables belong.** A variable belongs to the lowest level where it
#' appears. Its equations at higher levels describe its random intercept. For
#' example, if `Y` is in the equations of students, then `Y ~ 20*C` at the
#' class level is the effect of `C` on the class intercepts of `Y`.
#'
#' **Cross-level interactions** are effects on a random slope. For example, in
#' `s ~ 30*1 + -4*C`, the mean slope is 30, and it is 4 lower for each point of
#' `C`.
#'
#' **Binary and count variables** are named in `family`, as in
#' `list(Passed = binomial, Absences = poisson)`. As in `glm()`, their equations
#' are about a function of the expected value: by default, the log odds of a
#' binary variable (0 or 1) and the log of a count's mean. To use another link,
#' give the family with its link, as in `poisson("identity")`. The links are
#' logit, probit, cloglog, cauchit, and log for `binomial`, and log, identity,
#' and sqrt for `poisson`.
#'
#' These variables have no residual variance, because it depends on the
#' expected value. They can have random intercepts and slopes, and they can
#' predict other variables at their own level. They cannot be predictors at a
#' higher level yet, which would need their true cluster means.
#'
#' **Ordinal variables**, such as ratings, have thresholds in the model instead of an
#' intercept. With `Rating | -1*t1 + 0*t2 + 1.5*t3`, `Rating` has the values 1,
#' 2, 3, and 4: one more than the number of thresholds. Thresholds must increase.
#' The first is the log odds of a 1, the second is the log odds of a 1 or 2, and
#' so on, for a unit whose predictors and random effects are 0. Here, the
#' probability of a 1 is `plogis(-1)` = .27, and that of a 1 or 2 is
#' `plogis(0)` = .5. Positive
#' effects make higher values more likely, as in `ordinal::clmm()` and
#' `MASS::polr()`.
#'
#' The link is the logit. To use another, give the variable a
#' binomial family with that link, as in `list(Rating = binomial("probit"))`. The
#' links are logit, probit, and cauchit. With the probit link, the model is the
#' same as lavaan's: a normal variable with a residual variance of 1 is cut at the
#' thresholds. In other ways, ordinal variables are like binary ones: they have no
#' residual variance, and can predict other variables only at their own level.
#' As predictors, their values are the numbers 1, 2, 3, and so on.
#'
#' **Autocorrelated residuals.** In longitudinal data, residuals that are close
#' in time are often alike. With `Y ~~ 2*Y + ar(.5)*Y`, the residuals of `Y`
#' have a variance of 2, and
#'
#' * those of neighboring units correlate .5, those that are 2 units apart
#'   correlate .5^2 = .25, and so on. The units are in the order of the rows,
#'   within each cluster of the level above.
#' * with a time variable, as in `ar(.5, time)`, residuals correlate .5 if they
#'   are 1 unit of time apart, and .5^3 = .125 if they are 3 apart. This suits
#'   occasions that are not evenly spaced. The time variable must have
#'   different values within each cluster.
#'
#' This is a first-order autoregressive structure. It does not change the
#' variance of the residuals. Random intercepts and slopes can have it, too, at
#' the level where they vary. At the highest level, all the units are one
#' series.
#'
#' **Standardized models.** With `standardized = TRUE`, every normal variable has a mean
#' of 0 and a total variance of 1, over the units of the level where it belongs.
#' For example, the scores of students vary within and between classes, and the
#' two variances add up to 1. Then
#'
#' * The residual variance of each variable at the level where it belongs is
#'   solved for, so it cannot be specified. A message lists these variances.
#' * Intercepts are solved for, too. They are 0 in most models. Powers and some
#'   cross-level interactions would give an outcome a mean that is not 0, so it
#'   gets an intercept that makes up for it.
#' * Variances at higher levels can be specified, and are 0 if they are not.
#'   For a variable without predictors, the variance at the class level is the
#'   proportion of its variance that is between classes.
#' * Effects are in units of the *total* standard deviations of the variables.
#'   Software that standardizes each level separately, such as Mplus, gives
#'   different values.
#' * The means and variances of random slopes are not changed. A slope with a
#'   mean of .3 and a variance of .04 has an *SD* of .2, in the same units as
#'   other effects.
#' * It is an error if a variable's predictors and its variances at higher
#'   levels already give it a variance of more than 1.
#'
#' Binary, ordinal, and count variables are not standardized. Their equations are about
#' the log odds or the log of the mean, as always, and can have intercepts and
#' random slopes. An effect on them is for a predictor that is 1 total standard
#' deviation higher. They cannot predict standardized variables or their random
#' slopes yet, and neither can cluster sizes.
#'
#' **Supplied values.** Variables such as times and treatment groups can have
#' values that you give to [sim_multilevel()]. Name them in `supplied`, so that
#' the model has no variances for them. In a standardized model, they keep
#' their own units, and the other variables have means of 0 and total variances
#' of 1 *when all supplied values are 0*. For example, if a treatment group is 1
#' and a control group is 0, an effect of .5 is half of the standard deviation
#' within a group. If scores change over time, their mean and variance are 0 and
#' 1 at time 0, and can differ at other times. To standardize scores at another
#' time, make it time 0.
#'
#' **Cluster sizes** can be predictors. The number of students in a class is
#' `n_student`, which belongs to the class level.
#'
#' **Defaults.** Means are 0. Variances are 1, except those of random
#' intercepts and slopes, which are 0. A message lists variances that were not
#' specified.
#'
#' @param m model syntax as a single string, or an `ml_model`, which is
#'   returned as is
#' @param family list of the families of binary and count variables, named by
#'   variable (see Details). All other variables are normal.
#' @param standardized does every normal variable have a total variance of 1? Default
#'   is `FALSE` (see Details).
#' @param supplied names of the variables with values that will be supplied to
#'   [sim_multilevel()] (see Details). This is needed only if the model is
#'   standardized. Otherwise, it leaves their variances out of the model and
#'   its messages.
#'
#' @returns An object of class `ml_model`: a list with
#' * `levels`: names of the levels, lowest first
#' * `variables`: a tibble of the variables and random slopes, and the level
#'   where each belongs
#' * `terms`: a tibble with one row for each term of the equations
#' * `cov`: a list of the covariance matrix of the residuals at each level
#' * `ar`: a tibble of the autocorrelations of residuals
#' * `assumed`: a tibble of the variances that were not specified
#' * `family`: a tibble of the binary, ordinal, and count variables
#' * `thresholds`: a tibble of the thresholds of ordinal variables
#' * `standardized`: is the model standardized?
#' * `supplied`: names of the variables with supplied values
#' * `text`: the model syntax
#' @export
#'
#' @examples
#' ml_model('
#'   level: student
#'     Reading ~ rv("s_vocab")*Vocab
#'     Reading ~~ 2500*Reading
#'     Vocab ~~ 1*Vocab
#'   level: class
#'     Reading ~ 500*1 + 20*Consc
#'     s_vocab ~ 30*1 + -4*Consc
#'     Consc ~~ 1*Consc
#'     Reading ~~ 625*Reading + cor(-.4)*s_vocab
#'     s_vocab ~~ 100*s_vocab
#' ')
#'
#' # Every variable has a total variance of 1
#' ml_model('
#'   level: student
#'     Reading ~ .4*Vocab
#'   level: class
#'     Reading ~ .2*Consc
#'     Reading ~~ .1*Reading
#'     Vocab ~~ .2*Vocab
#' ', standardized = TRUE)
#'
#' # Scores have a variance of 1 at time 0 in the control group
#' ml_model('
#'   level: occasion
#'     Score ~ rv("s_time")*time
#'   level: person
#'     Score ~ .5*treatment
#'     s_time ~ .3*1
#'     Score ~~ .5*Score
#'     s_time ~~ .04*s_time
#' ', standardized = TRUE, supplied = c("time", "treatment"))
ml_model <- function(m, family = NULL, standardized = FALSE, supplied = NULL) {
  if (!is_switch(standardized)) stop_model("`standardized` must be TRUE or FALSE.")
  if (inherits(m, "ml_model")) {
    if (!is.null(family)) stop_model("`m` is already an `ml_model`. Use `family` when it is made from model syntax.")
    if (standardized && !m$standardized) {
      stop_model("`m` is already an `ml_model`. Use `standardized` when it is made from model syntax.")
    }
    if (!is.null(supplied)) stop_model("`m` is already an `ml_model`. Use `supplied` when it is made from model syntax.")
    return(m)
  }
  m <- read_model(m, family, standardized, supplied = supplied)
  announce_assumed(m$assumed)
  if (standardized) announce_solved(m)
  m
}

# ml_model() without the messages. The variances of a standardized model depend
# on whether predictors are centered.
read_model <- function(m, family = NULL, standardized = FALSE, center = FALSE, supplied = NULL) {
  if (!is.character(m) || length(m) != 1 || is.na(m) || !nzchar(trimws(m))) {
    stop_model("`m` must be model syntax in a single string.")
  }
  parsed <- parse_model(m)
  levels <- parsed$levels
  terms <- parsed$terms
  ar <- parsed$ar
  thresholds <- parsed$thresholds
  variables <- find_variables(terms, levels, ar, thresholds)
  check_ar_times(ar, variables, levels)
  check_thresholds(thresholds, terms, variables, levels)
  family <- check_family(family, variables, unique(thresholds$name))
  supplied <- check_supplied(supplied, variables)
  if (standardized) check_standardized(terms, variables, levels, family$name, supplied)
  covs <- lapply(seq_along(levels), \(l) residual_cov(l, terms, variables, levels, family$name))
  names(covs) <- levels
  assumed <- do.call(rbind, lapply(covs, attr, "assumed"))
  is_cor <- lapply(covs, attr, "is_cor")
  covs <- lapply(covs, \(s) structure(s, assumed = NULL, is_cor = NULL))
  times <- lapply(seq_along(levels), \(l) ar_sets(covs[[l]], ar[ar$level == l, ]))
  check_loops(terms, variables, levels, family$name, supplied, times)

  paths <- terms[terms$type == "path", c("level", "lhs", "value", "slope", "vars")]
  paths$level <- levels[paths$level]
  names(paths)[2] <- "outcome"
  variables$level <- levels[variables$level]
  ar$level <- levels[ar$level]
  thresholds$level <- levels[thresholds$level]
  if (standardized) {
    solved <- assumed$name %in% standardized_names(variables, c(family$name, supplied)) &
      assumed$level == variables$level[match(assumed$name, variables$name)]
    assumed <- assumed[!solved, ]
  }
  m <- structure(
    list(
      levels = levels,
      variables = tibble::as_tibble(variables),
      terms = tibble::as_tibble(paths),
      cov = covs,
      ar = tibble::as_tibble(ar),
      assumed = tibble::as_tibble(assumed),
      family = family,
      thresholds = tibble::as_tibble(thresholds),
      standardized = standardized,
      supplied = supplied,
      text = m
    ),
    class = "ml_model"
  )
  m <- set_supplied(m, supplied)
  if (standardized) m <- standardize(m, is_cor, center)
  check_ar(m)
  m
}

announce_assumed <- function(assumed) {
  if (nrow(assumed)) {
    message("Variances not specified, so assumed:\n", paste0("  ", format_assumed(assumed), collapse = "\n"))
  }
}

format_assumed <- function(assumed) {
  # One line for each level and value, lowest level first
  line <- paste0(assumed$value, " at the ", assumed$level, " level: ")
  vapply(unique(line), \(x) paste0(x, paste(assumed$name[line == x], collapse = ", ")), "", USE.NAMES = FALSE)
}

# Variables and random slopes ----

# One row per variable and random slope: name, level (number), and type
find_variables <- function(terms, levels, ar = NULL, thresholds = NULL) {
  slopes <- unique(terms$slope[nzchar(terms$slope)])
  used <- data.frame(
    name = c(terms$lhs, unlist(terms$vars), ar$name, ar$time[nzchar(ar$time)], thresholds$name),
    level = c(terms$level, rep(terms$level, lengths(terms$vars)), ar$level, ar$level[nzchar(ar$time)], thresholds$level)
  )
  sizes <- if (length(levels) > 1) paste0("n_", levels[-length(levels)])
  check_sizes(terms, used, sizes, levels)

  names <- setdiff(unique(used$name), c(slopes, sizes))
  if (!length(names)) stop_model("The model has no variables.")
  variables <- data.frame(
    name = names,
    level = vapply(names, \(v) min(used$level[used$name == v]), 1L, USE.NAMES = FALSE),
    type = rep("variable", length(names))
  )
  if (!any(variables$level == 1)) {
    stop_model("The lowest level, ", levels[1], ", has no variables.")
  }
  clash <- intersect(c(names, slopes), c(levels, "rep"))
  if (length(clash)) {
    stop_model("`", clash[1], "` is a variable, but it is also the name of an ID column.")
  }

  slope_level <- vapply(slopes, function(s) {
    from <- unique(terms$level[terms$slope == s])
    if (length(from) > 1) {
      stop_model("The random slope `", s, "` is used at more than one level. Use a different name for each.")
    }
    if (from == length(levels)) {
      stop_model("The random slope `", s, "` is at the highest level, ", levels[from],
                 ", so it has nothing to vary across.")
    }
    low <- used$name == s & used$level <= from
    if (any(low)) {
      stop_model("The random slope `", s, "` is used at the ", levels[from],
                 " level, so its own equation belongs at a higher level, such as ", levels[from + 1], ".")
    }
    if (!any(used$name == s)) {
      stop_model("The random slope `", s, "` has no equation at a higher level. Add one, such as `",
                 s, " ~ 0.5*1` at the ", levels[from + 1], " level.")
    }
    from + 1L
  }, 1L, USE.NAMES = FALSE)
  if (length(slopes)) {
    variables <- rbind(variables, data.frame(name = slopes, level = slope_level, type = "slope"))
  }
  # Sizes that are used as predictors
  for (s in intersect(sizes, used$name)) {
    variables <- rbind(variables, data.frame(name = s, level = match(s, sizes) + 1L, type = "size"))
  }
  variables
}

# Sizes are predictors only, at the level of the clusters that have the size
check_sizes <- function(terms, used, sizes, levels) {
  own <- intersect(sizes, c(terms$lhs, unlist(terms$vars[terms$type == "cov"])))
  if (length(own)) {
    stop_model("`", own[1], "` is a cluster size, which can be a predictor but cannot have its own equation or variance.")
  }
  for (s in intersect(sizes, used$name)) {
    at <- match(s, sizes) + 1L
    wrong <- setdiff(used$level[used$name == s], at)
    if (length(wrong)) {
      stop_model("`", s, "` belongs to the ", levels[at], " level, so it cannot be used at the ",
                 levels[wrong[1]], " level.")
    }
  }
}

# Residual covariances ----

# Everything with a value at level `l` has a row and column. Names are sorted
# so that the order of the equations does not matter (MOD-6).
residual_cov <- function(l, terms, variables, levels, discrete = character()) {
  here <- variables[variables$level <= l & variables$type != "size", ]
  here <- here[order(here$name, method = "radix"), ]
  v <- here$name
  # Random intercepts and slopes vary only if the model says so (MOD-4)
  # Binary, ordinal, and count variables have no residual at their own level
  no_residual <- v[here$level == l & v %in% discrete]
  default <- as.numeric(here$level == l & here$type == "variable" & !v %in% discrete)
  s <- diag(default, length(v))
  dimnames(s) <- list(v, v)

  given <- terms[terms$type == "cov" & terms$level == l, ]
  given$rhs <- vapply(given$vars, `[`, "", 1)
  same <- given$lhs == given$rhs
  own <- given[same, ]
  wrong <- given[(given$lhs %in% no_residual | given$rhs %in% no_residual) & (given$value != 0 | given$cor), ]
  if (nrow(wrong)) {
    stop_model("`", intersect(c(wrong$lhs[1], wrong$rhs[1]), no_residual)[1], "` is a binary, ordinal, or count variable, ",
               "so it has no residual at the ", levels[l], " level. Remove `", wrong$lhs[1], " ~~ ", wrong$rhs[1], "` there.")
  }
  if (any(own$cor)) {
    stop_model("cor() needs two different variables: `", own$lhs[own$cor][1], " ~~ ", own$lhs[own$cor][1], "`.")
  }
  if (any(own$value < 0)) {
    stop_model("The variance of `", own$lhs[own$value < 0][1], "` at the ", levels[l], " level is negative.")
  }
  s[cbind(own$lhs, own$lhs)] <- own$value

  is_cor <- array(FALSE, dim(s), dimnames(s))
  pairs <- given[!same, ]
  for (i in seq_len(nrow(pairs))) {
    a <- pairs$lhs[i]
    b <- pairs$rhs[i]
    sds <- sqrt(s[a, a] * s[b, b])
    if (sds == 0 && pairs$value[i] != 0) {
      none <- c(a, b)[c(s[a, a], s[b, b]) == 0][1]
      stop_model("`", a, " ~~ ", b, "` at the ", levels[l], " level needs `", none,
                 "` to vary there. Add its variance: `", none, " ~~ 1*", none, "`.")
    }
    is_cor[a, b] <- is_cor[b, a] <- pairs$cor[i]
    s[a, b] <- s[b, a] <- pairs$value[i] * if (pairs$cor[i]) sds else 1
    if (abs(s[a, b]) > sds * (1 + 1e-8)) {
      stop_model("The covariance `", a, " ~~ ", b, "` at the ", levels[l],
                 " level implies a correlation of ", format(s[a, b] / sds, digits = 3), ".")
    }
  }
  check_possible(s, levels[l])
  unset <- !v %in% c(own$lhs, no_residual)
  attr(s, "assumed") <- data.frame(level = rep(levels[l], sum(unset)), name = v[unset], value = default[unset])
  attr(s, "is_cor") <- is_cor
  s
}

check_possible <- function(s, level) {
  scale <- sqrt(ifelse(diag(s) > 0, diag(s), 1))
  if (length(s) && min(eigen(s / outer(scale, scale), TRUE, TRUE)$values) < -1e-8) {
    stop_model("The correlations at the ", level, " level are not possible together ",
               "(the matrix is not positive semidefinite).")
  }
}

# Feedback loops and cluster means ----

# Follows each quantity to what it is computed from, as the simulation will.
# A quantity is the value of a variable or slope at a level, or the true mean
# at a level of a variable that belongs to a lower level.
check_loops <- function(terms, variables, levels, discrete = character(), supplied = character(), ar_sets = NULL) {
  top <- length(levels)
  home <- stats::setNames(variables$level, variables$name)
  is_size <- stats::setNames(variables$type == "size", variables$name)
  paths <- terms[terms$type == "path", ]
  done <- character()

  visit <- function(name, l, kind, trail) {
    if (l > top || is_size[[name]]) return(invisible())
    if (kind == "mean" && name %in% discrete) stop_discrete_mean(name, levels[l])
    if (kind == "mean" && name %in% supplied) stop_supplied_mean(name, levels[l])
    key <- paste(kind, l, name)
    if (key %in% names(trail)) {
      loop <- c(trail[match(key, names(trail)):length(trail)], name)
      loop <- loop[c(TRUE, loop[-1] != loop[-length(loop)])]
      stop_model("The model has a feedback loop, so no variable can be simulated first: ",
                 paste(rev(loop), collapse = " -> "), ".")
    }
    if (key %in% done) return(invisible())
    trail[[key]] <- name
    if (kind == "value") {
      visit(name, l + 1L, "value", trail)
      for (x in ar_time_of(name, ar_sets[l][[1]])) visit(x, l, "value", trail)
      for (i in which(paths$lhs == name & paths$level == l)) {
        if (nzchar(paths$slope[i])) visit(paths$slope[i], l + 1L, "value", trail)
        for (x in unique(paths$vars[[i]])) {
          visit(x, l, if (home[[x]] < l) "mean" else "value", trail)
        }
      }
    } else {
      visit(name, l, "value", trail)
      for (i in which(paths$lhs == name & paths$level < l)) {
        x <- paths$vars[[i]]
        slope <- paths$slope[i]
        if (length(x) > 1 || any(is_size[x]) || (nzchar(slope) && home[[slope]] < l)) {
          stop_mean(name, levels[l], list(vars = x, slope = slope), is_size)
        }
        if (nzchar(slope)) visit(slope, l, "value", trail)
        for (v in x) visit(v, l, "mean", trail)
      }
    }
    done <<- c(done, key)
    invisible()
  }
  for (i in seq_len(nrow(variables))) {
    visit(variables$name[i], variables$level[i], "value", character())
  }
}

# Nothing is known about the mean of supplied values but the values themselves
stop_supplied_mean <- function(name, level) {
  stop_model("The model needs the true ", level, " mean of `", name, "`, which is not known because its values are supplied.")
}

stop_discrete_mean <- function(name, level) {
  stop_model("The model needs the true ", level, " mean of `", name, "`, which is not supported yet for binary, ordinal, and count variables.")
}

stop_mean <- function(name, level, term, is_size) {
  x <- term$vars
  stop_model(
    "The model needs the true ", level, " mean of `", name, "`, which is a predictor there. ",
    "That is not supported yet when `", name, "` depends on ",
    if (length(x) > 1) paste0("the product `", paste(x, collapse = ":"), "`")
    else if (is_size[[x]]) paste0("the cluster size `", x, "`")
    else paste0("the random slope `", term$slope, "`, which varies below that level"), "."
  )
}

# Printing ----

#' @export
print.ml_model <- function(x, ...) {
  cat("<ml_model> ", length(x$levels), if (length(x$levels) == 1) " level: " else " levels: ",
      paste(x$levels, collapse = " < "), if (x$standardized) " (standardized)", "\n", sep = "")
  if (length(x$supplied)) cat("Supplied values: ", paste(x$supplied, collapse = ", "), "\n", sep = "")
  for (l in x$levels) {
    cat("\n", l, "\n", sep = "")
    here <- x$variables[x$variables$level == l, ]
    for (type in c("variable", "slope", "size")) {
      label <- c(variable = "Variables", slope = "Random slopes", size = "Cluster sizes")[[type]]
      if (any(here$type == type)) {
        cat("  ", label, ": ", paste(here$name[here$type == type], collapse = ", "), "\n", sep = "")
      }
    }
    eq <- x$terms[x$terms$level == l, ]
    for (y in unique(eq$outcome)) {
      cat("  ", format_equation(eq[eq$outcome == y, ], family_label(y, x)), "\n", sep = "")
    }
    for (y in intersect(here$name, x$thresholds$name)) {
      cat("  Thresholds of ", y, " (", x$family$link[x$family$name == y], "): ",
          paste(format_number(thresholds_of(x, y)), collapse = ", "), "\n", sep = "")
    }
    s <- x$cov[[l]]
    vary <- diag(s) > 0
    if (any(vary)) {
      cat("  Residual SD: ", paste(rownames(s)[vary], "=", format_number(sqrt(diag(s)[vary])), collapse = ", "),
          "\n", sep = "")
    }
    a <- x$ar[x$ar$level == l, ]
    if (NROW(a)) {
      by <- ifelse(nzchar(a$time), paste0(" (by ", a$time, ")"), "")
      cat("  Residual autocorrelations: ", paste0(a$name, " = ", format_number(a$value), by, collapse = ", "), "\n", sep = "")
    }
    r <- which(upper.tri(s) & s != 0, arr.ind = TRUE)
    if (nrow(r)) {
      cors <- s[r] / sqrt(diag(s)[r[, 1]] * diag(s)[r[, 2]])
      cat("  Residual correlations: ",
          paste0(rownames(s)[r[, 1]], " with ", rownames(s)[r[, 2]], " = ", format_number(cors), collapse = ", "),
          "\n", sep = "")
    }
  }
  invisible(x)
}

format_equation <- function(eq, outcome) {
  terms <- vapply(seq_len(nrow(eq)), function(i) {
    b <- if (nzchar(eq$slope[i])) eq$slope[i] else format_number(abs(eq$value[i]))
    x <- eq$vars[[i]]
    powers <- vapply(unique(x), \(v) sum(x == v), 1L)
    x <- if (length(x)) paste0(names(powers), ifelse(powers > 1, paste0("^", powers), ""))
    paste(c(b, x), collapse = "*")
  }, "")
  negative <- !is.na(eq$value) & eq$value < 0
  sign <- ifelse(negative, " - ", " + ")
  sign[1] <- if (negative[1]) "-" else ""
  paste0(outcome, " = ", paste0(sign, terms, collapse = ""))
}

format_number <- function(x) vapply(x, format, "", digits = 3)
