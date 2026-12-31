# Mixed-model form of one outcome ----

#' Get the lme4 formula of an outcome
#'
#' Writes the mixed model of one outcome of a multilevel path model as a
#' formula for `lme4::lmer()`. A path model has several outcomes, each with its
#' own formula.
#'
#' @details
#' The equations of random slopes are substituted into the equation of the
#' outcome, so an effect on a slope becomes a cross-level interaction. The
#' formula also has the lower-order terms of interactions and powers (e.g., `X`
#' and `Z` for `X:Z`), even if their effects are 0 in the model.
#'
#' **Cluster means.** If the model has an effect of the true cluster mean of a
#' lower-level variable, the formula uses the mean of the units in the data
#' instead, as in `ave(X, class)`, with a message. With small clusters, the
#' estimates of such effects are biased, because the observed mean is not the
#' true mean. The formula assumes that data were simulated with
#' `center = FALSE`.
#'
#' **Binary and count outcomes** use the same formula in `lme4::glmer()`, with
#' the family that the model has, such as `family = binomial`.
#'
#' **Ordinal outcomes** use the formula in `ordinal::clmm()`, which needs a
#' factor, so the formula has `factor()` around the outcome. If the model does not
#' have the logit link, use the `link` argument. If the formula has no random
#' effects, use `ordinal::clm()`.
#'
#' **Outcomes above the lowest level** need data with one row for each unit of
#' their level, such as `d[!duplicated(d$class), ]` for a class-level outcome.
#' If the formula has no random effects, use `lm()`.
#'
#' @param m model syntax or an [ml_model()]
#' @param outcome name of the outcome variable
#'
#' @returns A formula
#' @seealso [get_parameters()] for the population values of its terms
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
#' get_formula(m, "Reading")
get_formula <- function(m, outcome) {
  m <- ml_model(m)
  x <- mixed_model(m, outcome)
  if ("autocorrelation" %in% x$parameters$type) {
    message("The formula leaves out the autocorrelations of residuals, which lme4 cannot estimate. For those at the lowest level, ",
            "see the `correlation` argument of nlme::lme().")
  }
  x$formula
}

#' Get the population values of a model
#'
#' Gets the values in a multilevel path model as a tibble: either those of
#' every equation, as they were written, or those of the mixed model of one
#' outcome, to compare with estimates from `lme4::lmer()`.
#'
#' @inheritParams get_formula
#' @param outcome `NULL` (the default) for the values of every equation, or
#'   the name of an outcome for the values of its mixed model
#'
#' @returns A tibble. If `outcome` is `NULL`, it has one row for each value,
#'   with the columns
#' * `level`: name of the level
#' * `outcome`: the variable or random slope that the equation is about
#' * `type`: `"threshold"`, `"mean"` (or intercept), `"effect"`, `"variance"`,
#'   `"covariance"`, or `"autocorrelation"`. Variances and covariances are of residuals if the outcome
#'   has predictors.
#' * `term`: the threshold (e.g., `"t1"`), the predictor, the other variable of a covariance, or the time
#'   variable of an autocorrelation
#' * `value`
#'
#' If `outcome` is a variable, it has one row for each parameter of the model
#' in [get_formula()], named as lme4 names them, with the columns
#' * `type`: `"threshold"` (named as `ordinal::clmm()` does, e.g., `"1|2"`), `"fixed"`, `"variance"`, `"covariance"`, or `"autocorrelation"`
#' * `group`: level of a random effect, or `"Residual"`. Binary, ordinal, and count
#'   outcomes have no residual variance.
#' * `term`: the term, and `term2` for the second term of a covariance or the
#'   time variable of an autocorrelation
#' * `value`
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
#' get_parameters(m)
#' get_parameters(m, "Reading")
get_parameters <- function(m, outcome = NULL) {
  m <- ml_model(m)
  if (!is.null(outcome)) return(mixed_model(m, outcome)$parameters)
  out <- lapply(m$levels, function(l) {
    eq <- m$terms[m$terms$level == l & !nzchar(m$terms$slope), ]
    s <- m$cov[[l]]
    pairs <- which(upper.tri(s) & s != 0, arr.ind = TRUE)
    # Zero variances of random effects are left out unless they were specified
    v <- rownames(s)
    # Binary, ordinal, and count variables have none at their own level
    at_home <- v %in% m$variables$name[m$variables$level == l]
    keep <- diag(s) > 0 | !(v %in% m$assumed$name[m$assumed$level == l] | (at_home & v %in% m$family$name))
    keep <- keep & !v %in% m$supplied
    cuts <- m$thresholds[m$thresholds$level == l, ]
    rbind(
      data.frame(
        level = cuts$level, outcome = cuts$name, type = rep("threshold", nrow(cuts)),
        term = sprintf("t%d", cuts$number), value = cuts$value
      ),
      data.frame(
        level = rep(l, nrow(eq)),
        outcome = eq$outcome,
        type = ifelse(lengths(eq$vars) == 0, "mean", "effect"),
        term = vapply(eq$vars, \(x) if (length(x)) paste(x, collapse = ":") else NA_character_, ""),
        value = eq$value
      ),
      data.frame(
        level = rep(l, sum(keep)), outcome = v[keep], type = rep("variance", sum(keep)),
        term = rep(NA_character_, sum(keep)), value = unname(diag(s))[keep]
      ),
      data.frame(
        level = rep(l, nrow(pairs)), outcome = v[pairs[, 1]], type = rep("covariance", nrow(pairs)),
        term = v[pairs[, 2]], value = s[pairs]
      ),
      autocorrelation_rows(m$ar[m$ar$level == l, ])
    )
  })
  tibble::as_tibble(do.call(rbind, out))
}

autocorrelation_rows <- function(ar) {
  data.frame(
    level = as.character(ar$level), outcome = as.character(ar$name), type = rep("autocorrelation", NROW(ar)),
    term = ifelse(nzchar(ar$time), ar$time, NA_character_), value = as.numeric(ar$value)
  )
}

# The formula of an outcome and the population values of its terms
mixed_model <- function(m, outcome) {
  home <- home_levels(m)
  check_outcome(m, outcome)
  l0 <- home[[outcome]]
  parts <- expand_outcome(m, outcome)
  factors <- lapply(c(parts$fixed, parts$random), \(x) term_factors(x$vars, m, home))
  if (any(grepl("^ave\\(", unlist(lapply(factors, names))))) {
    if (l0 > 1) {
      stop_model("`", outcome, "` is affected by the true mean of a lower-level variable, which data with ",
                 "one row for each ", m$levels[l0], " do not have, so it has no formula.")
    }
    message("The formula uses observed cluster means, ave(), in place of the true cluster means in the model.")
  }

  # Each term is a named vector of powers, such as c(X = 2, Z = 1) for X^2:Z
  fixed <- factors[seq_along(parts$fixed)]
  random <- factors[length(parts$fixed) + seq_along(parts$random)]
  values <- vapply(parts$fixed, `[[`, 1, "value")
  terms <- unique(unlist(lapply(factors, lower_order), recursive = FALSE))
  terms <- terms[order(lengths(terms))]
  terms <- terms[lengths(terms) > 0]
  codes <- vapply(terms, factor_code, "")

  groups <- vapply(parts$random, `[[`, 1L, "level")
  is_group <- groups > l0
  random_codes <- vapply(random, factor_code, "")
  bars <- vapply(sort(unique(groups[is_group])), function(l) {
    x <- unique(random_codes[is_group & groups == l])
    x <- c(if ("1" %in% x) "1" else "0", setdiff(x, "1"))
    paste0("(", paste(x, collapse = " + "), " | ", m$levels[l], ")")
  }, "")
  rhs <- if (length(codes)) codes else "1"
  is_ordinal <- outcome %in% m$thresholds$name
  formula <- stats::as.formula(paste(if (is_ordinal) paste0("factor(", outcome, ")") else outcome, "~", paste(c(rhs, bars), collapse = " + ")), env = globalenv())

  # Names as in the output of lmer(), which can reorder X:Z as Z:X
  labels <- if (length(codes)) attr(stats::terms(stats::reformulate(codes)), "term.labels")
  same_term <- \(x) paste(sort(split_code(x)), collapse = ":")
  canonical <- vapply(labels, same_term, "")
  fixed_codes <- vapply(fixed, \(x) same_term(factor_code(x)), "")
  sum_of <- \(x) sum(values[fixed_codes == x])
  as_label <- \(x) if (x == "1") "(Intercept)" else labels[match(same_term(x), canonical)]
  parameters <- data.frame(
    type = "fixed", group = NA_character_, term = c("(Intercept)", labels), term2 = NA_character_,
    value = c(sum_of("1"), vapply(canonical, sum_of, 1))
  )

  # Thresholds take the place of the intercept
  if (is_ordinal) {
    cuts <- thresholds_of(m, outcome)
    parameters <- rbind(
      data.frame(type = "threshold", group = NA_character_, term = threshold_names(length(cuts)), term2 = NA_character_, value = cuts),
      parameters[-1, ]
    )
  }

  # Covariances of the coefficients that vary at each level
  for (l in sort(unique(groups[is_group]))) {
    here <- which(is_group & groups == l)
    codes_here <- unique(random_codes[here])
    codes_here <- c(intersect("1", codes_here), setdiff(codes_here, "1"))
    quantity <- vapply(parts$random[here], `[[`, "", "name")
    load <- outer(codes_here, random_codes[here], `==`) * 1
    g <- load %*% m$cov[[l]][quantity, quantity, drop = FALSE] %*% t(load)
    names <- vapply(codes_here, as_label, "")
    parameters <- rbind(parameters, data.frame(
      type = "variance", group = m$levels[l], term = names, term2 = NA_character_, value = diag(g)
    ))
    pairs <- which(upper.tri(g), arr.ind = TRUE)
    if (nrow(pairs)) {
      parameters <- rbind(parameters, data.frame(
        type = "covariance", group = m$levels[l], term = names[pairs[, 1]], term2 = names[pairs[, 2]], value = g[pairs]
      ))
    }
  }
  if (!outcome %in% m$family$name) {
    parameters <- rbind(parameters, data.frame(
      type = "variance", group = "Residual", term = NA_character_, term2 = NA_character_,
      value = m$cov[[l0]][outcome, outcome]
    ))
  }
  # With the time variable, if there is one, as the second term
  add_ar <- function(name, l, group, term) {
    ar <- m$ar[m$ar$name == name & m$ar$level == m$levels[l], ]
    if (!NROW(ar)) return(invisible())
    parameters <<- rbind(parameters, data.frame(
      type = "autocorrelation", group = group, term = term,
      term2 = if (nzchar(ar$time)) ar$time else NA_character_, value = ar$value
    ))
  }
  for (i in which(is_group)) add_ar(parts$random[[i]]$name, groups[i], m$levels[groups[i]], as_label(random_codes[i]))
  add_ar(outcome, l0, "Residual", NA_character_)
  list(formula = formula, parameters = tibble::as_tibble(parameters))
}

home_levels <- function(m) stats::setNames(match(m$variables$level, m$levels), m$variables$name)

check_outcome <- function(m, outcome) {
  variables <- m$variables$name[m$variables$type == "variable"]
  if (!is.character(outcome) || length(outcome) != 1 || !outcome %in% variables) {
    stop_model("`outcome` must be the name of one variable in the model: ", paste(variables, collapse = ", "), ".")
  }
}

# Substitutes the equations of random slopes into those of an outcome. Returns
# lists of `fixed` terms (value, vars) and `random` terms (name, level, vars).
# In `vars`, names are variables, and values the level of the equation.
expand_outcome <- function(m, outcome) {
  home <- home_levels(m)
  fixed <- random <- list()
  add <- function(q, multiplier) {
    for (l in home[[q]]:length(m$levels)) {
      rows <- which(m$terms$level == m$levels[l] & m$terms$outcome == q)
      for (i in rows) {
        x <- m$terms$vars[[i]]
        vars <- c(multiplier, stats::setNames(rep(l, length(x)), x))
        if (nzchar(m$terms$slope[i])) {
          add(m$terms$slope[i], vars)
        } else {
          fixed[[length(fixed) + 1L]] <<- list(value = m$terms$value[i], vars = vars)
        }
      }
      if (m$cov[[l]][q, q] > 0) {
        random[[length(random) + 1L]] <<- list(name = q, level = l, vars = multiplier)
      }
    }
  }
  add(outcome, stats::setNames(integer(), character()))
  list(fixed = fixed, random = random)
}

# Terms of a formula ----

# Powers of the factors of a term, named by R code. A lower-level variable in
# a higher-level equation is a cluster mean.
term_factors <- function(vars, m, home) {
  if (!length(vars)) return(stats::setNames(integer(), character()))
  is_mean <- is_cluster_mean(vars, home)
  code <- ifelse(is_mean, paste0("ave(", names(vars), ", ", m$levels[vars], ")"), names(vars))
  vapply(split(code, factor(code, unique(code))), length, 1L)
}

is_cluster_mean <- function(vars, home) home[names(vars)] < vars

factor_code <- function(x) {
  if (!length(x)) return("1")
  paste(ifelse(x > 1, paste0("I(", names(x), "^", x, ")"), names(x)), collapse = ":")
}

split_code <- function(x) strsplit(x, ":", fixed = TRUE)[[1]]

# A term and every term below it: X^2:Z needs X, Z, X^2, and X:Z
lower_order <- function(x) {
  if (!length(x)) return(list(x))
  powers <- as.matrix(expand.grid(lapply(x, \(p) 0:p)))
  # Lower powers first
  powers <- powers[order(rowSums(powers)), , drop = FALSE]
  lapply(seq_len(nrow(powers)), \(i) powers[i, powers[i, ] > 0])
}
