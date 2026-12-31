# Equations in LaTeX ----

#' Get the equations of a model in LaTeX
#'
#' Writes a multilevel path model as LaTeX equations, either level by level or
#' with one combined equation for each variable.
#'
#' @details
#' Units of the lowest level have the subscript *i*, and those of higher levels
#' *j*, *k*, and so on. Random intercepts are *b*, random effects are *u*, and
#' residuals are *e*, each with the name of its variable in the subscript, before
#' the letters of the units. The true
#' cluster mean of a variable is \eqn{\mu}. A variable
#' with no predictors or random effects has only its distribution. For a binary
#' variable, \eqn{\pi} is the probability of 1, and for a count, \eqn{\lambda} is
#' its mean. An ordinal variable has thresholds, \eqn{\tau}, and its equation
#' gives \eqn{\eta}, which is subtracted from them.
#'
#' **Numbered coefficients.** With `numbered = TRUE`, the random intercepts and
#' slopes of the outcome are \eqn{\beta_{0j}}, \eqn{\beta_{1j}}, and so on, as in
#' many textbooks, and their random effects are \eqn{u_{0j}}, \eqn{u_{1j}}, and so
#' on. Slopes are numbered in the order of the outcome's equation. Fixed effects
#' are shown as their values, so they have no numbers. With three levels, there
#' are two numbers: \eqn{\beta_{10k}} is the intercept of the equation of
#' \eqn{\beta_{1jk}}, and \eqn{\beta_{11k}} is its first random slope.
#'
#' This is possible only if one variable has predictors, because the numbers do
#' not say which outcome they belong to. If no variable has predictors, one
#' variable must have a random intercept. Predictors with random intercepts of
#' their own keep their names in the subscript.
#'
#' In a Quarto or R Markdown document, the equations are shown as math when the
#' value is printed. To use them elsewhere, `as.character()` gives the LaTeX as
#' plain text, without `$$`.
#'
#' @inheritParams get_formula
#' @param combined substitute the equations of random intercepts and slopes, so
#'   that each variable has one equation? Default is `FALSE`.
#' @param numbered number the coefficients of the outcome instead of naming
#'   them? Default is `FALSE`. The model must have only one outcome (see
#'   Details).
#'
#' @returns A string of class `ml_equations`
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
#' get_equations(m)
#' get_equations(m, combined = TRUE)
#' get_equations(m, numbered = TRUE)
get_equations <- function(m, combined = FALSE, numbered = FALSE) {
  m <- ml_model(m)
  if (!is_switch(combined)) stop_model("`combined` must be TRUE or FALSE.")
  if (!is_switch(numbered)) stop_model("`numbered` must be TRUE or FALSE.")
  notation <- make_notation(m, numbered)
  lines <- if (combined) combined_equations(m, notation) else level_equations(m, notation)
  structure(
    paste0("\\begin{aligned}\n", paste0(lines, collapse = " \\\\\n"), "\n\\end{aligned}"),
    class = "ml_equations"
  )
}

#' @export
print.ml_equations <- function(x, ...) {
  cat(x, "\n", sep = "")
  invisible(x)
}

#' @export
as.character.ml_equations <- function(x, ...) as.vector(unclass(x))

#' @exportS3Method knitr::knit_print
knit_print.ml_equations <- function(x, ...) {
  knitr::asis_output(paste0("\n$$\n", x, "\n$$\n"))
}

level_equations <- function(m, notation) {
  out <- character()
  for (l in seq_along(m$levels)) {
    here <- Filter(\(q) !notation$own(q) && !q %in% m$supplied, notation$here[[l]])
    out <- c(
      out,
      paste0("&\\textbf{Level ", l, ": ", latex_text(m$levels[l]), "}"),
      vapply(here, function(q) {
        terms <- lapply(which(m$terms$level == m$levels[l] & m$terms$outcome == q), function(i) {
          x <- m$terms$vars[[i]]
          slope <- m$terms$slope[i]
          latex_term(
            if (nzchar(slope)) notation$value(slope, notation$base[[slope]]) else m$terms$value[i],
            vapply(x, notation$predictor, "", l = l)
          )
        })
        above <- notation$above(q, l)
        terms <- c(
          if (length(above)) list(notation$value(q, above[1])),
          terms,
          if (m$cov[[l]][q, q] > 0) list(notation$residual(q, l))
        )
        paste0(notation$left(q, l), " &= ", latex_sum(terms))
      }, ""),
      latex_residuals(m, notation, l)
    )
  }
  unname(out)
}

combined_equations <- function(m, notation) {
  variables <- m$variables$name[m$variables$type == "variable"]
  variables <- Filter(\(v) !notation$own(v) && !v %in% m$supplied, variables)
  equations <- vapply(variables, function(v) {
    parts <- expand_outcome(m, v)
    # Intercept first, then main effects, then products. The residual goes last.
    size <- \(x) lengths(lapply(x, `[[`, "vars"))
    level <- vapply(parts$random, `[[`, 1L, "level")
    parts$fixed <- parts$fixed[order(size(parts$fixed))]
    parts$random <- parts$random[order(level == notation$base[[v]], size(parts$random), -level)]
    predictors <- \(vars) vapply(seq_along(vars), \(i) notation$predictor(names(vars)[i], vars[[i]]), "")
    fixed <- lapply(parts$fixed, \(x) latex_term(x$value, predictors(x$vars)))
    random <- lapply(parts$random, \(x) latex_term(notation$residual(x$name, x$level), predictors(x$vars)))
    # Long equations have the random effects and residual on a second line
    is_long <- length(fixed) > 0 && length(random) > 0 && length(c(fixed, random)) > 5
    paste0(
      notation$left(v, notation$base[[v]]), " &= ",
      if (is_long) paste0(latex_sum(fixed), " \\\\\n&\\quad {} + ", latex_sum(random)) else latex_sum(c(fixed, random))
    )
  }, "")
  c(unname(equations), unlist(lapply(rev(seq_along(m$levels)), \(l) latex_residuals(m, notation, l))))
}

# Notation ----

make_notation <- function(m, numbered = FALSE) {
  top <- length(m$levels)
  home <- home_levels(m)
  quantities <- m$variables[m$variables$type != "size", ]
  # A quantity has an equation at a level where it has terms or varies
  has <- function(q, l) {
    any(m$terms$level == m$levels[l] & m$terms$outcome == q) || m$cov[[l]][q, q] > 0
  }
  above <- function(q, l) Filter(\(k) has(q, k), seq_len(top)[seq_len(top) > l])
  is_slope <- quantities$type == "slope"
  base <- home[quantities$name]
  # A slope that varies only higher up has its first equation there
  for (s in quantities$name[is_slope]) {
    if (!has(s, base[[s]])) base[[s]] <- c(above(s, base[[s]]), base[[s]])[1]
  }
  index <- function(l) {
    letters <- c("i", "j", "k", "l", "m", "n", "o", "p", "q")
    if (top > length(letters)) stop_model("Equations can have at most ", length(letters), " levels.")
    paste(letters[l:top], collapse = "")
  }
  text <- \(q) paste0("\\text{", latex_text(q), "}")
  # A name in the subscript says whose symbol it is. A superscript would look
  # like a power.
  sub <- \(symbol, q, l) paste0(symbol, "_{", text(q), ",", index(l), "}")
  # A variable with nothing but a residual is its own residual
  own <- function(q) {
    !q %in% quantities$name[is_slope] && !any(m$terms$outcome == q) && !length(above(q, home[[q]])) &&
      m$cov[[home[[q]]]][q, q] > 0
  }
  digits <- if (numbered) coefficient_digits(m, setdiff(quantities$name[!is_slope & !vapply(quantities$name, own, NA)], m$supplied))
  # Symbols of the numbered outcome and its slopes, which have no digits at the
  # level where the outcome belongs
  number <- \(symbol, q, l) paste0(symbol, "_{", digits(q, l), index(l), "}")
  is_numbered <- \(q) numbered && !is.null(digits(q, base[[q]]))
  value <- function(q, l) {
    if (is_numbered(q) && nzchar(digits(q, l))) return(number("\\beta", q, l))
    if (l == base[[q]]) paste0(text(q), "_{", index(l), "}") else sub("b", q, l)
  }
  # The left side of an equation. That of a binary or count variable is about
  # its expected value, and follows its distribution.
  left <- function(q, l) {
    f <- m$family[m$family$name == q, ]
    if (!nrow(f) || l > base[[q]]) return(value(q, l))
    symbol <- if (is_numbered(q)) number else sub
    if (f$family == "ordinal") {
      # Category c or lower, for each threshold
      tau <- if (is_numbered(q)) \(x) paste0("\\tau", if (nzchar(x)) paste0("_{", x, "}")) else \(x) paste0("\\tau_{", text(q), if (nzchar(x)) ",", x, "}")
      below <- paste0("P(", value(q, l), " \\le c)")
      return(paste0(
        if (f$link == "probit") paste0("\\Phi^{-1}(", below, ")") else paste0("\\text{", f$link, "}(", below, ")"),
        " &= ", tau("c"), " - ", symbol("\\eta", q, l), " \\\\\n",
        tau(""), " &= (", paste(latex_number(thresholds_of(m, q)), collapse = ", "), ") \\\\\n",
        symbol("\\eta", q, l)
      ))
    }
    is_binary <- f$family == "binomial"
    mean <- symbol(if (is_binary) "\\pi" else "\\lambda", q, l)
    linked <- switch(
      f$link,
      identity = mean,
      log = paste0("\\log(", mean, ")"),
      sqrt = paste0("\\sqrt{", mean, "}"),
      probit = paste0("\\Phi^{-1}(", mean, ")"),
      cloglog = paste0("\\log(-\\log(1 - ", mean, "))"),
      paste0("\\text{", f$link, "}(", mean, ")")
    )
    paste0(value(q, l), " &\\sim \\text{", if (is_binary) "Bernoulli" else "Poisson", "}(", mean, ") \\\\\n", linked)
  }
  list(
    index = index,
    base = base,
    left = left,
    above = above,
    own = own,
    value = value,
    predictor = function(x, l) {
      if (m$variables$type[m$variables$name == x] == "size") return(paste0(text(x), "_{", index(l), "}"))
      if (home[[x]] < l) sub("\\mu", x, l) else value(x, l)
    },
    residual = function(q, l) {
      if (own(q)) return(value(q, l))
      (if (is_numbered(q)) number else sub)(if (l == home[[q]] && !q %in% quantities$name[is_slope]) "e" else "u", q, l)
    },
    here = lapply(seq_len(top), function(l) {
      q <- quantities$name
      q[vapply(q, \(x) if (l == base[[x]]) TRUE else l > base[[x]] && has(x, l), NA)]
    })
  )
}

# A function that gives the numbers of a coefficient at a level, such as "0" for
# the random intercept of the outcome, or NULL for other quantities. Each level
# above that of the outcome adds a number: 0 for the intercept of an equation,
# and 1, 2, ... for its random slopes.
coefficient_digits <- function(m, composite) {
  home <- home_levels(m)
  has_predictors <- unique(m$terms$outcome[lengths(m$terms$vars) > 0])
  outcome <- intersect(m$variables$name[m$variables$type == "variable"], has_predictors)
  if (!length(outcome)) outcome <- composite
  if (length(outcome) != 1) {
    stop_model(
      "`numbered = TRUE` needs a model with one outcome, but ",
      if (length(outcome)) paste0("this one has ", length(outcome), ": ", paste(outcome, collapse = ", ")) else "this one has none",
      "."
    )
  }
  # Digits of each quantity at the lowest level where it can have an equation
  first <- stats::setNames(list(""), outcome)
  digits <- function(q, l) if (!is.null(first[[q]])) paste0(first[[q]], strrep("0", l - home[[q]]))
  todo <- outcome
  while (length(todo)) {
    q <- todo[1]
    todo <- todo[-1]
    for (l in home[[q]]:length(m$levels)) {
      slopes <- unique(m$terms$slope[m$terms$outcome == q & m$terms$level == m$levels[l] & nzchar(m$terms$slope)])
      for (s in setdiff(slopes, names(first))) {
        first[[s]] <- paste0(digits(q, l), match(s, slopes))
        todo <- c(todo, s)
      }
    }
  }
  digits
}

# Distributions of the residuals at a level, together if they are correlated
latex_residuals <- function(m, notation, l) {
  s <- m$cov[[l]]
  vary <- intersect(m$variables$name, rownames(s)[diag(s) > 0])
  s <- s[vary, vary, drop = FALSE]
  out <- character()
  for (set in residual_sets(s, vary)) {
    symbols <- vapply(set, notation$residual, "", l = l)
    out <- c(out, if (length(set) == 1) {
      paste0(symbols, " &\\sim N(0, ", latex_number(s[set, set]), ")")
    } else {
      column <- \(x) paste0("\\begin{bmatrix} ", paste(x, collapse = " \\\\ "), " \\end{bmatrix}")
      rows <- apply(s[set, set], 1, \(x) paste(latex_number(x), collapse = " & "))
      paste0(column(symbols), " &\\sim N\\left(", column(rep("0", length(set))), ", ", column(rows), "\\right)")
    })
    ar <- m$ar[m$ar$level == m$levels[l] & m$ar$name %in% set, ]
    # Another unit of the same cluster has a prime on its first letter
    index <- notation$index(l)
    prime <- \(x) sub(paste0(index, "\\}$"), paste0(substr(index, 1, 1), "'", substring(index, 2), "}"), x)
    for (i in seq_len(NROW(ar))) {
      e <- symbols[[ar$name[i]]]
      time <- if (nzchar(ar$time[i])) notation$value(ar$time[i], l)
      distance <- if (is.null(time)) c(substr(index, 1, 1), paste0(substr(index, 1, 1), "'")) else c(time, prime(time))
      out <- c(out, paste0(
        "\\text{cor}(", e, ", ", prime(e), ") &= ", if (ar$value[i] < 0) paste0("(", latex_number(ar$value[i]), ")") else latex_number(ar$value[i]),
        "^{|", distance[1], " - ", distance[2], "|}"
      ))
    }
  }
  out
}

# LaTeX ----

# A number or symbol multiplied by symbols, some of which may be powers
latex_term <- function(coef, symbols) {
  if (is.numeric(coef)) {
    if (length(symbols) && abs(coef) == 1) coef <- if (coef < 0) "-" else "" else coef <- latex_number(coef)
  }
  powers <- vapply(unique(symbols), \(x) sum(symbols == x), 1L)
  symbols <- ifelse(powers > 1, paste0("(", names(powers), ")^{", powers, "}"), names(powers))
  is_symbol <- grepl("[a-z]", coef)
  paste0(coef, if (is_symbol && length(symbols)) " \\, ", paste(symbols, collapse = " \\, "))
}

latex_sum <- function(terms) {
  if (!length(terms)) return("0")
  gsub("+ -", "- ", paste(unlist(terms), collapse = " + "), fixed = TRUE)
}

latex_number <- function(x) vapply(x, format, "", digits = 7, scientific = FALSE, USE.NAMES = FALSE)

latex_text <- function(x) gsub("_", "\\_", x, fixed = TRUE)
