# Tables of population values with apa7 ----

#' Make an APA-style table of population values
#'
#' Makes a table with the apa7 package: of every value in a model, of the
#' values in the mixed model of one outcome, or of the latter beside the
#' estimates of a fitted model.
#'
#' @details
#' Variability is shown as standard deviations and correlations, as in apa7's
#' tables of mixed models, although models are written with variances.
#' [get_parameters()] has the variances and covariances.
#'
#' With only `m`, the table has a section for each level, and in it, the
#' equation of each outcome. The mean of a random slope is the *Constant* of
#' its equation. Effects that vary are marked *random*, and have their own
#' equations at a higher level. `apa7::apa_parameters(m)` gives the same table.
#'
#' With `fit`, a column of population values is added to the table from
#' `apa7::apa_parameters(fit)`, so `apa7::apa_note()` works. Terms of the fitted
#' model that are not in the population model have no population value.
#'
#' If `fit` is a list, such as the same model fit to complete and incomplete
#' data, the table has a column of estimates for each model. To add other
#' columns or measures of fit, use the arguments of `apa7::apa_parameters()` for
#' lists, such as `predictor_parameters = c("Coefficient", "SE")` or
#' `performance_parameters = "R2"`.
#'
#' The effects on a binary or count outcome are on the scale of its link, such
#' as log odds, and so are the estimates in apa7's column *B*. Its columns of
#' odds ratios (*OR*) and incidence rate ratios (*IRR*) are for the estimates
#' only. The family and link of `fit` must be those of the model, because
#' otherwise the values and the estimates would have different scales.
#'
#' For a fit from `nlme::lme()`, the autocorrelation of residuals has a population
#' value if it is about the same distances as in the model: `ar(.5)` goes with
#' `corAR1()` or `corAR1(form = ~ 1 | person)`, and `ar(.5, time)` goes with
#' `corCAR1(form = ~ time | person)`.
#'
#' Tables are formatted automatically in Quarto and R Markdown documents. Use
#' `apa7::apa_flextable()` to change how they look.
#'
#' @inheritParams get_parameters
#' @param fit a model of `outcome` fit with `lme4::lmer()`, `nlme::lme()`, or `lm()`, or with
#'   `lme4::glmer()` or `glm()` if it is a binary or count variable. If
#'   `outcome` is `NULL`, it is the outcome of `fit`. A list of models of the
#'   same outcome puts them side by side, with the names of the list as headings.
#' @param labels named character vector of labels for variables and random
#'   slopes, such as `c(Consc = "Conscientiousness")`. By default, the random slope of
#'   `Vocab` is labeled *Vocab slope*.
#' @param ... for `apa_population()`, arguments passed to
#'   `apa7::apa_parameters()` with `fit`. Otherwise not used.
#'
#' @returns A tibble of class `apa7_tbl`
#' @export
#'
#' @examplesIf requireNamespace("apa7", quietly = TRUE)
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
#' apa_population(m)
#' apa_population(m, "Reading", labels = c(Consc = "Conscientiousness"))
#'
#' @examplesIf requireNamespace("apa7", quietly = TRUE) && requireNamespace("lme4", quietly = TRUE) && requireNamespace("pbkrtest", quietly = TRUE)
#' # Beside estimates
#' d <- sim_multilevel(m, n = list(class = 50, student = 10))
#' fit <- lme4::lmer(get_formula(m, "Reading"), data = d)
#' apa_population(m, fit = fit)
#'
#' # Beside the estimates of several models
#' small <- lme4::lmer(get_formula(m, "Reading"), data = d[d$class <= 25, ])
#' apa_population(m, fit = list("50 classes" = fit, "25 classes" = small))
apa_population <- function(m, outcome = NULL, fit = NULL, labels = NULL, ...) {
  if (!requireNamespace("apa7", quietly = TRUE)) {
    stop_model("Tables need the apa7 package: `install.packages(\"apa7\")`.")
  }
  m <- ml_model(m)
  if (!is.null(labels) && (!is.character(labels) || is.null(names(labels)) || !all(nzchar(names(labels))))) {
    stop_model("`labels` must be a named character vector, such as `c(Consc = \"Conscientiousness\")`.")
  }
  # A fitted model may be a list, too, but it has a class
  if (is.list(fit) && !is.object(fit)) return(population_beside_list(m, outcome, fit, labels, ...))
  if (!is.null(fit)) return(population_beside(m, outcome, fit, labels, ...))
  if (...length()) stop_model("Arguments in `...` are used only with `fit`.")
  label <- make_labeller(m, labels)
  rows <- if (is.null(outcome)) model_rows(m, label) else outcome_rows(m, outcome, label)
  as_apa_table(rows)
}

#' @rdname apa_population
#' @exportS3Method apa7::apa_parameters
apa_parameters.ml_model <- function(fit, ..., labels = NULL) {
  apa_population(fit, labels = labels)
}

as_apa_table <- function(rows) {
  out <- tibble::tibble(Variable = rows$label, Population = align_values(rows$value))
  attr(out, "no_format_columns") <- names(out)
  class(out) <- c("apa7_tbl", class(out))
  out
}

# Rows ----

# Each row has a label, indented by em spaces, and a formatted value
table_row <- function(label, value = "", indent = 0) {
  data.frame(label = paste0(strrep("\u2003", indent), label), value = value)
}

# Every value of the model, by level and outcome
model_rows <- function(m, label) {
  out <- list()
  add <- \(...) out[[length(out) + 1L]] <<- table_row(...)
  p <- get_parameters(m)
  for (l in m$levels) {
    add(paste(label(l), "level"))
    here <- p[p$level == l, ]
    terms <- m$terms[m$terms$level == l, ]
    quantities <- m$variables$name[m$variables$name %in% c(here$outcome, terms$outcome)]
    for (q in quantities) {
      own <- terms[terms$outcome == q, ]
      variance <- here$value[here$outcome == q & here$type == "variance"]
      autocorrelation <- here$value[here$outcome == q & here$type == "autocorrelation"]
      thresholds <- here$value[here$outcome == q & here$type == "threshold"]
      # Without predictors, the SD is that of the variable or random effect
      if (!nrow(own) && !length(thresholds)) {
        add(paste0(label(q), " (*SD*)"), format_value(sqrt(variance)), 1)
        if (length(autocorrelation)) add("Autocorrelation", format_correlation(autocorrelation), 2)
        next
      }
      add(label(q), indent = 1)
      is_constant <- lengths(own$vars) == 0
      for (i in order(!is_constant)) {
        x <- own$vars[[i]]
        add(
          if (is_constant[i]) label("(Intercept)") else label(paste(x, collapse = ":")),
          if (nzchar(own$slope[i])) "random" else format_value(own$value[i]),
          2
        )
      }
      for (i in seq_along(thresholds)) add(threshold_names(i)[i], format_value(thresholds)[i], 2)
      if (length(variance)) add("Residual (*SD*)", format_value(sqrt(variance)), 2)
      if (length(autocorrelation)) add("Residual autocorrelation", format_correlation(autocorrelation), 2)
    }
    s <- m$cov[[l]]
    for (i in which(here$type == "covariance")) {
      pair <- c(here$outcome[i], here$term[i])
      add(
        paste0("*r* (", label(pair[1]), ", ", label(pair[2]), ")"),
        format_correlation(s[pair[1], pair[2]] / sqrt(prod(diag(s)[pair]))),
        1
      )
    }
  }
  do.call(rbind, out)
}

# The mixed model of an outcome, laid out as apa7 does for lmer()
outcome_rows <- function(m, outcome, label) {
  p <- mixed_scale(get_parameters(m, outcome))
  is_random <- !p$type %in% c("fixed", "threshold")
  has_random <- any(is_random & p$group != "Residual")
  out <- list()
  add <- \(...) out[[length(out) + 1L]] <<- table_row(...)
  if (has_random) add("Fixed effects")
  for (i in which(p$type == "fixed")) add(label(p$term[i]), p$text[i], has_random)
  for (i in which(p$type == "threshold")) add(p$term[i], p$text[i], has_random)
  if (has_random) add("Random effects (*SD*)")
  for (g in setdiff(unique(p$group[is_random]), "Residual")) {
    add(label(g), indent = 1)
    for (i in which(p$group %in% g)) {
      add(
        if (p$type[i] == "variance") label(p$term[i])
        else if (p$type[i] == "autocorrelation") paste0("Autocorrelation (", label(p$term[i]), ")")
        else paste0("*r* (", label(p$term[i]), ", ", label(p$term2[i]), ")"),
        p$text[i],
        2
      )
    }
  }
  for (i in which(p$group %in% "Residual")) {
    add(
      if (p$type[i] == "autocorrelation") "Residual autocorrelation" else if (has_random) "Residual" else "Residual (*SD*)",
      p$text[i],
      has_random
    )
  }
  do.call(rbind, out)
}

# Adds a column to apa7's table of a fitted model
population_beside <- function(m, outcome, fit, labels, ...) {
  is_lme <- inherits(fit, "lme") && !inherits(fit, "glmmPQL")
  is_mixed <- inherits(fit, c("lmerMod", "glmerMod"))
  if (!is_mixed && !is_lme && !identical(class(fit), "lm") && !identical(class(fit), c("glm", "lm"))) {
    stop_model("`fit` must be a model from `lme4::lmer()`, `lme4::glmer()`, `nlme::lme()`, `lm()`, or `glm()`, or a list of them.")
  }
  if (identical(list(...)$random_scale, "variance")) {
    stop_model("Population values are standard deviations, so `random_scale` cannot be \"variance\".")
  }
  if (is_mixed && !requireNamespace("lme4", quietly = TRUE)) stop_model("`fit` needs the lme4 package.")
  if (is_lme && !requireNamespace("nlme", quietly = TRUE)) stop_model("`fit` needs the nlme package.")
  fit_outcome <- all.vars(stats::formula(fit)[[2]])
  if (is.null(outcome)) outcome <- fit_outcome
  if (!identical(outcome, fit_outcome)) {
    stop_model("The outcome of `fit` is ", paste(fit_outcome, collapse = ", "), ", not ", outcome, ".")
  }
  check_outcome(m, outcome)
  check_scale(m, outcome, fit)
  p <- mixed_scale(suppressMessages(get_parameters(m, outcome)))
  # Only lme() can have an autocorrelation, which is of residuals
  is_ar <- p$type == "autocorrelation"
  p$term[is_ar] <- "autocorrelation"
  keep_ar <- is_lme && same_autocorrelation(m, outcome, fit)
  p <- p[!is_ar | (keep_ar & p$group %in% "Residual"), ]
  out <- apa7::apa_parameters(fit, labels = labels[names(labels) %in% all.vars(stats::formula(fit))], ...)
  if (!"*B*" %in% names(out)) {
    stop_model("The table of `fit` needs its column of coefficients, `*B*`.")
  }

  rows <- which(!is.na(out[["*B*"]]) & nzchar(trimws(out[["*B*"]])))

  # Population values in the order of the estimates. The two terms of a
  # correlation can be in either order.
  key <- function(group, a, b) {
    a <- same_term(a)
    b <- same_term(b)
    paste(group, pmin(a, b), pmax(a, b), sep = "\n")
  }
  same_term <- function(x) {
    vapply(strsplit(ifelse(is.na(x), "", x), ":", fixed = TRUE), \(s) paste(sort(s), collapse = ":"), "")
  }
  fixed <- if (is_mixed) names(lme4::fixef(fit)) else if (is_lme) names(nlme::fixef(fit)) else names(stats::coef(fit))
  shown <- key("fixed", fixed, NA)
  if (is_mixed) {
    v <- as.data.frame(lme4::VarCorr(fit))
    shown <- c(shown, key(v$grp, v$var1, v$var2))
  }
  if (is_lme) {
    v <- lme_rows(fit)
    # apa7 0.4.0 leaves out correlations that are not with the first term
    if (length(rows) < length(fixed) + nrow(v)) v <- v[!v$later, ]
    shown <- c(shown, key(v$group, v$term, v$term2))
  }
  term2 <- ifelse(p$type == "autocorrelation", NA, p$term2)
  values <- p$text[match(shown, key(ifelse(p$type == "fixed", "fixed", p$group), p$term, term2))]
  if (length(rows) != length(values)) {
    stop_model("The rows of the table of `fit` do not match its parameters, so population values cannot be added.")
  }
  population <- rep("", nrow(out))
  population[rows] <- ifelse(is.na(values), "", values)
  add_population(out, population)
}

# The same for a list of models, side by side. The population values are those
# beside each model alone, found by their labels and the headings above them.
population_beside_list <- function(m, outcome, fits, labels, ...) {
  if (!length(fits)) stop_model("`fit` is an empty list.")
  if (!"models" %in% names(formals(utils::getS3method("apa_parameters", "list", envir = asNamespace("apa7"))))) {
    stop_model("A list of models needs a version of apa7 after 0.4.0: `remotes::install_github(\"wjschne/apa7\")`.")
  }
  dots <- list(...)
  if (identical(dots$models, "rows")) {
    stop_model("Population values are beside models that are side by side, so `models` cannot be \"rows\".")
  }
  # These change the rows of a table of one model
  same_rows <- dots[names(dots) %in% c("effect_headings", "random", "random_scale", "column_formats")]
  alone <- lapply(fits, function(fit) {
    x <- do.call(population_beside, c(list(m, outcome, fit, labels, predictor_parameters = "Coefficient", ci_method = "wald"), same_rows))
    # Later fits must have the same outcome
    if (is.null(outcome)) outcome <<- all.vars(stats::formula(fit)[[2]])
    data.frame(path = label_paths(x[[1]]), value = trim_spaces(x$Population))
  })
  alone <- do.call(rbind, alone)

  defaults <- list(models = "columns", predictor_parameters = "Coefficient", performance_parameters = NULL)
  # Other degrees of freedom need a refit, which fails if the data were in a
  # function, as in lapply(). Tables without tests do not need them.
  if (all(dots$predictor_parameters %in% c("Coefficient", "SE"))) defaults$ci_method <- "wald"
  terms <- unique(unlist(lapply(fits, \(fit) all.vars(stats::formula(fit)))))
  out <- do.call(apa7::apa_parameters, c(
    list(fits, labels = labels[names(labels) %in% terms]),
    dots,
    defaults[!names(defaults) %in% names(dots)]
  ))
  paths <- label_paths(out[[1]])
  # Beside a mixed model, the terms of lm() and glm() fits are under the heading
  # of its fixed effects
  under <- paste("Fixed effects", alone$path, sep = "\n")
  moved <- !alone$path %in% paths & under %in% paths
  alone$path[moved] <- under[moved]
  if (!all(alone$path %in% paths)) {
    stop_model("The rows of the table do not match those of each model, so population values cannot be added.")
  }
  values <- alone$value[match(paths, alone$path)]
  add_population(out, ifelse(is.na(values), "", values))
}

# Each label with the headings above it, because labels are repeated: "Constant"
# is a fixed effect, and a random effect of each cluster
label_paths <- function(x) {
  x <- as.character(x)
  depth <- nchar(sub("^(\u2003*).*$", "\\1", x)) + 1L
  above <- character()
  vapply(seq_along(x), function(i) {
    above <<- c(above[seq_len(min(depth[i] - 1L, length(above)))], trim_spaces(x[i]))
    paste(above, collapse = "\n")
  }, "")
}

# Puts the population values after the labels of apa7's table
add_population <- function(out, population) {
  population <- align_values(population)
  kept <- attributes(out)
  out <- tibble::add_column(out, Population = population, .after = 1)
  for (a in setdiff(names(kept), names(attributes(out)))) attr(out, a) <- kept[[a]]
  attr(out, "no_format_columns") <- union(kept$no_format_columns, "Population")
  out
}

# The random effects of an lme() fit in the order of apa7's table: for each
# group, highest first, the standard deviations and then the correlations; the
# residual; and the parameters of the residuals' correlations and variances.
# `later` marks correlations that are not with the first term.
lme_rows <- function(fit) {
  row <- function(group, term = NA_character_, term2 = NA_character_, later = FALSE) {
    n <- length(group)
    data.frame(group = group, term = rep_len(term, n), term2 = rep_len(term2, n), later = rep_len(later, n))
  }
  random <- fit$modelStruct$reStruct
  rows <- lapply(rev(names(random)), function(g) {
    terms <- nlme::Names(random[[g]])
    # Correlations are fixed at 0 in these
    pairs <- if (length(terms) > 1 && !inherits(random[[g]], c("pdDiag", "pdIdent"))) utils::combn(terms, 2) else matrix("", 2, 0)
    rbind(row(rep(g, length(terms)), terms), row(rep(g, ncol(pairs)), pairs[1, ], pairs[2, ], pairs[1, ] != terms[1]))
  })
  correlation <- fit$modelStruct$corStruct
  other <- length(stats::coef(correlation)) + length(stats::coef(fit$modelStruct$varStruct))
  is_ar <- inherits(correlation, c("corAR1", "corCAR1"))
  do.call(rbind, c(
    rows,
    list(row("Residual")),
    if (is_ar) list(row("Residual", "autocorrelation")),
    list(row(rep("Residual", other - is_ar), rep("other", other - is_ar)))
  ))
}

# Is the autocorrelation in a fit about the same distances as in the model: the
# order of the rows, or the same time variable, within the same clusters?
same_autocorrelation <- function(m, outcome, fit) {
  x <- fit$modelStruct$corStruct
  home <- m$variables$level[m$variables$name == outcome]
  ar <- m$ar[m$ar$name == outcome & m$ar$level == home, ]
  if (!inherits(x, c("corAR1", "corCAR1")) || !NROW(ar)) return(FALSE)
  time <- all.vars(nlme::getCovariateFormula(x))
  groups <- nlme::getGroupsFormula(x)
  cluster <- m$levels[match(home, m$levels) + 1L]
  identical(if (length(time)) time else "", ar$time) &&
    (is.null(groups) || identical(utils::tail(all.vars(groups), 1), cluster))
}

# Coefficients can be compared only if they are about the same function of the
# expected value
check_scale <- function(m, outcome, fit) {
  theirs <- if (inherits(fit, "lme")) stats::gaussian() else stats::family(fit)
  # Quasi-likelihood changes standard errors, not the scale of coefficients
  theirs <- c(sub("^quasi", "", theirs$family), theirs$link)
  ours <- m$family[m$family$name == outcome, ]
  ours <- if (nrow(ours)) c(ours$family, ours$link) else c("gaussian", "identity")
  if (!identical(theirs, ours)) {
    describe <- \(x) paste0(x[1], " with the ", x[2], " link")
    stop_model(
      "`fit` and the model are on different scales. In the model, `", outcome, "` is ", describe(ours),
      ", but in `fit`, it is ", describe(theirs), "."
    )
  }
}

# Values and labels ----

# Standard deviations and correlations, formatted
mixed_scale <- function(p) {
  is_variance <- p$type == "variance"
  p$text <- p$value
  p$text[is_variance] <- sqrt(p$value[is_variance])
  p$text <- format_value(p$text)
  is_ar <- p$type == "autocorrelation"
  if (any(is_ar)) p$text[is_ar] <- format_correlation(p$value[is_ar])
  sd_of <- \(g, x) sqrt(p$value[p$type == "variance" & p$group %in% g & p$term %in% x])
  for (i in which(p$type == "covariance")) {
    p$text[i] <- format_correlation(p$value[i] / (sd_of(p$group[i], p$term[i]) * sd_of(p$group[i], p$term2[i])))
  }
  p
}

# apa7 formats the numbers, so that its settings are used. The column has a
# number with decimals so that whole numbers get them too.
format_value <- function(x) {
  if (!length(x)) return(character())
  text <- apa7::apa_format_columns(tibble::tibble(Coefficient = c(x, 0.5)))[[1]]
  trim_spaces(text[seq_along(x)])
}

format_correlation <- function(x) {
  trim_spaces(apa7::align_chr(c(x, 0.5), trim_leading_zeros = TRUE)[seq_along(x)])
}

# Lines up the decimals of numbers that are already formatted
align_values <- function(x) {
  is_number <- grepl("[0-9]", x)
  if (!any(is_number)) return(x)
  # The text is only padded. As numbers, correlations would get leading zeros.
  x[is_number] <- as.character(apa7::align_chr(x[is_number]))
  x
}

# apa7 aligns numbers with several kinds of spaces
trim_spaces <- function(x) gsub("^[\\s\u2000-\u200a]+|[\\s\u2000-\u200a]+$", "", as.character(x), perl = TRUE)

# A function that writes terms as apa7 does: `Vocab:Consc` as Vocab × Consc,
# and `I(X^2)` as X^2^
make_labeller <- function(m, labels) {
  unknown <- setdiff(names(labels), c(m$variables$name, m$levels))
  if (length(unknown)) {
    stop_model("`labels` has names that are not in the model: ", paste(unknown, collapse = ", "), ".")
  }
  x <- unique(c("(Intercept)", m$variables$name, m$levels))
  known <- stats::setNames(as.character(apa7::apa_format_columns(tibble::tibble(Parameter = x))[[1]]), x)
  known[names(labels)] <- labels
  # Slopes are named by their predictors, and by their outcomes if they need to be
  slopes <- m$terms[nzchar(m$terms$slope), ]
  slopes <- slopes[!slopes$slope %in% slopes$slope[duplicated(slopes$slope)], ]
  is_shared <- slopes$vars %in% slopes$vars[duplicated(slopes$vars)]
  for (i in order(match(slopes$level, m$levels))) {
    if (slopes$slope[i] %in% names(labels)) next
    x <- paste(known[slopes$vars[[i]]], collapse = " \u00d7 ")
    known[slopes$slope[i]] <- paste0(x, " slope", if (is_shared[i]) paste(" for", known[slopes$outcome[i]]))
  }
  one <- function(term) {
    if (term %in% names(known)) return(known[[term]])
    if (grepl("^I\\(", term)) {
      power <- sub("^.*\\^([0-9]+)\\)$", "\\1", term)
      return(paste0(one(sub("^I\\((.*)\\^[0-9]+\\)$", "\\1", term)), "^", power, "^"))
    }
    parts <- strsplit(sub("^ave\\((.*)\\)$", "\\1", term), ", ", fixed = TRUE)[[1]]
    paste0(one(parts[1]), " (", tolower(one(parts[2])), " mean)")
  }
  function(term) {
    parts <- split_code(term)
    powers <- table(factor(parts, unique(parts)))
    text <- vapply(names(powers), one, "")
    paste0(text, ifelse(powers > 1, paste0("^", powers, "^"), ""), collapse = " \u00d7 ")
  }
}
