# Supplied values of predictors ----

# `values` must be a list named by variables that have no equation, variance,
# or covariance in the model (MOD-10)
check_values <- function(values, m) {
  missing <- setdiff(m$supplied, names(values))
  if (length(missing) && (is.null(values) || is.list(values))) {
    stop_model("The model says that the values of `", missing[1], "` are supplied, so `values` needs an entry for it.")
  }
  if (is.null(values)) return(list())
  if (!is.list(values) || is.null(names(values)) || !all(nzchar(names(values))) || anyDuplicated(names(values))) {
    stop_model("`values` must be a list named by variable, such as `list(time = \\(k) seq_len(k) - 1)`.")
  }
  type <- m$variables$type[match(names(values), m$variables$name)]
  for (i in seq_along(values)) {
    x <- names(values)[i]
    what <- paste0("`values$", x, "`")
    if (is.na(type[i])) stop_model(what, ": `", x, "` is not a variable in the model.")
    if (type[i] == "slope") stop_model(what, ": `", x, "` is a random slope, which has an equation in the model.")
    if (type[i] == "size") stop_model(what, ": `", x, "` is a cluster size. Set sizes with `n`.")
    if (!is.function(values[[i]])) check_numbers(values[[i]], what)
    if (m$standardized && !x %in% c(m$supplied, m$family$name, m$terms$outcome)) {
      stop_model("A standardized model must know that the values of `", x, "` are supplied. ",
                 "Add it to `supplied` in ml_model().")
    }
    check_can_supply(x, what, m)
  }
  # The order of the list does not matter, even to the random numbers (MOD-6)
  values[order(names(values), method = "radix")]
}

# Names of variables that will have supplied values, which the model can say
# nothing about but their effects (MOD-10)
check_supplied <- function(supplied, variables) {
  if (is.null(supplied)) return(character())
  if (!is.character(supplied) || anyNA(supplied) || anyDuplicated(supplied)) {
    stop_model("`supplied` must have the names of variables, such as `c(\"time\", \"treatment\")`.")
  }
  type <- variables$type[match(supplied, variables$name)]
  for (i in seq_along(supplied)) {
    if (is.na(type[i])) stop_model("`supplied`: `", supplied[i], "` is not a variable in the model.")
    if (type[i] != "variable") {
      stop_model("`supplied`: `", supplied[i], "` is a ", c(slope = "random slope", size = "cluster size")[[type[i]]],
                 ", not a variable.")
    }
  }
  supplied
}

# Supplied variables have no residuals and no assumed variances
set_supplied <- function(m, supplied) {
  for (x in supplied) check_can_supply(x, "`supplied`", m)
  m$cov <- lapply(m$cov, function(s) {
    s[rownames(s) %in% supplied, ] <- 0
    s[, colnames(s) %in% supplied] <- 0
    s
  })
  m$assumed <- m$assumed[!m$assumed$name %in% supplied, ]
  m
}

check_can_supply <- function(x, what, m) {
  if (x %in% m$family$name) {
    stop_model(what, ": `", x, "` has ", if (x %in% m$thresholds$name) "thresholds" else "a family", " in the model, so its values cannot be supplied.")
  }
  if (x %in% m$terms$outcome) {
    stop_model(what, ": `", x, "` has an equation in the model, so its values cannot be supplied. ",
               "Remove the equation or the values.")
  }
  if (x %in% m$ar$name) {
    stop_model(what, ": `", x, "` has an autocorrelation in the model, so its values cannot be supplied.")
  }
  for (l in m$levels) {
    s <- m$cov[[l]]
    if (!x %in% rownames(s)) next
    other <- setdiff(rownames(s)[s[x, ] != 0], x)
    if (length(other)) {
      stop_model(what, ": `", x, "` has a covariance with `", other[1], "` in the model, so its values cannot be supplied.")
    }
    assumed <- x %in% m$assumed$name[m$assumed$level == l]
    if (s[x, x] > 0 && !assumed) {
      stop_model(what, ": `", x, "` has a variance at the ", l, " level of the model, so its values cannot be supplied. ",
                 "Remove `", x, " ~~ ", format(s[x, x]), "*", x, "` or the values.")
    }
  }
}

check_numbers <- function(x, what, returned = FALSE) {
  if (!is.numeric(x) && !is.logical(x)) {
    stop_model(what, if (returned) " returned " else " is ", "an object of class ", class(x)[1], ", not numbers. Code groups as numbers, such as 0 and 1.")
  }
  if (any(!is.finite(x))) stop_model(what, if (returned) " returned" else " has", " missing or infinite values.")
}

# Values of a variable for every unit of its level. A function is called once
# for each cluster in the level above, and once for the highest level.
#
# `sizes` has the number of units in each cluster
supplied_values <- function(x, name, sizes, level) {
  what <- paste0("`values$", name, "`")
  if (!is.function(x)) {
    wrong <- which(sizes != length(x))
    if (length(wrong)) {
      stop_model(what, " has ", length(x), " values, but there is a group of ", sizes[wrong[1]],
                 " units at the ", level, " level. Use a function of the number of units, such as `\\(k) seq_len(k)`.")
    }
    return(rep(as.numeric(x), length(sizes)))
  }
  out <- lapply(sizes, function(k) {
    value <- x(k)
    check_numbers(value, what, returned = TRUE)
    if (length(value) != k) {
      stop_model(what, " returned ", length(value), " values for a group of ", k, " units at the ", level, " level.")
    }
    as.numeric(value)
  })
  unlist(out)
}
