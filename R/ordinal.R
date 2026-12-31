# Ordinal variables ----
# An ordinal variable has thresholds, as in `Y | -1*t1 + 1*t2`, which cut a
# continuous scale into categories 1, 2, 3 (MOD-13). The probability of
# category j or lower is F(threshold j - linear predictor), where F is the
# inverse of the link.

# The links of ordinal variables. The others that binomial() has are not
# symmetric, so the two directions of the scale would have different models.
ordinal_links <- c("logit", "probit", "cauchit")

# Rows of lavaan's parser table with `|`, as a data frame with the level
# (number), name, number, and value of each threshold, in order. lavaan refuses
# thresholds that are repeated.
read_thresholds <- function(p, levels) {
  p <- p[p$op == "|", ]
  shown <- paste(p$lhs, "|", p$rhs)
  bad <- !grepl("^t[1-9][0-9]*$", p$rhs)
  if (any(bad)) {
    stop_model("Thresholds are named t1, t2, and so on, not `", p$rhs[bad][1], "`: `", p$lhs[bad][1], " | -1*t1 + 1*t2`.")
  }
  value <- suppressWarnings(as.numeric(p$fixed))
  bad <- !is.finite(value) | nzchar(p$label) | nzchar(p$rv)
  if (any(bad)) {
    stop_model("Every threshold needs a number. Missing in `", shown[bad][1], "`. Write, for example, `",
               p$lhs[bad][1], " | -1*t1 + 1*t2`.")
  }
  out <- data.frame(level = p$level, name = p$lhs, number = as.integer(sub("^t", "", p$rhs)), value = value)
  # In an order that does not depend on the user's (MOD-6)
  out <- out[order(out$name, out$number, method = "radix"), ]
  rownames(out) <- NULL
  for (x in unique(out$name)) {
    here <- out[out$name == x, ]
    if (length(unique(here$level)) > 1) {
      stop_model("`", x, "` has thresholds at more than one level: ", paste(levels[unique(here$level)], collapse = ", "), ".")
    }
    if (!identical(here$number, seq_len(nrow(here)))) {
      stop_model("The thresholds of `", x, "` must be t1, t2, and so on, with none left out. `t",
                 setdiff(seq_len(nrow(here)), here$number)[1], "` is missing.")
    }
    if (any(diff(here$value) <= 0)) {
      i <- which(diff(here$value) <= 0)[1]
      stop_model("The thresholds of `", x, "` must increase, but t", i, " is ", format(here$value[i]), " and t", i + 1L,
                 " is ", format(here$value[i + 1L]), ".")
    }
  }
  out
}

# Thresholds belong with the variable, and take the place of its intercept
check_thresholds <- function(thresholds, terms, variables, levels) {
  for (x in unique(thresholds$name)) {
    i <- match(x, variables$name)
    if (is.na(i) || variables$type[i] != "variable") {
      stop_model("`", x, "` has thresholds, but it is a ", if (is.na(i) || variables$type[i] == "size") "cluster size" else "random slope", ".")
    }
    at <- thresholds$level[match(x, thresholds$name)]
    if (at != variables$level[i]) {
      stop_model("The thresholds of `", x, "` must be at the ", levels[variables$level[i]], " level, where `", x,
                 "` belongs, not at the ", levels[at], " level.")
    }
    constant <- terms$lhs == x & terms$type == "path" & lengths(terms$vars) == 0
    if (any(constant)) {
      stop_model("`", x, "` has thresholds, so it cannot have an intercept (`", x, " ~ ", format(terms$value[constant][1]),
                 "*1`). To make higher categories more common, lower all of its thresholds.")
    }
  }
}

thresholds_of <- function(m, name) m$thresholds$value[m$thresholds$name == name]

# Names of the thresholds in the output of ordinal::clmm(): "1|2", "2|3"
threshold_names <- function(k) paste0(seq_len(k), "|", seq_len(k) + 1L)

# Categories from uniform random numbers. With one threshold at 0, they are
# those of draw_values() for a binary variable, plus 1.
draw_categories <- function(u, eta, f, thresholds) {
  if (any(!is.finite(eta))) {
    stop_model("The equation of `", f$name, "` gives values that are not finite, so its categories have no probabilities.")
  }
  inverse <- stats::make.link(f$link)$linkinv
  out <- rep(1, length(eta))
  for (cut in thresholds) out <- out + (u > inverse(cut - eta))
  out
}

# As unit_information(), for an ordinal variable
category_information <- function(eta, f, thresholds) {
  link <- stats::make.link(f$link)
  below <- cbind(0, vapply(thresholds, \(cut) link$linkinv(cut - eta), eta), 1)
  slope <- cbind(0, vapply(thresholds, \(cut) link$mu.eta(cut - eta), eta), 0)
  k <- ncol(below)
  p <- below[, -1, drop = FALSE] - below[, -k, drop = FALSE]
  change <- slope[, -1, drop = FALSE] - slope[, -k, drop = FALSE]
  rowSums(ifelse(p > 0, change^2 / p, 0))
}
