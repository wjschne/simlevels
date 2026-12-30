# sim_multilevel(): simulate a two-level path model from its equations (prototype)
# Base R only.
#
# Syntax (lavaan-like)
#   level: 1
#     V       ~ s1*S                 s1 is a random slope: a name instead of a number
#     Reading ~ 5*S + s2*V
#     V       ~~ 0.7*V               residual variance
#   level: 2
#     s2      ~ 30*1 + -4*C          slope mean, and a cross-level interaction
#     Reading ~ 500*1 + 20*C         the random intercept of Reading
#     Reading ~~ 625*Reading         random-intercept variance
#     Reading ~~ cor(-.4)*s2         a correlation; a bare number is a covariance
#
# Rules
#   * Equations can be in any order.
#   * A variable that appears in level 1 is a level-1 variable. Its level-2
#     equation describes its random intercept.
#   * A level-1 variable used as a level-2 predictor means its true cluster mean.
#   * `size` can be used as a level-2 predictor. It is the cluster's size.
#   * Omitted means are 0. Omitted (residual) variances are 1, except those of
#     random intercepts and random slopes, which are 0. A message lists them.
#
# Arguments
#   model         Model syntax (a string)
#   clusters      Number of clusters
#   cluster_size  One number, a vector with one size per cluster, or a function
#                 that takes the number of clusters and returns that many sizes
#   min_size      Smaller sizes are raised to this value
#   level1        "total": level-1 predictors are used as raw scores, so a
#                 level-2 effect of the same variable is a contextual effect.
#                 "within": they are centered on their true cluster mean, so
#                 a level-2 effect is the between-cluster effect (as in lavaan).
#   errors        Also return random effects, slopes, and residuals?
#   id            Name of the cluster ID column

sim_multilevel <- function(model, clusters, cluster_size, min_size = 1,
                           level1 = c("total", "within"), errors = TRUE,
                           id = "cluster") {
  level1 <- match.arg(level1)
  if (!is_count(clusters)) stop("`clusters` must be a whole number of at least 1.", call. = FALSE)
  m <- parse_multilevel(model)
  if (id %in% c(m$l1, m$l2, "size")) {
    stop("`id` is \"", id, "\", which is also a variable in the model or a reserved name.", call. = FALSE)
  }
  size <- make_cluster_sizes(cluster_size, clusters, min_size)
  sigma2 <- residual_cov(m, 2)
  sigma1 <- residual_cov(m, 1)
  report_defaults(m, sigma1, sigma2)

  u <- draw_mvn(clusters, sigma2)
  e <- draw_mvn(sum(size), sigma1)
  cl <- rep(seq_len(clusters), size)

  # Each quantity is computed when first needed and then stored, which puts the
  # equations in causal order. Needing a quantity while computing it is a loop.
  store <- new.env(parent = emptyenv())
  active <- character()
  memo <- function(key, label, f) {
    if (!is.null(store[[key]])) return(store[[key]])
    if (key %in% names(active)) {
      path <- c(active[match(key, names(active)):length(active)], label)
      stop("The model has a feedback loop: ", paste(rev(path), collapse = " -> "), call. = FALSE)
    }
    active[[key]] <<- label
    store[[key]] <- f()
    active <<- active[-length(active)]
    store[[key]]
  }

  # Level-2 value of a cluster variable, random slope, or random intercept
  value2 <- function(v) memo(paste("value", v), v, function() {
    out <- u[, v]
    for (tm in m$eq[[2]][[v]]) {
      x <- rep(1, clusters)
      for (p in tm$vars) x <- x * predictor2(p)
      out <- out + tm$coef * x
    }
    out
  })
  predictor2 <- function(v) {
    if (v == "size") return(as.numeric(size))
    if (v %in% m$l1) cluster_mean(v) else value2(v)
  }
  # True (expected) cluster mean of a level-1 variable
  cluster_mean <- function(v) memo(paste("mean", v), v, function() {
    out <- value2(v)
    for (tm in m$eq[[1]][[v]]) {
      if (length(tm$vars) == 0) {
        out <- out + slope(tm)
      } else if (length(tm$vars) > 1) {
        stop("The cluster mean of `", v, "` is needed, but it depends on the product ",
             paste(tm$vars, collapse = ":"), ". This is not supported yet.", call. = FALSE)
      } else if (level1 == "total") {
        out <- out + slope(tm) * cluster_mean(tm$vars)
      }
    }
    out
  })
  slope <- function(tm) if (is.character(tm$coef)) value2(tm$coef) else rep(tm$coef, clusters)

  value1 <- function(v) memo(paste("score", v), v, function() {
    out <- value2(v)[cl] + e[, v]
    for (tm in m$eq[[1]][[v]]) {
      x <- slope(tm)[cl]
      for (p in tm$vars) {
        x <- x * (value1(p) - if (level1 == "within") cluster_mean(p)[cl] else 0)
      }
      out <- out + x
    }
    out
  })

  d <- list(cl)
  names(d) <- id
  for (v in m$l1) d[[v]] <- value1(v)
  slopes <- m$slopes
  for (v in setdiff(m$l2, c(m$l1, slopes))) d[[v]] <- value2(v)[cl]
  d$size <- size[cl]
  if (errors) {
    for (v in slopes) d[[v]] <- value2(v)[cl]
    for (v in m$l1) d[[paste0("b0_", v)]] <- value2(v)[cl]
    for (v in colnames(u)) d[[paste0("u_", v)]] <- u[cl, v]
    for (v in colnames(e)) d[[paste0("e_", v)]] <- e[, v]
  }
  if (anyDuplicated(names(d))) {
    stop("These column names would be used twice: ",
         paste(unique(names(d)[duplicated(names(d))]), collapse = ", "),
         ". Rename the variables or use `errors = FALSE`.", call. = FALSE)
  }
  as.data.frame(d, check.names = FALSE)
}

# Cluster sizes ----------------------------------------------------------------

make_cluster_sizes <- function(cluster_size, clusters, min_size = 1) {
  if (!is_count(min_size)) stop("`min_size` must be a whole number of at least 1.", call. = FALSE)
  from_function <- is.function(cluster_size)
  n <- if (from_function) cluster_size(clusters) else cluster_size
  if (!is.numeric(n)) stop("`cluster_size` must give numbers, not ", class(n)[1], ".", call. = FALSE)
  if (!from_function && length(n) == 1) n <- rep(n, clusters)
  if (length(n) != clusters) {
    stop(if (from_function) "The `cluster_size` function returned " else "`cluster_size` has ",
         length(n), " value(s), but there are ", clusters, " clusters.", call. = FALSE)
  }
  if (any(!is.finite(n))) stop("`cluster_size` has missing or infinite values.", call. = FALSE)
  rounded <- round(n)
  if (any(abs(n - rounded) > 1e-8)) message("Cluster sizes were rounded to whole numbers.")
  final <- pmax(rounded, min_size)
  raised <- sum(final > rounded)
  if (raised > 0) {
    message(raised, " of ", clusters, " cluster sizes were raised to the minimum of ", min_size,
            ". The mean size went from ", format(mean(rounded), digits = 4), " to ",
            format(mean(final), digits = 4), ".")
  }
  as.integer(final)
}

is_count <- function(x) {
  is.numeric(x) && length(x) == 1 && is.finite(x) && x >= 1 && x == round(x)
}

# Parsing ----------------------------------------------------------------------

# Returns eq[[level]][[outcome]] (lists of terms), cov[[level]] (a data frame),
# and the names of the level-1 variables, level-2 variables, and random slopes.
parse_multilevel <- function(model) {
  if (!is.character(model)) stop("`model` must be a string.", call. = FALSE)
  lines <- sub("#.*$", "", unlist(strsplit(paste(model, collapse = "\n"), "\n")))
  header <- grepl("^\\s*level\\s*:", lines)
  block <- cumsum(header)
  if (any(block == 0 & nzchar(trimws(lines)))) {
    stop("Start the model with `level: 1` or `level: 2`.", call. = FALSE)
  }
  levels <- trimws(sub("^\\s*level\\s*:", "", lines[header]))
  if (!all(levels %in% c("1", "2"))) stop("Only `level: 1` and `level: 2` are supported.", call. = FALSE)

  eq <- list(list(), list())
  cov <- list(NULL, NULL)
  for (b in seq_along(levels)) {
    lv <- as.integer(levels[b])
    text <- lines[block == b & !header]
    exprs <- tryCatch(parse(text = text, keep.source = FALSE), error = function(err) {
      stop("Could not read the level ", lv, " equations:\n", conditionMessage(err), call. = FALSE)
    })
    for (ex in as.list(exprs)) {
      shown <- paste(deparse(ex), collapse = " ")
      if (!is.call(ex) || !identical(ex[[1]], as.name("~")) || length(ex) != 3 || !is.name(ex[[2]])) {
        stop("Expected `outcome ~ ...` or `variable ~~ ...`, but found: ", shown, call. = FALSE)
      }
      lhs <- as.character(ex[[2]])
      rhs <- ex[[3]]
      is_cov <- is.call(rhs) && identical(rhs[[1]], as.name("~"))  # `a ~~ b` is a ~ (~ b)
      terms <- parse_terms(if (is_cov) rhs[[2]] else rhs, shown)
      for (tm in terms) {
        if (is_cov) {
          if (length(tm$vars) != 1 || is.character(tm$coef)) {
            stop("Variances and covariances need a number and one variable: ", shown, call. = FALSE)
          }
          if (tm$cor && tm$vars == lhs) stop("cor() needs two different variables: ", shown, call. = FALSE)
          row <- data.frame(a = min(lhs, tm$vars), b = max(lhs, tm$vars), value = tm$coef, cor = tm$cor)
          if (any(cov[[lv]]$a == row$a & cov[[lv]]$b == row$b)) {
            stop("Specified twice at level ", lv, ": ", row$a, " ~~ ", row$b, call. = FALSE)
          }
          cov[[lv]] <- rbind(cov[[lv]], row)
        } else {
          if (tm$cor) stop("cor() can only be used with ~~: ", shown, call. = FALSE)
          if (lv == 2 && is.character(tm$coef)) {
            stop("Random slopes can only be used in level 1: ", shown, call. = FALSE)
          }
          same <- vapply(eq[[lv]][[lhs]], function(o) identical(sort(o$vars), sort(tm$vars)), NA)
          if (any(same)) stop("The same predictor of `", lhs, "` appears twice at level ", lv, ".", call. = FALSE)
          eq[[lv]][[lhs]] <- c(eq[[lv]][[lhs]], list(tm))
        }
      }
    }
  }

  vars_in <- function(lv) {
    pred <- lapply(eq[[lv]], function(tms) lapply(tms, `[[`, "vars"))
    sort(unique(c(names(eq[[lv]]), unlist(pred), cov[[lv]]$a, cov[[lv]]$b)))
  }
  l1 <- vars_in(1)
  l2 <- vars_in(2)
  coefs <- lapply(unlist(unname(eq[[1]]), recursive = FALSE), `[[`, "coef")
  slopes <- sort(unique(unlist(Filter(is.character, coefs))))
  if (length(l1) == 0) stop("The model has no level-1 variables.", call. = FALSE)
  if ("size" %in% l1) stop("`size` is a cluster-level variable, so it can only be used in level 2.", call. = FALSE)
  if ("size" %in% c(names(eq[[2]]), cov[[2]]$a, cov[[2]]$b)) {
    stop("`size` cannot have its own equation yet. Use `cluster_size` to set how sizes are generated.", call. = FALSE)
  }
  missing <- setdiff(slopes, c(names(eq[[2]]), cov[[2]]$a, cov[[2]]$b))
  if (length(missing)) {
    stop("Random slope(s) with nothing specified at level 2: ", paste(missing, collapse = ", "),
         ". Add an equation such as `", missing[1], " ~ 0.5*1`.", call. = FALSE)
  }
  both <- intersect(slopes, l1)
  if (length(both)) stop("Used as both a random slope and a level-1 variable: ", paste(both, collapse = ", "), call. = FALSE)
  # Every level-1 variable has a random intercept, whose variance may be 0
  l2 <- sort(unique(c(setdiff(l2, "size"), l1, slopes)))
  list(eq = eq, cov = cov, l1 = l1, l2 = l2, slopes = slopes)
}

# Splits the right-hand side into terms: coef (number or slope name), vars
# (none for an intercept, several for a product), and whether coef is a cor()
parse_terms <- function(ex, shown, sign = 1) {
  is_op <- function(x, op) is.call(x) && identical(x[[1]], as.name(op))
  if (is_op(ex, "(")) return(parse_terms(ex[[2]], shown, sign))
  if (is_op(ex, "+") || is_op(ex, "-")) {
    last <- if (is_op(ex, "-")) -sign else sign
    if (length(ex) == 2) return(parse_terms(ex[[2]], shown, last))
    return(c(parse_terms(ex[[2]], shown, sign), parse_terms(ex[[3]], shown, last)))
  }
  if (!is_op(ex, "*")) {
    stop("Every term needs a coefficient, such as 0.5*X or 10*1. Check `",
         paste(deparse(ex), collapse = " "), "` in: ", shown, call. = FALSE)
  }
  k <- ex[[2]]
  cor <- is_op(k, "cor")
  if (cor) k <- k[[2]]
  if (is.name(k) && !cor) {
    if (sign < 0) stop("A random slope cannot be subtracted. Make its level-2 mean negative instead: ", shown, call. = FALSE)
    coef <- as.character(k)
  } else {
    coef <- if (length(all.vars(k)) == 0) tryCatch(eval(k, baseenv()), error = function(err) NULL)
    if (!is.numeric(coef) || length(coef) != 1 || !is.finite(coef)) {
      stop("Could not read the coefficient `", paste(deparse(ex[[2]]), collapse = " "), "` in: ", shown, call. = FALSE)
    }
    coef <- sign * coef
  }
  vars <- function(x) {
    if (is.name(x)) return(as.character(x))
    if (is_op(x, ":")) return(c(vars(x[[2]]), vars(x[[3]])))
    stop("Expected a variable, a product such as A:B, or 1, but found `",
         paste(deparse(x), collapse = " "), "` in: ", shown, call. = FALSE)
  }
  list(list(coef = coef, vars = if (identical(ex[[3]], 1)) character() else vars(ex[[3]]), cor = cor))
}

# Residuals --------------------------------------------------------------------

residual_cov <- function(m, level) {
  v <- if (level == 1) m$l1 else m$l2
  given <- m$cov[[level]]
  # Random intercepts and slopes vary only if the model says so
  default <- if (level == 1) rep(1, length(v)) else as.numeric(!v %in% c(m$l1, m$slopes))
  s <- diag(default, length(v))
  dimnames(s) <- list(v, v)
  own <- given[given$a == given$b, ]
  for (i in seq_len(NROW(own))) s[own$a[i], own$a[i]] <- own$value[i]
  if (any(diag(s) < 0)) {
    stop("Negative variance at level ", level, ": ", paste(v[diag(s) < 0], collapse = ", "), call. = FALSE)
  }
  attr(s, "assumed") <- setdiff(v, own$a)
  pairs <- given[given$a != given$b, ]
  for (i in seq_len(NROW(pairs))) {
    a <- pairs$a[i]
    b <- pairs$b[i]
    s[a, b] <- s[b, a] <- pairs$value[i] * if (pairs$cor[i]) sqrt(s[a, a] * s[b, b]) else 1
  }
  ev <- eigen(s, symmetric = TRUE, only.values = TRUE)$values
  if (min(ev) < -1e-8 * max(1, ev)) {
    stop("The level ", level, " variances and covariances are not possible together ",
         "(not a positive semidefinite matrix). Check for correlations beyond 1 or missing variances.", call. = FALSE)
  }
  s
}

draw_mvn <- function(n, s) {
  eg <- eigen(s, symmetric = TRUE)
  root <- t(eg$vectors) * sqrt(pmax(eg$values, 0))
  out <- matrix(rnorm(n * ncol(s)), n) %*% root
  out[, diag(s) == 0] <- 0
  colnames(out) <- colnames(s)
  out
}

report_defaults <- function(m, sigma1, sigma2) {
  a1 <- attr(sigma1, "assumed")
  a2 <- attr(sigma2, "assumed")
  zero <- a2 %in% c(m$l1, m$slopes)
  say <- function(v, what) if (length(v)) paste0("  ", what, ": ", paste(v, collapse = ", "))
  out <- c(say(a1, "level-1 (residual) variance = 1"),
           say(a2[!zero], "level-2 (residual) variance = 1"),
           say(a2[zero], "random intercept or slope variance = 0"))
  if (length(out)) message("Not specified, so assumed:\n", paste(out, collapse = "\n"))
}
