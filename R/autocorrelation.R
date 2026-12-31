# Autocorrelated residuals ----

# `Y ~~ ar(.5)*Y` says that the residuals of Y at that level are a stationary
# autoregressive series, AR(1), within each cluster of the level above (MOD-12).
# The variance and correlations of the residuals of one unit stay as given.

# lavaan cannot read ar(), and refuses two terms for one variance, so each
# becomes a covariance with a made-up variable, which is looked up later
extract_ars <- function(text) {
  name <- "[[:alpha:].][[:alnum:]_.]*"
  pattern <- paste0("\\bar\\(([^()]*)\\)\\s*\\*\\s*(", name, ")")
  found <- regmatches(text, gregexpr(pattern, text))[[1]]
  parsed <- lapply(found, function(x) {
    call <- sub("\\s*\\*.*$", "", x)
    inside <- trimws(strsplit(paste0(sub(pattern, "\\1", x), " "), ",", fixed = TRUE)[[1]])
    value <- suppressWarnings(as.numeric(inside[1]))
    time <- if (length(inside) > 1) inside[2] else ""
    if (is.na(value) || length(inside) > 2 || (length(inside) == 2 && !grepl(paste0("^", name, "$"), time))) {
      stop_model("`", call, "` needs one number, such as ar(.5), or a number and a time variable, such as ar(.5, time).")
    }
    if (abs(value) >= 1) stop_model("`", call, "` must be between -1 and 1.")
    if (value < 0 && nzchar(time)) {
      stop_model("`", call, "`: an autocorrelation with a time variable cannot be negative. Without the time variable, it can.")
    }
    data.frame(name = sub(pattern, "\\2", x), value = value, time = time)
  })
  key <- sprintf(".ar_%d", seq_along(found))
  regmatches(text, gregexpr(pattern, text)) <- list(sprintf("%s*%s", key, key))
  if (grepl("\\bar\\(", text)) {
    stop_model("ar() must be multiplied by the variable that has the residuals, as in `Y ~~ ar(.5)*Y`.")
  }
  empty <- data.frame(name = character(), value = numeric(), time = character())
  list(text = text, values = cbind(key = key, do.call(rbind, c(list(empty), parsed))))
}

# The rows of lavaan's table that are ar() terms, as a table with their levels
read_ars <- function(p, ars, levels) {
  i <- match(p$rhs, ars$key)
  rows <- which(!is.na(i))
  out <- data.frame(level = p$level[rows], ars[i[rows], c("name", "value", "time")], row.names = NULL)
  wrong <- p$op[rows] != "~~" | p$lhs[rows] != out$name
  if (any(wrong)) {
    x <- p$lhs[rows][wrong][1]
    stop_model("ar() is about a variable's own residuals: write `", x, " ~~ ar(", out$value[wrong][1], ")*", x, "`.")
  }
  twice <- duplicated(out[c("level", "name")])
  if (any(twice)) {
    stop_model("`", out$name[twice][1], "` has more than one ar() at the ", levels[out$level[twice][1]], " level.")
  }
  out
}

check_ar_times <- function(ar, variables, levels) {
  for (i in which(nzchar(ar$time))) {
    x <- match(ar$time[i], variables$name)
    if (variables$type[x] != "variable") {
      stop_model("`", ar$time[i], "` in ar() must be a variable, not a ",
                 c(slope = "random slope", size = "cluster size")[[variables$type[x]]], ".")
    }
    if (variables$level[x] != ar$level[i]) {
      stop_model("`", ar$time[i], "` belongs to the ", levels[variables$level[x]], " level, so it cannot be the time of residuals at the ",
                 levels[ar$level[i]], " level.")
    }
  }
}

# Groups of variables whose residuals are connected by covariances
residual_sets <- function(s, vary = rownames(s)[diag(s) > 0]) {
  out <- list()
  while (length(vary)) {
    set <- vary[1]
    repeat {
      more <- vary[colSums(s[set, vary, drop = FALSE] != 0) > 0]
      if (length(union(set, more)) == length(set)) break
      set <- union(set, more)
    }
    set <- intersect(vary, set)
    out <- c(out, list(set))
    vary <- setdiff(vary, set)
  }
  out
}

# What is needed to simulate the residuals of a level: for each connected set,
# its covariance matrix, autocorrelations, and time variable. NULL if there are
# no autocorrelations.
ar_sets <- function(s, ar) {
  if (!NROW(ar)) return(NULL)
  lapply(residual_sets(s), function(set) {
    own <- ar[ar$name %in% set, ]
    phi <- stats::setNames(numeric(length(set)), set)
    phi[own$name] <- own$value
    list(names = set, s = s[set, set, drop = FALSE], phi = phi, time = unique(own$time))
  })
}

# Time variables that the residual of `name` depends on
ar_time_of <- function(name, sets) {
  for (set in sets) if (name %in% set$names) return(set$time[nzchar(set$time)])
  character()
}

check_ar <- function(m) {
  for (i in seq_len(nrow(m$ar))) {
    x <- m$ar$name[i]
    if (m$cov[[m$ar$level[i]]][x, x] == 0) {
      stop_model("`", x, " ~~ ar(", m$ar$value[i], ")*", x, "` at the ", m$ar$level[i], " level needs residuals of `", x,
                 "` that vary there.")
    }
  }
  for (l in m$levels) {
    for (set in ar_sets(m$cov[[l]], m$ar[m$ar$level == l, ])) {
      if (length(set$time) > 1) {
        stop_model("The residuals of ", paste(set$names, collapse = ", "), " at the ", l,
                   " level are correlated, so their ar() terms must all have the same time variable, or none.")
      }
      if (any(set$time %in% set$names)) {
        stop_model("`", set$time, "` is the time of autocorrelated residuals at the ", l,
                   " level, so it cannot be correlated with them.")
      }
      if (identical(set$time, "")) {
        # Covariance matrix of what is new in each unit
        q <- set$s * (1 - outer(set$phi, set$phi))
        scale <- sqrt(diag(q))
        if (min(eigen(q / outer(scale, scale), TRUE, TRUE)$values) < -1e-8) stop_ar_cor(set$names, l)
      }
    }
  }
}

stop_ar_cor <- function(names, level) {
  stop_model("The residuals of ", paste(names, collapse = ", "), " at the ", level,
             " level cannot be so highly correlated when their autocorrelations are so different. ",
             "Use smaller correlations, or autocorrelations that are more alike.")
}

# Turns independent standard normal variables into autocorrelated residuals.
# Each residual is `decay` times the one before it plus something new, which has
# the covariance matrix s * (1 - decay_p * decay_q). Then the residuals of every
# unit have the covariance matrix `s`.
ar_series <- function(z, set, cluster, time = NULL, level = "") {
  n <- nrow(z)
  k <- ncol(z)
  order <- if (is.null(time)) seq_len(n) else order(cluster, time)
  z <- z[order, , drop = FALSE]
  gap <- if (is.null(time)) rep(1, n) else c(1, diff(time[order]))
  first <- c(TRUE, diff(cluster[order]) != 0)
  gap[first] <- 1
  if (any(gap == 0)) {
    stop_model("`", set$time, "` has the same value for two units of a cluster at the ", level,
               " level, so their residuals cannot be put in order.")
  }
  decay <- vapply(set$phi, \(phi) phi^gap, numeric(n))
  dim(decay) <- c(n, k)
  # Nothing comes before the first unit of a cluster
  decay[first, ] <- 0
  sds <- sqrt(diag(set$s))

  # Cholesky decomposition of the correlations of what is new, for all units at
  # once. `root[[p]][, q]` is the weight of z[, q].
  root <- lapply(seq_len(k), \(p) matrix(0, n, k))
  new <- matrix(0, n, k)
  for (p in seq_len(k)) {
    for (q in seq_len(p)) {
      x <- set$s[p, q] / (sds[p] * sds[q]) * (1 - decay[, p] * decay[, q]) - rowSums(root[[p]] * root[[q]])
      if (p == q) {
        if (any(x < -1e-8)) stop_ar_cor(set$names, level)
        root[[p]][, p] <- sqrt(pmax(x, 0))
      } else {
        pivot <- root[[q]][, q]
        if (any(pivot < 1e-6 & abs(x) > 1e-6)) stop_ar_cor(set$names, level)
        root[[p]][, q] <- ifelse(pivot < 1e-6, 0, x / pivot)
      }
    }
    new[, p] <- sds[p] * rowSums(root[[p]] * z)
  }
  for (p in which(set$phi != 0)) {
    x <- new[, p]
    d <- decay[, p]
    for (i in seq_len(n)[-1]) x[i] <- x[i] + d[i] * x[i - 1L]
    new[, p] <- x
  }
  new[order, ] <- new
  colnames(new) <- set$names
  new
}
