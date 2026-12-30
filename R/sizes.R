# Sample sizes at each level ----

#' Make the units of every level, from the top down
#'
#' @param n list of sizes named by level: the number of units at the highest
#'   level, and the number in each cluster at the others
#' @param levels names of the levels, lowest first
#' @param min_size smallest cluster size
#' @returns A list with `units` (the number of units at each level), `parent`
#'   (for each level but the highest, the position of each unit's cluster in
#'   the level above), `size` (for each level but the highest, the number of
#'   its units in each cluster), and `changes` (a data frame of sizes that were
#'   rounded or raised)
#' @noRd
make_units <- function(n, levels, min_size) {
  top <- length(levels)
  units <- integer(top)
  parent <- size <- vector("list", top)
  changes <- NULL
  units[top] <- as.integer(n[[levels[top]]])
  for (l in rev(seq_len(top - 1L))) {
    made <- cluster_sizes(n[[levels[l]]], units[l + 1L], levels[l], levels[l + 1L], min_size)
    size[[l]] <- made$size
    changes <- rbind(changes, made$changes)
    parent[[l]] <- rep(seq_len(units[l + 1L]), made$size)
    units[l] <- length(parent[[l]])
  }
  list(units = units, parent = parent, size = size, changes = changes)
}

# Sizes of `k` clusters of the level `above` from a number, vector, or function
cluster_sizes <- function(x, k, level, above, min_size) {
  is_function <- is.function(x)
  what <- paste0("`n$", level, "`")
  size <- if (is_function) x(k) else x
  if (!is.numeric(size)) {
    stop_model(what, if (is_function) " returned " else " is ", "an object of class ", class(size)[1], ", not numbers.")
  }
  if (!is_function && length(size) == 1) size <- rep(size, k)
  if (length(size) != k) {
    stop_model(what, if (is_function) " returned " else " has ", length(size),
               " sizes, but the number of units at the ", above, " level is ", k, ".")
  }
  if (any(!is.finite(size))) stop_model(what, " has missing or infinite sizes.")
  rounded <- round(size)
  final <- pmax(rounded, min_size)
  list(
    size = as.integer(final),
    changes = data.frame(
      level = level,
      clusters = k,
      rounded = sum(abs(size - rounded) > 1e-8),
      raised = sum(final > rounded),
      before = sum(rounded),
      after = sum(final)
    )
  )
}

# `n` must have one entry for each level
check_n <- function(n, levels) {
  top <- levels[length(levels)]
  if (is.numeric(n) && !is.null(names(n))) n <- as.list(n)
  example <- paste0("list(", paste0(rev(levels), " = ", c("50", rep("20", length(levels) - 1L)), collapse = ", "), ")")
  if (!is.list(n) || is.null(names(n))) {
    stop_model("`n` must be a list named by level, such as `", example, "`.")
  }
  missing <- setdiff(levels, names(n))
  extra <- setdiff(names(n), levels)
  if (length(missing) || length(extra) || anyDuplicated(names(n))) {
    stop_model(
      "`n` needs one entry for each level, such as `", example, "`.",
      if (length(missing)) paste0(" Missing: ", paste(missing, collapse = ", "), "."),
      if (length(extra)) paste0(" Not a level: ", paste(extra, collapse = ", "), ".")
    )
  }
  if (!is_count(n[[top]])) {
    stop_model("`n$", top, "` is the number of units at the highest level, so it must be one whole number.")
  }
  n
}

is_count <- function(x) {
  is.numeric(x) && length(x) == 1 && is.finite(x) && x >= 1 && x == round(x)
}

# One message for each level, over all replications (DATA-5)
report_size_changes <- function(changes, min_size) {
  for (level in unique(changes$level)) {
    x <- colSums(changes[changes$level == level, -1])
    if (x[["rounded"]] > 0) {
      message("Sizes in `n$", level, "` were rounded to whole numbers.")
    }
    if (x[["raised"]] > 0) {
      message(
        x[["raised"]], " of ", x[["clusters"]], " sizes in `n$", level, "` were raised to `min_size`, ",
        min_size, ". The mean size went from ", format(x[["before"]] / x[["clusters"]], digits = 4),
        " to ", format(x[["after"]] / x[["clusters"]], digits = 4), "."
      )
    }
  }
}
