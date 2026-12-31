# Model text to a table of terms ----
# This is the only file that uses lavaan's parser (see dev/ARCHITECTURE.md).

#' Read model syntax
#'
#' @param text model syntax as a single string
#' @returns A list with `levels` (names, lowest first), `ar` (a data frame of
#'   autocorrelations; see `read_ars()`), `thresholds` (a data frame; see
#'   `read_thresholds()`), and `terms`, a data
#'   frame with one row per term: `level` (number), `lhs`, `type` (`"path"` or
#'   `"cov"`), `value` (`NA` for a random slope), `cor` (is `value` a
#'   correlation?), `slope` (`""` if none), and `vars` (a list of the variables
#'   multiplied; none for an intercept)
#' @noRd
parse_model <- function(text) {
  text <- gsub("[#!][^\n]*", "", text)
  check_text(text)
  cors <- extract_cors(text)
  ars <- extract_ars(cors$text)
  p <- run_lavaan_parser(ars$text)
  for (column in c("fixed", "label", "rv")) {
    if (is.null(p[[column]])) p[[column]] <- ""
  }

  is_header <- p$op == ":"
  if (any(tolower(p$lhs[is_header]) != "level")) {
    stop_model("Only `level:` blocks are supported, not `", p$lhs[is_header][1], ":`.")
  }
  levels <- p$rhs[is_header]
  numbered <- grepl("^[0-9]+$", levels)
  levels[numbered] <- paste0("level", levels[numbered])
  check_level_names(levels)

  p$level <- cumsum(is_header)
  p <- p[!is_header, , drop = FALSE]
  ar <- read_ars(p, ars$values, levels)
  p <- p[!p$rhs %in% ars$values$key, , drop = FALSE]
  thresholds <- read_thresholds(p, levels)
  p <- p[p$op != "|", , drop = FALSE]
  shown <- paste0(p$lhs, " ", ifelse(p$op == "~1", "~ 1", paste(p$op, p$rhs)))
  bad <- !p$op %in% c("~", "~1", "~~")
  if (any(bad)) {
    stop_model("Only `~`, `~~`, and `|` are supported so far, not `", shown[bad][1], "`.")
  }

  is_cor <- p$label %in% names(cors$values)
  labeled <- nzchar(p$label) & !is_cor
  if (any(labeled)) {
    i <- which(labeled)[1]
    x <- if (p$op[i] == "~1") "1" else p$rhs[i]
    if (p$op[i] == "~~") {
      stop_model("`", p$label[i], "` in `", shown[i], "` must be a number or cor().")
    }
    stop_model(
      "`", p$label[i], "*", x, "` in the equation of `", p$lhs[i], "` needs a number. ",
      "For a random slope, write `rv(\"", p$label[i], "\")*", x, "`.",
      if (x != "1") paste0(" For an interaction, write `0.5*", p$label[i], ":", x, "`.")
    )
  }
  if (any(is_cor & p$op != "~~")) {
    stop_model("cor() can only be used with `~~`, not in `", shown[is_cor & p$op != "~~"][1], "`.")
  }
  is_slope <- nzchar(p$rv)
  if (any(is_slope & p$op != "~")) {
    stop_model("rv() needs a predictor: `", shown[is_slope & p$op != "~"][1], "`.")
  }
  if (any(is_slope & nzchar(p$fixed))) {
    stop_model("A term can have a number or rv(), not both: `", shown[is_slope & nzchar(p$fixed)][1],
               "`. Put the number in the equation of the slope.")
  }
  if (any(grepl(":", p$lhs, fixed = TRUE))) {
    stop_model("A product cannot have its own equation or variance: `",
               shown[grepl(":", p$lhs, fixed = TRUE)][1], "`.")
  }
  empty <- !nzchar(p$fixed) & !is_cor & !is_slope
  if (any(empty)) {
    stop_model(
      "Every term needs a value, because it cannot be guessed. Missing in:\n",
      paste0("  ", shown[empty], collapse = "\n"),
      "\nWrite, for example, `Y ~ 0.5*X`, `Y ~ 10*1`, or `Y ~~ 2*Y`."
    )
  }

  value <- suppressWarnings(as.numeric(p$fixed))
  value[is_cor] <- cors$values[p$label[is_cor]]
  value[is_slope] <- NA
  unread <- !is.finite(value) & !is_slope
  if (any(unread)) {
    stop_model("Could not read the value `", p$fixed[unread][1], "` in `", shown[unread][1], "`.")
  }
  terms <- data.frame(
    level = p$level,
    lhs = p$lhs,
    type = ifelse(p$op == "~~", "cov", "path"),
    value = value,
    cor = is_cor,
    slope = p$rv
  )
  terms$vars <- lapply(
    seq_len(nrow(p)),
    \(i) if (p$op[i] == "~1") character() else strsplit(p$rhs[i], ":", fixed = TRUE)[[1]]
  )
  if (any(lengths(terms$vars) > 1 & terms$type == "cov")) {
    stop_model("A product cannot have a variance or covariance. Use it in an equation (`~`).")
  }
  check_repeated_terms(terms, levels)
  list(levels = levels, terms = terms, ar = ar, thresholds = thresholds)
}

# lavaan warns about text it reads differently from how it was written (e.g.,
# `5*1 - 4*C` becomes `-3*C`), so its warnings are errors here
run_lavaan_parser <- function(text) {
  p <- tryCatch(
    withCallingHandlers(
      lavaan::lavParseModelString(text, as.data.frame. = TRUE, warn = TRUE),
      warning = function(w) {
        # A model with one level is fine
        if (grepl("single block", conditionMessage(w))) invokeRestart("muffleWarning")
      }
    ),
    warning = identity,
    error = identity
  )
  if (inherits(p, "condition")) {
    stop_model(
      if (inherits(p, "warning")) "The model could not be read as written: " else "The model could not be read: ",
      sub("^\\s*lavaan->[^:]*:\\s*", "", conditionMessage(p))
    )
  }
  p
}

# lavaan cannot read cor(), so each becomes a label that is looked up later
extract_cors <- function(text) {
  pattern <- "\\bcor\\(([^()]*)\\)"
  found <- regmatches(text, gregexpr(pattern, text))[[1]]
  values <- vapply(found, function(x) {
    r <- suppressWarnings(as.numeric(gsub("\\s", "", sub(pattern, "\\1", x))))
    if (is.na(r)) stop_model("`", x, "` needs one number, such as cor(-.4).")
    if (abs(r) > 1) stop_model("`", x, "` is not between -1 and 1.")
    r
  }, numeric(1), USE.NAMES = FALSE)
  names(values) <- sprintf(".cor_%d", seq_along(found))
  regmatches(text, gregexpr(pattern, text)) <- list(names(values))
  list(text = text, values = values)
}

# Checks of the text ----

# Problems that lavaan reads without complaint, or explains poorly
check_text <- function(text) {
  lines <- strsplit(text, "\n", fixed = TRUE)[[1]]
  first <- lines[nzchar(trimws(lines))][1]
  if (!grepl("^\\s*(level|group)\\s*:", first)) {
    stop_model("Start the model with the name of its lowest level, such as `level: student`.")
  }
  lines <- lines[!grepl("^\\s*(level|group)\\s*:", lines)]
  # Subtraction inside parentheses and names inside quotes are fine
  bare <- gsub("\"[^\"]*\"|'[^']*'", "q", lines)
  while (any(grepl("\\([^()]*\\)", bare))) {
    bare <- gsub("\\([^()]*\\)", "p", bare)
  }
  refuse <- function(pattern, ...) {
    bad <- grepl(pattern, bare)
    if (any(bad)) stop_model(..., "\n  ", trimws(lines[bad][1]))
  }
  refuse("[()]", "A parenthesis is not closed or not opened:")
  refuse(",", "Separate terms with `+`, not a comma:")
  refuse("[[:alpha:]_.][[:alnum:]_.]*\\s*\\^|\\bIp", "For a power, multiply the variable by itself, such as `0.5*X:X`:")
  refuse("\\*\\s*0\\s*([+;]|$)", "A value must be multiplied by a variable, or by 1 for a mean:")
  bare <- gsub("([0-9.])[eE]-([0-9])", "\\1e\\2", bare)
  refuse(
    "[[:alnum:]_.]\\s*-",
    "Terms cannot be subtracted. Add a negative value instead (`+ -4*X`, not `- 4*X`):"
  )
  refuse(":=|==|<|>", "Constraints, defined parameters, and `<~` are not supported:")
}

check_level_names <- function(levels) {
  bad <- levels != make.names(levels)
  if (any(bad)) {
    stop_model("Level names become column names, so `", levels[bad][1],
               "` must be a valid R name, such as `", make.names(levels[bad][1]), "`.")
  }
  if (anyDuplicated(levels)) {
    stop_model("Two levels are named `", levels[duplicated(levels)][1], "`.")
  }
}

# lavaan notices `Y ~ 1*A + 2*A` but not `A:B` with `B:A`
check_repeated_terms <- function(terms, levels) {
  key <- vapply(seq_len(nrow(terms)), function(i) {
    v <- terms$vars[[i]]
    if (terms$type[i] == "cov") v <- c(terms$lhs[i], v)
    paste(sort(v), collapse = if (terms$type[i] == "cov") " ~~ " else ":")
  }, character(1))
  full <- paste(terms$level, terms$type, ifelse(terms$type == "cov", "", terms$lhs), key)
  twice <- which(duplicated(full))
  if (length(twice)) {
    i <- twice[1]
    what <- if (terms$type[i] == "cov") key[i] else paste(terms$lhs[i], "~", if (nzchar(key[i])) key[i] else "1")
    stop_model("`", what, "` is specified twice at the ", levels[terms$level[i]], " level.")
  }
}

stop_model <- function(...) stop(..., call. = FALSE)
