# Binary and count variables ----

# The links that can be used with each family
family_links <- list(
  binomial = c("logit", "probit", "cloglog", "cauchit", "log"),
  poisson = c("log", "identity", "sqrt")
)

# `family` as a tibble with the name, family, and link of each variable that is
# not normal (MOD-11). Those with thresholds are ordinal, and need to be in
# `family` only to have another link (MOD-13).
check_family <- function(family, variables, ordinal = character()) {
  default <- setdiff(ordinal, names(family))
  out <- tibble::tibble(name = default, family = rep("ordinal", length(default)), link = rep("logit", length(default)))
  if (is.null(family)) return(out)
  if (is.character(family)) family <- as.list(family)
  if (!is.list(family) || inherits(family, "family") || is.null(names(family)) || !all(nzchar(names(family))) ||
        anyDuplicated(names(family))) {
    stop_model("`family` must be a list named by variable, such as `list(Y = binomial)`.")
  }
  for (x in names(family)) {
    what <- paste0("`family$", x, "`")
    type <- variables$type[match(x, variables$name)]
    if (is.na(type)) stop_model(what, ": `", x, "` is not a variable in the model.")
    if (type != "variable") {
      stop_model(what, ": `", x, "` is a ", c(slope = "random slope", size = "cluster size")[[type]],
                 ", which cannot have a family.")
    }
    f <- family[[x]]
    if (is.character(f) && length(f) == 1 && f %in% names(family_links)) f <- get(f, asNamespace("stats"))
    if (is.function(f)) f <- tryCatch(f(), error = \(e) NULL)
    if (x %in% ordinal) {
      if (!inherits(f, "family") || f$family != "binomial" || !f$link %in% ordinal_links) {
        stop_model(what, ": `", x, "` has thresholds, so its family must be `binomial` with one of the links ",
                   paste(ordinal_links, collapse = ", "), ".")
      }
      out <- rbind(out, tibble::tibble(name = x, family = "ordinal", link = f$link))
      next
    }
    if (!inherits(f, "family") || !f$family %in% names(family_links)) {
      stop_model(what, " must be `binomial` or `poisson`. Variables that are not in `family` are normal.")
    }
    if (!f$link %in% family_links[[f$family]]) {
      stop_model(what, " has the link \"", f$link, "\". The links for ", f$family, " are ",
                 paste(family_links[[f$family]], collapse = ", "), ".")
    }
    out <- rbind(out, tibble::tibble(name = x, family = f$family, link = f$link))
  }
  out
}

# The `family` argument that gives the tibble
as_family_list <- function(family) {
  if (!nrow(family)) return(NULL)
  type <- ifelse(family$family == "ordinal", "binomial", family$family)
  out <- lapply(seq_len(nrow(family)), \(i) do.call(type[i], list(link = family$link[i]), envir = asNamespace("stats")))
  stats::setNames(out, family$name)
}

# Expected values of the units of a variable from its linear predictor
expected_value <- function(eta, f) {
  mu <- stats::make.link(f$link)$linkinv(eta)
  bad <- !is.finite(mu) | mu < 0 | (f$family == "binomial" & mu > 1)
  if (any(bad)) {
    stop_model(
      "The expected value of `", f$name, "` is impossible for ", sum(bad), " of ", length(mu), " units (e.g., ",
      format(mu[bad][1], digits = 3), "). With the ", f$link, " link, it must be ",
      if (f$family == "binomial") "from 0 to 1" else "at least 0 and finite",
      ". Change its equation or its link."
    )
  }
  mu
}

# Values from uniform random numbers, which are drawn before anything is
# computed (MOD-6)
draw_values <- function(u, mu, f) {
  if (f$family == "binomial") stats::qbinom(u, 1, mu) else stats::qpois(u, mu)
}

# Information that one unit gives about its linear predictor, which takes the
# place of 1 / residual variance
unit_information <- function(eta, f) {
  link <- stats::make.link(f$link)
  mu <- link$linkinv(eta)
  variance <- if (f$family == "binomial") mu * (1 - mu) else mu
  ifelse(variance > 0, link$mu.eta(eta)^2 / variance, 0)
}

# How the equation of a variable starts, in plain text
family_label <- function(name, m) {
  f <- m$family[m$family$name == name, ]
  if (!nrow(f)) return(name)
  # The name of its column in the data
  if (f$family == "ordinal") return(paste0("eta_", name))
  mean <- if (f$family == "binomial") paste0("P(", name, " = 1)") else paste0("mean(", name, ")")
  if (f$link == "identity") mean else paste0(f$link, "(", mean, ")")
}
