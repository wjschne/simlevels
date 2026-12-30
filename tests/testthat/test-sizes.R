m <- quiet("level: a\n Y ~ 1*X\nlevel: b\n Y ~ 1*C\nlevel: c\n Y ~ 1*D")
sizes <- function(n, ...) {
  d <- sim_multilevel(m, n, ...)
  list(b = d$n_b[!duplicated(d$c)], a = d$n_a[!duplicated(d$b)])
}

test_that("sizes can be a number, a vector, or a function", {
  expect_equal(sizes(list(c = 2, b = 3, a = 4)), list(b = c(3, 3), a = rep(4, 6)))
  expect_equal(sizes(list(c = 2, b = c(1, 3), a = c(5, 1, 2, 9))), list(b = c(1, 3), a = c(5, 1, 2, 9)))
  expect_equal(sizes(list(c = 2, b = c(1, 3), a = \(k) seq_len(k))), list(b = c(1, 3), a = 1:4))
  # order of the list does not matter, and a named vector works
  expect_equal(sizes(c(a = 4, c = 2, b = 3)), list(b = c(3, 3), a = rep(4, 6)))
  set.seed(1); s <- sizes(list(c = 30, b = \(k) rpois(k, 5), a = \(k) sample(7:9, k, TRUE)), min_size = 1)
  expect_true(all(s$a %in% 7:9))
})

test_that("changed sizes are announced once per level", {
  expect_message(s <- sizes(list(c = 2, b = c(0, 4), a = 2)), "1 of 2 sizes in `n\\$b`.*from 2 to 2.5")
  expect_equal(s$b, c(1, 4))
  expect_message(s <- sizes(list(c = 1, b = 2, a = \(k) rep(2.4, k))), "`n\\$a` were rounded")
  expect_equal(s$a, c(2, 2))
  expect_message(suppressWarnings(sizes(list(c = 1, b = 1, a = 3), min_size = 3)), "raised to `min_size`, 3")
  msg <- capture_messages(sim_multilevel(m, list(c = 2, b = c(0, 4), a = 2), reps = 3))
  expect_length(msg, 1)
  expect_match(msg, "3 of 6")
  expect_no_message(sizes(list(c = 2, b = 3, a = 4)))
})

test_that("bad sizes are refused", {
  bad <- function(n, message) expect_error(sizes(n), message)
  bad(20, "named by level.*list\\(c = 50, b = 20, a = 20\\)")
  bad(list(c = 2, b = 3), "Missing: a")
  bad(list(c = 2, b = 3, a = 4, d = 1), "Not a level: d")
  bad(list(c = \(k) 3, b = 3, a = 4), "highest level.*one whole number")
  bad(list(c = 2.5, b = 3, a = 4), "whole number")
  bad(list(c = 2, b = 1:3, a = 4), "has 3 sizes.*c level is 2")
  bad(list(c = 2, b = \(k) 5, a = 4), "returned 1 sizes.*c level is 2")
  bad(list(c = 2, b = c(1, NA), a = 4), "missing or infinite")
  bad(list(c = 2, b = "3", a = 4), "class character")
})
