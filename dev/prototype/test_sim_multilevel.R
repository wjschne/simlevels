# Run with: testthat::test_file("test_sim_multilevel.R")
library(testthat)
source("sim_multilevel.R")
quiet <- function(...) suppressMessages(sim_multilevel(...))
sizes <- function(d) as.vector(table(d$cluster))
first <- function(d) d[!duplicated(d$cluster), ]

full <- "
level: 1
  V ~ s1*S
  R ~ 5*S + s2*V
  V ~~ .7*V
  R ~~ 2500*R
level: 2
  R ~ 500*1 + 20*C
  s2 ~ 30*1 - 4*C
  R ~~ 625*R + cor(-.4)*s2
  s2 ~~ 100*s2
  V ~ .3*C
  V ~~ .2*V
  s1 ~ .4*1
  s1 ~~ .04*s1
  C ~ .5*W
  C ~~ .75*C
"
tiny <- "
level: 1
 Y ~ 1*X
"

test_that("all cluster size forms work", {
  expect_equal(sizes(quiet(tiny, 5, 3)), rep(3, 5))
  expect_equal(sizes(quiet(tiny, 3, c(2, 5, 1))), c(2, 5, 1))
  set.seed(1); want <- rpois(50, 28)
  set.seed(1); expect_equal(sizes(quiet(tiny, 50, \(k) rpois(k, 28))), want)
  expect_true(all(sizes(quiet(tiny, 30, \(k) sample(25:35, k, TRUE))) %in% 25:35))
  expect_equal(sizes(quiet(tiny, 1, 4)), 4)
  d <- quiet(tiny, 3, c(2, 5, 1))
  expect_equal(d$size, rep(c(2, 5, 1), c(2, 5, 1)))
})

test_that("cluster size problems are fixed openly or refused", {
  expect_message(n <- make_cluster_sizes(c(0, 4, -2), 3), "2 of 3 .*0.6667 to 2")
  expect_equal(n, c(1, 4, 1))
  expect_equal(suppressMessages(make_cluster_sizes(c(3, 9), 2, min_size = 5)), c(5, 9))
  expect_message(make_cluster_sizes(\(k) rep(2.4, k), 2), "rounded")
  expect_silent(make_cluster_sizes(4, 2))
  expect_error(make_cluster_sizes(1:3, 4), "3 value.*4 clusters")
  expect_error(make_cluster_sizes(\(k) 5, 4), "function returned 1")
  expect_error(make_cluster_sizes(c(1, NA), 2), "missing")
  expect_error(make_cluster_sizes("a", 2), "numbers")
})

test_that("scores equal the hand-written equations", {
  set.seed(2); d <- quiet(full, 40, \(k) rpois(k, 6))
  expect_equal(d$C, .5 * d$W + d$u_C)
  expect_equal(d$s2, 30 - 4 * d$C + d$u_s2)
  expect_equal(d$V, .3 * d$C + d$u_V + (.4 + d$u_s1) * d$S + d$e_V)
  expect_equal(d$R, 500 + 20 * d$C + d$u_R + 5 * d$S + d$s2 * d$V + d$e_R)
  for (v in c("W", "C", "s1", "s2", "b0_R")) {
    expect_true(all(tapply(d[[v]], d$cluster, \(x) length(unique(x))) == 1))
  }
})

test_that("equation order does not matter", {
  blocks <- strsplit(full, "level: 2")[[1]]
  flip <- function(x) paste(rev(strsplit(x, "\n")[[1]]), collapse = "\n")
  one <- sub("level: 1", "", blocks[1])
  reversed <- paste0("level: 2\n", flip(blocks[2]), "\nlevel: 1\n", flip(one))
  set.seed(3); a <- quiet(full, 20, 5)
  set.seed(3); b <- quiet(reversed, 20, 5)
  expect_equal(a, b)
})

test_that("contextual and between effects differ as documented", {
  m <- "
  level: 1
    Y ~ 2*X
  level: 2
    X ~~ 1*X
    Y ~ 3*X"
  set.seed(4); d <- quiet(m, 30, 4)
  expect_equal(d$Y, 2 * d$X + 3 * d$b0_X + d$e_Y)
  set.seed(4); d <- quiet(m, 30, 4, level1 = "within")
  expect_equal(d$Y, 2 * (d$X - d$b0_X) + 3 * d$b0_X + d$e_Y)
  # cluster mean of a mediator includes what reaches it through its predictors
  m2 <- "
  level: 1
    M ~ 2*X
    Y ~ 0*X
  level: 2
    X ~~ 1*X
    Y ~ 3*M"
  set.seed(5); d <- quiet(m2, 30, 4)
  expect_equal(d$b0_Y, 3 * (2 * d$b0_X))
})

test_that("size works as a predictor and products work at both levels", {
  set.seed(6)
  d <- quiet("
  level: 1
    Y ~ 2*A:B
  level: 2
    Y ~ -1*size + 3*C:W", 20, \(k) rpois(k, 9))
  expect_equal(d$Y, 2 * d$A * d$B - d$size + 3 * d$C * d$W + d$e_Y)
})

test_that("assumed values are reported", {
  expect_message(sim_multilevel("level: 1\n Y ~ s*X\nlevel: 2\n s ~ 1*1 + 1*C", 3, 2),
                 "level-1 .*X, Y.*level-2 .*C.*slope variance = 0: X, Y, s|level-1 .*X, Y.*level-2 .*C.*slope variance = 0: s, X, Y")
})

test_that("bad models are refused", {
  bad <- function(model, msg) expect_error(quiet(model, 3, 2), msg)
  bad("level: 1\n Y ~ X", "coefficient")
  bad("Y ~ 1*X", "Start the model")
  bad("level: 3\n Y ~ 1*X", "supported")
  bad("level: 1\n Y ~ s*X", "nothing specified")
  bad("level: 1\n Y ~ 1*X\n X ~ 1*Y", "feedback loop")
  bad("level: 1\n Y ~ 1*X\nlevel: 2\n C ~ 1*W\n W ~ 1*C", "feedback loop")
  bad("level: 1\n Y ~ 1*X + 2*X", "twice")
  bad("level: 1\n Y ~ 1*X\n Y ~~ -2*Y", "Negative variance")
  bad("level: 1\n Y ~ 1*X\n Y ~~ 2*X", "not possible together")
  bad("level: 1\n Y ~ 1*size", "only be used in level 2")
  bad("level: 1\n Y ~ 1*X\nlevel: 2\n size ~ 1*C", "own equation")
  bad("level: 1\n Y ~ 1*(X", "Could not read")
  expect_error(quiet(tiny, 2.5, 2), "whole number")
})
