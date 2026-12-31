# From Item Scores to Multilevel Models

The variables that simlevels simulates have no measurement error. Real
test scores do. Researchers give students a test, score the items, and
use the scores in place of the abilities that the test measures.

This vignette simulates that whole process:

1.  Simulate true abilities with simlevels.
2.  Simulate item scores from the abilities with the
    [mirt](https://github.com/philchalmers/mirt) package.
3.  Score the tests, as a researcher would.
4.  Fit a multilevel model to the scores, and compare the estimates with
    the truth.

``` r

library(simlevels)
```

## Simulate true abilities

In item response theory, an ability usually has a mean of 0 and a
variance of 1. If the variables in the model have the same scale, they
can be used in mirt as they are.

Here, students’ vocabulary affects their reading, and so does the
conscientiousness of the class’s teacher:

``` r

m <- ml_model('
level: student
  Reading ~ .4*Vocab
level: class
  Reading ~ .2*Consc
  Reading ~~ .1*Reading
  Vocab   ~~ .2*Vocab
', standardized = TRUE)
#> Residual variances that give every variable a total variance of 1:
#>   at the student level: Reading = 0.7, Vocab = 0.8
#>   at the class level: Consc = 1
```

With `standardized = TRUE`, every variable has a mean of 0 and a total
variance of 1. The message lists the residual variances that make this
true. For example, vocabulary has a variance of .2 between classes, so
its variance within classes is .8.

``` r

d <- sim_multilevel(m, n = list(class = 200, student = 20), errors = FALSE)
d
#> # A tibble: 4,000 × 5
#>    class Reading  Vocab Consc n_student
#>    <int>   <dbl>  <dbl> <dbl>     <int>
#>  1     1  -1.68  -0.266 0.294        20
#>  2     1  -0.950 -1.70  0.294        20
#>  3     1  -2.34  -0.607 0.294        20
#>  4     1   0.479 -0.807 0.294        20
#>  5     1  -0.426 -1.33  0.294        20
#>  6     1  -2.17  -2.98  0.294        20
#>  7     1  -1.70  -1.39  0.294        20
#>  8     1  -1.48  -1.64  0.294        20
#>  9     1  -1.31  -0.630 0.294        20
#> 10     1  -1.70  -1.16  0.294        20
#> # ℹ 3,990 more rows
```

## Simulate item scores

The function below makes a test of `k` items, each scored 0, 1, 2, or 3.
It uses the *graded response model*, in which each item has

- a *discrimination*, `a`: how strongly the item is related to the
  ability
- three *thresholds*, `b`: the ability at which a student has a 50%
  chance of scoring at least 1, at least 2, and 3

The values are drawn at random here. To simulate a real test, use its
published item parameters instead.

The abilities go in the `Theta` argument of
[`mirt::simdata()`](https://philchalmers.github.io/mirt/reference/simdata.html).
Because mirt uses intercepts instead of thresholds, `d` is `-a * b`.

``` r

make_items <- function(theta, k) {
  a <- runif(k, min = 1, max = 2)
  middle <- rnorm(k, mean = 0, sd = 0.5)
  b <- cbind(middle - 1.2, middle, middle + 1.2)
  items <- mirt::simdata(
    a = matrix(a),
    d = -a * b,
    itemtype = "graded",
    Theta = matrix(theta)
  )
  colnames(items) <- paste0("item_", seq_len(k))
  items
}

reading_items <- make_items(d$Reading, k = 8)
vocab_items <- make_items(d$Vocab, k = 8)
head(reading_items)
#>      item_1 item_2 item_3 item_4 item_5 item_6 item_7 item_8
#> [1,]      0      1      0      0      0      0      0      0
#> [2,]      2      1      0      0      0      2      0      0
#> [3,]      0      0      0      0      0      1      0      1
#> [4,]      1      2      3      2      2      2      2      2
#> [5,]      1      2      0      0      0      1      2      2
#> [6,]      1      0      0      0      0      0      1      0
```

The rows are in the same order as the students in `d`. This is all that
a researcher would have, along with the class IDs and what is known
about the classes.

## Score the tests

A researcher could add up the item scores, or estimate the abilities
with an item response model. This function does the second. It fits a
graded response model and gets each student’s *expected a posteriori*
(EAP) score, which is the default in mirt:

``` r

score_test <- function(items) {
  fit <- mirt::mirt(items, model = 1, itemtype = "graded", verbose = FALSE)
  as.vector(mirt::fscores(fit, method = "EAP"))
}

d_scores <- d
d_scores$Reading <- score_test(reading_items)
d_scores$Vocab <- score_test(vocab_items)
```

The correlations of the scores with the true abilities are high:

``` r

round(
  c(
    Reading = cor(d_scores$Reading, d$Reading),
    Vocab = cor(d_scores$Vocab, d$Vocab)
  ),
  2
)
#> Reading   Vocab 
#>    0.92    0.91
```

## Fit the multilevel model

We fit the same model twice: once to the true abilities, which only a
simulation has, and once to the scores.

``` r

f <- get_formula(m, "Reading")
f
#> Reading ~ Vocab + Consc + (1 | class)
fits <- list(
  "True abilities" = lme4::lmer(f, data = d),
  "8 items" = lme4::lmer(f, data = d_scores)
)
```

[`apa_population()`](https://wjschne.github.io/simlevels/reference/apa_population.md)
puts the estimates side by side, next to the population values:

``` r

apa_population(m, fit = fits)
```

| Variable            | Population | True abilities |     | 8 items |
|---------------------|------------|----------------|-----|---------|
|                     |            | B              |     | B       |
| Fixed effects       |            |                |     |         |
| Constant            | 0.00       | 0.00           |     | 0.01    |
| Vocab               | 0.40       | 0.41           |     | 0.33    |
| Consc               | 0.20       | 0.17           |     | 0.13    |
| Random effects (SD) |            |                |     |         |
| Class               |            |                |     |         |
| Constant            | 0.32       | 0.34           |     | 0.28    |
| Residual            | 0.84       | 0.85           |     | 0.81    |

Table 1: Estimates From True Abilities and Test Scores

With the true abilities, the estimates are near the population values.
With the scores, the effect of vocabulary is too small, even though the
scores are highly correlated with the abilities.

Which scores cause the problem? To find out, we can replace one variable
at a time and look at the effect of vocabulary:

``` r

get_effect <- function(data) {
  lme4::fixef(lme4::lmer(f, data = data))[["Vocab"]]
}
vocab_only <- reading_only <- d
vocab_only$Vocab <- d_scores$Vocab
reading_only$Reading <- d_scores$Reading
round(
  c(
    true_abilities = get_effect(d),
    vocab_scores = get_effect(vocab_only),
    reading_scores = get_effect(reading_only),
    both = get_effect(d_scores)
  ),
  2
)
#> true_abilities   vocab_scores reading_scores           both 
#>           0.41           0.39           0.35           0.33
```

Most of the bias comes from the *reading* scores. EAP scores are pulled
toward the mean, more so for short tests, so they vary less than the
abilities do. Effects on an outcome with less variability are smaller.
The effect of `Consc` and the standard deviations shrink for the same
reason.

The vocabulary scores are pulled toward the mean, too, but for a
predictor, this nearly makes up for the measurement error. That is a
property of EAP scores, not of scores in general. With sum scores, for
example, measurement error in a predictor makes its effect smaller.

## Would a longer test help?

Longer tests have less measurement error. Here are the same students
with tests of 30 items:

``` r

d_long <- d
d_long$Reading <- score_test(make_items(d$Reading, k = 30))
d_long$Vocab <- score_test(make_items(d$Vocab, k = 30))
fits[["30 items"]] <- lme4::lmer(f, data = d_long)
```

``` r

apa_population(m, fit = fits)
```

| Variable            | Population | True abilities |     | 8 items |     | 30 items |
|---------------------|------------|----------------|-----|---------|-----|----------|
|                     |            | B              |     | B       |     | B        |
| Fixed effects       |            |                |     |         |     |          |
| Constant            | 0.00       | 0.00           |     | 0.01    |     | 0.01     |
| Vocab               | 0.40       | 0.41           |     | 0.33    |     | 0.38     |
| Consc               | 0.20       | 0.17           |     | 0.13    |     | 0.16     |
| Random effects (SD) |            |                |     |         |     |          |
| Class               |            |                |     |         |     |          |
| Constant            | 0.32       | 0.34           |     | 0.28    |     | 0.32     |
| Residual            | 0.84       | 0.85           |     | 0.81    |     | 0.83     |

Table 2: Estimates From Shorter and Longer Tests

The effect of vocabulary is closer to its population value of .4.

## Ideas for a simulation study

One data set shows what can happen, but not how often or how much on
average. To find out, simulate many data sets with the `reps` argument
of
[`sim_multilevel()`](https://wjschne.github.io/simlevels/reference/sim_multilevel.md),
and repeat these steps for each one (see
[`vignette("simlevels")`](https://wjschne.github.io/simlevels/articles/simlevels.md)).
You could compare

- tests of different lengths, or with items that are too easy or too
  hard
- sum scores and EAP scores
- designs with more classes and fewer items, or the reverse
- methods that take measurement error into account

------------------------------------------------------------------------

*Drafted with AI assistance (Claude Opus 5.6, Anthropic). Reviewed and
edited by W. Joel Schneider, CEHD, Temple University.*
