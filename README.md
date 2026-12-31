

<!-- README.md is generated from README.qmd. Please edit that file -->

# simlevels

<!-- badges: start -->

[![Lifecycle:
experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![R-CMD-check](https://github.com/wjschne/simlevels/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/wjschne/simlevels/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

The simlevels package simulates multilevel data, such as students in
classes in schools, or occasions in people. Write the model as a set of
equations, say how many units there are at each level, and get a data
set in which the equations are true.

- **Students** can see what each part of a multilevel model does to
  data.
- **Methodologists** can simulate many data sets from one model.

Models can have any number of nested levels, random slopes, interactions
within and across levels, polynomials, predictors with their own
equations, and binary, ordinal, and count variables. In a standardized
model, every normal variable has a mean of 0 and a total variance of 1,
and the residual variances are solved for.

## Installation

Install simlevels from GitHub:

``` r
# install.packages("pak")
pak::pak("wjschne/simlevels")
```

## Example

Students’ vocabulary predicts their reading scores. In classes with more
conscientious teachers, reading scores are higher and depend less on
vocabulary. Each level has its own equations, in the syntax of the
[lavaan](https://lavaan.ugent.be/) package:

``` r
library(simlevels)

m <- ml_model('
level: student
  Reading ~ rv("s_vocab")*Vocab
  Reading ~~ 2500*Reading
  Vocab   ~~ 1*Vocab
level: class
  Reading ~ 500*1 + 20*Consc
  s_vocab ~ 30*1 + -4*Consc
  Consc   ~~ 1*Consc
  Reading ~~ 625*Reading
  s_vocab ~~ 100*s_vocab
  Reading ~~ cor(-.4)*s_vocab
')
```

The slope of `Vocab` is random. It is named `s_vocab`, and it has its
own equation at the class level.

Simulate 100 classes of 25 students:

``` r
d <- sim_multilevel(m, n = list(class = 100, student = 25))
d
#> # A tibble: 2,500 × 9
#>    class Reading  Vocab Consc n_student s_vocab u_Reading_class u_s_vocab_class
#>    <int>   <dbl>  <dbl> <dbl>     <int>   <dbl>           <dbl>           <dbl>
#>  1     1    504.  0.963 -1.20        25    29.3            25.5           -5.47
#>  2     1    544. -0.409 -1.20        25    29.3            25.5           -5.47
#>  3     1    472. -0.785 -1.20        25    29.3            25.5           -5.47
#>  4     1    485. -0.713 -1.20        25    29.3            25.5           -5.47
#>  5     1    554.  0.668 -1.20        25    29.3            25.5           -5.47
#>  6     1    652.  0.854 -1.20        25    29.3            25.5           -5.47
#>  7     1    571.  1.11  -1.20        25    29.3            25.5           -5.47
#>  8     1    543. -0.318 -1.20        25    29.3            25.5           -5.47
#>  9     1    488. -0.284 -1.20        25    29.3            25.5           -5.47
#> 10     1    531.  0.187 -1.20        25    29.3            25.5           -5.47
#> # ℹ 2,490 more rows
#> # ℹ 1 more variable: e_Reading <dbl>
```

The data include the true slopes, random effects, and residuals, which
real data never have.

`get_formula()` writes the formula for lme4, and `get_parameters()` gets
the population values to compare with the estimates:

``` r
fit <- lme4::lmer(get_formula(m, "Reading"), data = d)
p <- get_parameters(m, "Reading")
data.frame(
  population = p$value[p$type == "fixed"],
  estimate = round(lme4::fixef(fit), 1)
)
#>             population estimate
#> (Intercept)        500    499.9
#> Vocab               30     28.5
#> Consc               20     23.9
#> Vocab:Consc         -4     -5.6
```

## Learn more

- [Getting
  started](https://wjschne.github.io/simlevels/articles/simlevels.html):
  cluster sizes that vary, path models, three levels, growth over time,
  autocorrelated residuals, binary, count, and ordinal outcomes,
  standardized models, and simulation studies
- [From item scores to multilevel
  models](https://wjschne.github.io/simlevels/articles/item-scores.html):
  add measurement error by simulating the items of a test
- [Simulating missing
  data](https://wjschne.github.io/simlevels/articles/missing-data.html):
  values that are missing completely at random, at random, or not at
  random, and dropout

------------------------------------------------------------------------

*Drafted with AI assistance (Claude Opus 5.6, Anthropic). Reviewed and
edited by W. Joel Schneider, CEHD, Temple University.*
