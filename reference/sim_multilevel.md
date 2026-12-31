# Simulate multilevel data

Simulates data from a multilevel path model with any number of nested
levels. All the variables are simulated in one call, whatever the order
of the equations.

## Usage

``` r
sim_multilevel(
  m,
  n,
  values = NULL,
  reps = 1,
  errors = TRUE,
  center = FALSE,
  min_size = 1
)
```

## Arguments

- m:

  model syntax or an
  [`ml_model()`](https://wjschne.github.io/simlevels/reference/ml_model.md).
  To simulate from one model repeatedly, make the
  [`ml_model()`](https://wjschne.github.io/simlevels/reference/ml_model.md)
  first, so that it is checked only once.

- n:

  list of sizes, named by level (see Details)

- values:

  list of values for variables that have no equation, named by variable
  (see Details). Default is `NULL`: all are normal.

- reps:

  number of data sets. Default is `1`.

- errors:

  include random slopes, random effects, and residuals? Default is
  `TRUE`.

- center:

  center predictors on their true cluster means? Default is `FALSE` (see
  Details).

- min_size:

  smallest number of units in a cluster. Default is `1`.

## Value

A tibble with one row for each unit of the lowest level. Its columns are

- `rep`: the number of the data set, if `reps` is more than 1

- an ID for each level but the lowest, named by level and highest first.
  IDs are unique within a data set.

- the variables

- `n_` and the name of a level: the number of its units in the cluster

- if `errors = TRUE`, the random slopes, by name; the random effect of
  `Y` at the class level as `u_Y_class`; the residual of an outcome `Y`
  at the level where it belongs as `e_Y`; and what the equations of a
  binary, ordinal, or count variable `Y` add up to (e.g., the log odds)
  as `eta_Y`. Those that do not vary are left out.

## Details

**Sizes.** `n` has one entry for each level of the model, named by
level. For the highest level, it is the number of units. For each lower
level, it is the number of units in each cluster of the level above:

- a number, if every cluster has the same size

- a vector with one size for each cluster

- a function that is given the number of clusters and returns a size for
  each, such as `\(k) rpois(k, 28)`

Sizes are rounded, and those below `min_size` are raised to it, with a
message.

**Supplied values.** Variables without an equation are normal unless
`values` has an entry for them, such as times or treatment groups. An
entry is

- a function that is given the number of units in a cluster and returns
  a value for each, such as `\(k) seq_len(k) - 1` for times 0, 1, 2, and
  so on. It is called once for each cluster of the level above. For a
  variable at the highest level, it is called once, with the number of
  units there.

- a vector with the values of the units in every cluster, such as `0:5`,
  if all clusters have that size. For a variable at the highest level,
  it has one value for each unit.

Values must be numbers. A variable with supplied values cannot have a
variance, covariance, or equation in the model. It cannot be a predictor
at a level above its own, because its true cluster means are not known.

**Predictors from lower levels.** When a variable of a lower level
predicts something at a higher level, the predictor is its true
(expected) cluster mean, not the mean of the units that were simulated.
By default, a variable also predicts as a raw score at its own level, so
that its effect at a higher level is a *contextual* effect: what the
cluster mean adds to the effect of the unit's own score. With
`center = TRUE`, predictors are centered on their true cluster means in
the next level up (except cluster sizes, supplied values, and binary,
ordinal, and count variables), so that the effect at a higher level is
the *between-cluster* effect.

**Standardized models.** The residual variances that give every variable
a total variance of 1 depend on `center`. They are solved for again if
`center = TRUE`, so they can differ from those in the model, which are
for `center = FALSE`. Variables in `values` must be named in the
`supplied` argument of
[`ml_model()`](https://wjschne.github.io/simlevels/reference/ml_model.md),
because the variances depend on them.

**Singular fits.** A mixed model has a singular fit if an estimated
variance of a random effect is 0, or if random effects are estimated to
be perfectly correlated. A warning says so if at least 25% of data sets
from a design are likely to have one, for any outcome with random
effects. The percentage is an approximation for the model in
[`get_formula()`](https://wjschne.github.io/simlevels/reference/get_formula.md),
fitted with [`lme4::lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html) or
[`lme4::glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html), and is
worked out from the first data set. The data are not affected. To turn
off only this warning, use
`suppressWarnings(..., classes = "simlevels_singular")`. There is no
check with `center = TRUE`, of clusters that all have one unit, or of
outcomes with autocorrelated residuals.

**Many data sets.** `reps` data sets are held in memory at once. For
large studies, use `errors = FALSE`, or simulate in batches.

## Examples

``` r
m <- ml_model('
  level: student
    Reading ~ rv("s_vocab")*Vocab
    Reading ~~ 2500*Reading
    Vocab ~~ 1*Vocab
  level: class
    Reading ~ 500*1 + 20*Consc
    s_vocab ~ 30*1 + -4*Consc
    Consc ~~ 1*Consc
    Vocab ~~ 0*Vocab
    Reading ~~ 625*Reading + cor(-.4)*s_vocab
    s_vocab ~~ 100*s_vocab
')

# 20 classes of the same size
sim_multilevel(m, n = list(class = 20, student = 25))
#> # A tibble: 500 × 9
#>    class Reading   Vocab  Consc n_student s_vocab u_Reading_class
#>    <int>   <dbl>   <dbl>  <dbl>     <int>   <dbl>           <dbl>
#>  1     1    596.  0.315  0.0111        25    41.4           -31.2
#>  2     1    495.  0.481  0.0111        25    41.4           -31.2
#>  3     1    362. -0.836  0.0111        25    41.4           -31.2
#>  4     1    543.  0.0523 0.0111        25    41.4           -31.2
#>  5     1    356. -0.952  0.0111        25    41.4           -31.2
#>  6     1    444. -1.49   0.0111        25    41.4           -31.2
#>  7     1    498.  0.344  0.0111        25    41.4           -31.2
#>  8     1    425. -0.646  0.0111        25    41.4           -31.2
#>  9     1    563.  1.53   0.0111        25    41.4           -31.2
#> 10     1    459. -0.600  0.0111        25    41.4           -31.2
#> # ℹ 490 more rows
#> # ℹ 2 more variables: u_s_vocab_class <dbl>, e_Reading <dbl>

# Random class sizes
sim_multilevel(m, n = list(class = 20, student = \(k) rpois(k, 25)))
#> # A tibble: 530 × 9
#>    class Reading   Vocab Consc n_student s_vocab u_Reading_class u_s_vocab_class
#>    <int>   <dbl>   <dbl> <dbl>     <int>   <dbl>           <dbl>           <dbl>
#>  1     1    544. -0.394  0.710        30    44.9           -6.34            17.8
#>  2     1    568.  0.0332 0.710        30    44.9           -6.34            17.8
#>  3     1    424.  0.529  0.710        30    44.9           -6.34            17.8
#>  4     1    391. -3.07   0.710        30    44.9           -6.34            17.8
#>  5     1    568.  1.42   0.710        30    44.9           -6.34            17.8
#>  6     1    520. -0.331  0.710        30    44.9           -6.34            17.8
#>  7     1    593.  1.76   0.710        30    44.9           -6.34            17.8
#>  8     1    464.  1.02   0.710        30    44.9           -6.34            17.8
#>  9     1    501. -1.04   0.710        30    44.9           -6.34            17.8
#> 10     1    524. -0.0347 0.710        30    44.9           -6.34            17.8
#> # ℹ 520 more rows
#> # ℹ 1 more variable: e_Reading <dbl>

# Growth over 5 occasions, with half of the people in a treatment group
growth <- ml_model('
  level: occasion
    Score ~ rv("s_time")*time
    Score ~~ 9*Score
  level: person
    Score ~ 50*1
    s_time ~ 2*1 + 3*treatment
    Score ~~ 25*Score
    s_time ~~ 1*s_time
')
#> Variances not specified, so assumed:
#>   1 at the occasion level: time
#>   0 at the person level: time
#>   1 at the person level: treatment
sim_multilevel(
  growth,
  n = list(person = 40, occasion = 5),
  values = list(time = 0:4, treatment = rep(0:1, 20))
)
#> # A tibble: 200 × 9
#>    person Score  time treatment n_occasion s_time u_Score_person u_s_time_person
#>     <int> <dbl> <dbl>     <dbl>      <int>  <dbl>          <dbl>           <dbl>
#>  1      1  49.6     0         0          5   3.03         -0.964           1.03 
#>  2      1  56.5     1         0          5   3.03         -0.964           1.03 
#>  3      1  50.5     2         0          5   3.03         -0.964           1.03 
#>  4      1  59.0     3         0          5   3.03         -0.964           1.03 
#>  5      1  61.5     4         0          5   3.03         -0.964           1.03 
#>  6      2  48.1     0         1          5   4.27          1.76           -0.729
#>  7      2  57.4     1         1          5   4.27          1.76           -0.729
#>  8      2  61.8     2         1          5   4.27          1.76           -0.729
#>  9      2  65.6     3         1          5   4.27          1.76           -0.729
#> 10      2  71.1     4         1          5   4.27          1.76           -0.729
#> # ℹ 190 more rows
#> # ℹ 1 more variable: e_Score <dbl>

# Three data sets
sim_multilevel(m, n = list(class = 20, student = 25), reps = 3, errors = FALSE)
#> # A tibble: 1,500 × 6
#>      rep class Reading  Vocab  Consc n_student
#>    <int> <int>   <dbl>  <dbl>  <dbl>     <int>
#>  1     1     1    488. -0.108 -0.119        25
#>  2     1     1    492.  1.84  -0.119        25
#>  3     1     1    351.  0.123 -0.119        25
#>  4     1     1    483. -0.147 -0.119        25
#>  5     1     1    525.  1.43  -0.119        25
#>  6     1     1    504.  0.106 -0.119        25
#>  7     1     1    338. -0.503 -0.119        25
#>  8     1     1    345. -2.51  -0.119        25
#>  9     1     1    434.  0.441 -0.119        25
#> 10     1     1    547.  2.18  -0.119        25
#> # ℹ 1,490 more rows
```
