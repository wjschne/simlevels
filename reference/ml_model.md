# Read a multilevel path model

Reads a multilevel path model in lavaan syntax and checks that data can
be simulated from it.

## Usage

``` r
ml_model(m, family = NULL, standardized = FALSE, supplied = NULL)
```

## Arguments

- m:

  model syntax as a single string, or an `ml_model`, which is returned
  as is

- family:

  list of the families of binary and count variables, named by variable
  (see Details). All other variables are normal.

- standardized:

  does every normal variable have a total variance of 1? Default is
  `FALSE` (see Details).

- supplied:

  names of the variables with values that will be supplied to
  [`sim_multilevel()`](https://wjschne.github.io/simlevels/reference/sim_multilevel.md)
  (see Details). This is needed only if the model is standardized.
  Otherwise, it leaves their variances out of the model and its
  messages.

## Value

An object of class `ml_model`: a list with

- `levels`: names of the levels, lowest first

- `variables`: a tibble of the variables and random slopes, and the
  level where each belongs

- `terms`: a tibble with one row for each term of the equations

- `cov`: a list of the covariance matrix of the residuals at each level

- `ar`: a tibble of the autocorrelations of residuals

- `assumed`: a tibble of the variances that were not specified

- `family`: a tibble of the binary, ordinal, and count variables

- `thresholds`: a tibble of the thresholds of ordinal variables

- `standardized`: is the model standardized?

- `supplied`: names of the variables with supplied values

- `text`: the model syntax

## Details

**Levels.** The model has a block of equations for each level, from
lowest to highest. Each starts with the name of its level (e.g.,
`level: student`).

**Equations.** Every term needs a value.

|  |  |
|----|----|
| Syntax | Meaning |
| `Y ~ 10*1` | Mean or intercept |
| `Y ~ 0.5*X` | Effect of `X` |
| `Y ~ 0.5*X:Z` | Interaction |
| `Y ~ 0.5*X:X` | Quadratic effect (`X:X:X` for a cubic effect) |
| `Y ~ rv("s")*X` | Random slope named `s`, with its own equation at a higher level |
| `Y ~~ 2*Y` | Variance, or residual variance if `Y` has predictors |
| `Y ~~ 0.3*X` | Covariance (of residuals) |
| `Y ~~ cor(.3)*X` | Correlation (of residuals). This is not lavaan syntax. |
| `Y ~~ ar(.5)*Y` | Autocorrelation (of residuals). This is not lavaan syntax. |

To subtract, add a negative value: `Y ~ 10*1 + -4*X`. An ordinal
variable has thresholds, as in `Y | -1*t1 + 1*t2`.

**Where variables belong.** A variable belongs to the lowest level where
it appears. Its equations at higher levels describe its random
intercept. For example, if `Y` is in the equations of students, then
`Y ~ 20*C` at the class level is the effect of `C` on the class
intercepts of `Y`.

**Cross-level interactions** are effects on a random slope. For example,
in `s ~ 30*1 + -4*C`, the mean slope is 30, and it is 4 lower for each
point of `C`.

**Binary and count variables** are named in `family`, as in
`list(Passed = binomial, Absences = poisson)`. As in
[`glm()`](https://rdrr.io/r/stats/glm.html), their equations are about a
function of the expected value: by default, the log odds of a binary
variable (0 or 1) and the log of a count's mean. To use another link,
give the family with its link, as in `poisson("identity")`. The links
are logit, probit, cloglog, cauchit, and log for `binomial`, and log,
identity, and sqrt for `poisson`.

These variables have no residual variance, because it depends on the
expected value. They can have random intercepts and slopes, and they can
predict other variables at their own level. They cannot be predictors at
a higher level yet, which would need their true cluster means.

**Ordinal variables**, such as ratings, have thresholds in the model
instead of an intercept. With `Rating | -1*t1 + 0*t2 + 1.5*t3`, `Rating`
has the values 1, 2, 3, and 4: one more than the number of thresholds.
Thresholds must increase. The first is the log odds of a 1, the second
is the log odds of a 1 or 2, and so on, for a unit whose predictors and
random effects are 0. Here, the probability of a 1 is `plogis(-1)` =
.27, and that of a 1 or 2 is `plogis(0)` = .5. Positive effects make
higher values more likely, as in
[`ordinal::clmm()`](https://rdrr.io/pkg/ordinal/man/clmm.html) and
[`MASS::polr()`](https://rdrr.io/pkg/MASS/man/polr.html).

The link is the logit. To use another, give the variable a binomial
family with that link, as in `list(Rating = binomial("probit"))`. The
links are logit, probit, and cauchit. With the probit link, the model is
the same as lavaan's: a normal variable with a residual variance of 1 is
cut at the thresholds. In other ways, ordinal variables are like binary
ones: they have no residual variance, and can predict other variables
only at their own level. As predictors, their values are the numbers 1,
2, 3, and so on.

**Autocorrelated residuals.** In longitudinal data, residuals that are
close in time are often alike. With `Y ~~ 2*Y + ar(.5)*Y`, the residuals
of `Y` have a variance of 2, and

- those of neighboring units correlate .5, those that are 2 units apart
  correlate .5^2 = .25, and so on. The units are in the order of the
  rows, within each cluster of the level above.

- with a time variable, as in `ar(.5, time)`, residuals correlate .5 if
  they are 1 unit of time apart, and .5^3 = .125 if they are 3 apart.
  This suits occasions that are not evenly spaced. The time variable
  must have different values within each cluster.

This is a first-order autoregressive structure. It does not change the
variance of the residuals. Random intercepts and slopes can have it,
too, at the level where they vary. At the highest level, all the units
are one series.

**Standardized models.** With `standardized = TRUE`, every normal
variable has a mean of 0 and a total variance of 1, over the units of
the level where it belongs. For example, the scores of students vary
within and between classes, and the two variances add up to 1. Then

- The residual variance of each variable at the level where it belongs
  is solved for, so it cannot be specified. A message lists these
  variances.

- Intercepts are solved for, too. They are 0 in most models. Powers and
  some cross-level interactions would give an outcome a mean that is not
  0, so it gets an intercept that makes up for it.

- Variances at higher levels can be specified, and are 0 if they are
  not. For a variable without predictors, the variance at the class
  level is the proportion of its variance that is between classes.

- Effects are in units of the *total* standard deviations of the
  variables. Software that standardizes each level separately, such as
  Mplus, gives different values.

- The means and variances of random slopes are not changed. A slope with
  a mean of .3 and a variance of .04 has an *SD* of .2, in the same
  units as other effects.

- It is an error if a variable's predictors and its variances at higher
  levels already give it a variance of more than 1.

Binary, ordinal, and count variables are not standardized. Their
equations are about the log odds or the log of the mean, as always, and
can have intercepts and random slopes. An effect on them is for a
predictor that is 1 total standard deviation higher. They cannot predict
standardized variables or their random slopes yet, and neither can
cluster sizes.

**Supplied values.** Variables such as times and treatment groups can
have values that you give to
[`sim_multilevel()`](https://wjschne.github.io/simlevels/reference/sim_multilevel.md).
Name them in `supplied`, so that the model has no variances for them. In
a standardized model, they keep their own units, and the other variables
have means of 0 and total variances of 1 *when all supplied values are
0*. For example, if a treatment group is 1 and a control group is 0, an
effect of .5 is half of the standard deviation within a group. If scores
change over time, their mean and variance are 0 and 1 at time 0, and can
differ at other times. To standardize scores at another time, make it
time 0.

**Cluster sizes** can be predictors. The number of students in a class
is `n_student`, which belongs to the class level.

**Defaults.** Means are 0. Variances are 1, except those of random
intercepts and slopes, which are 0. A message lists variances that were
not specified.

## Examples

``` r
ml_model('
  level: student
    Reading ~ rv("s_vocab")*Vocab
    Reading ~~ 2500*Reading
    Vocab ~~ 1*Vocab
  level: class
    Reading ~ 500*1 + 20*Consc
    s_vocab ~ 30*1 + -4*Consc
    Consc ~~ 1*Consc
    Reading ~~ 625*Reading + cor(-.4)*s_vocab
    s_vocab ~~ 100*s_vocab
')
#> Variances not specified, so assumed:
#>   0 at the class level: Vocab
#> <ml_model> 2 levels: student < class
#> 
#> student
#>   Variables: Reading, Vocab
#>   Reading = s_vocab*Vocab
#>   Residual SD: Reading = 50, Vocab = 1
#> 
#> class
#>   Variables: Consc
#>   Random slopes: s_vocab
#>   Reading = 500 + 20*Consc
#>   s_vocab = 30 - 4*Consc
#>   Residual SD: Consc = 1, Reading = 25, s_vocab = 10
#>   Residual correlations: Reading with s_vocab = -0.4

# Every variable has a total variance of 1
ml_model('
  level: student
    Reading ~ .4*Vocab
  level: class
    Reading ~ .2*Consc
    Reading ~~ .1*Reading
    Vocab ~~ .2*Vocab
', standardized = TRUE)
#> Residual variances that give every variable a total variance of 1:
#>   at the student level: Reading = 0.7, Vocab = 0.8
#>   at the class level: Consc = 1
#> <ml_model> 2 levels: student < class (standardized)
#> 
#> student
#>   Variables: Reading, Vocab
#>   Reading = 0.4*Vocab
#>   Residual SD: Reading = 0.837, Vocab = 0.894
#> 
#> class
#>   Variables: Consc
#>   Reading = 0.2*Consc
#>   Residual SD: Consc = 1, Reading = 0.316, Vocab = 0.447

# Scores have a variance of 1 at time 0 in the control group
ml_model('
  level: occasion
    Score ~ rv("s_time")*time
  level: person
    Score ~ .5*treatment
    s_time ~ .3*1
    Score ~~ .5*Score
    s_time ~~ .04*s_time
', standardized = TRUE, supplied = c("time", "treatment"))
#> Residual variances that give normal variables a total variance of 1 when time and treatment are 0:
#>   at the occasion level: Score = 0.5
#> <ml_model> 2 levels: occasion < person (standardized)
#> Supplied values: time, treatment
#> 
#> occasion
#>   Variables: Score, time
#>   Score = s_time*time
#>   Residual SD: Score = 0.707
#> 
#> person
#>   Variables: treatment
#>   Random slopes: s_time
#>   Score = 0.5*treatment
#>   s_time = 0.3
#>   Residual SD: Score = 0.707, s_time = 0.2
```
