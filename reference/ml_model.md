# Read a multilevel path model

Reads a multilevel path model in lavaan syntax and checks that data can
be simulated from it.

## Usage

``` r
ml_model(m, family = NULL)
```

## Arguments

- m:

  model syntax as a single string, or an `ml_model`, which is returned
  as is

- family:

  list of the families of binary and count variables, named by variable
  (see Details). All other variables are normal.

## Value

An object of class `ml_model`: a list with

- `levels`: names of the levels, lowest first

- `variables`: a tibble of the variables and random slopes, and the
  level where each belongs

- `terms`: a tibble with one row for each term of the equations

- `cov`: a list of the covariance matrix of the residuals at each level

- `assumed`: a tibble of the variances that were not specified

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

To subtract, add a negative value: `Y ~ 10*1 + -4*X`.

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
```
