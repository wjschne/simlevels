# Get the population values of a model

Gets the values in a multilevel path model as a tibble: either those of
every equation, as they were written, or those of the mixed model of one
outcome, to compare with estimates from
[`lme4::lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html).

## Usage

``` r
get_parameters(m, outcome = NULL)
```

## Arguments

- m:

  model syntax or an
  [`ml_model()`](https://wjschne.github.io/simlevels/reference/ml_model.md)

- outcome:

  `NULL` (the default) for the values of every equation, or the name of
  an outcome for the values of its mixed model

## Value

A tibble. If `outcome` is `NULL`, it has one row for each value, with
the columns

- `level`: name of the level

- `outcome`: the variable or random slope that the equation is about

- `type`: `"threshold"`, `"mean"` (or intercept), `"effect"`,
  `"variance"`, `"covariance"`, or `"autocorrelation"`. Variances and
  covariances are of residuals if the outcome has predictors.

- `term`: the threshold (e.g., `"t1"`), the predictor, the other
  variable of a covariance, or the time variable of an autocorrelation

- `value`

If `outcome` is a variable, it has one row for each parameter of the
model in
[`get_formula()`](https://wjschne.github.io/simlevels/reference/get_formula.md),
named as lme4 names them, with the columns

- `type`: `"threshold"` (named as
  [`ordinal::clmm()`](https://rdrr.io/pkg/ordinal/man/clmm.html) does,
  e.g., `"1|2"`), `"fixed"`, `"variance"`, `"covariance"`, or
  `"autocorrelation"`

- `group`: level of a random effect, or `"Residual"`. Binary, ordinal,
  and count outcomes have no residual variance.

- `term`: the term, and `term2` for the second term of a covariance or
  the time variable of an autocorrelation

- `value`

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
get_parameters(m)
#> # A tibble: 11 × 5
#>    level   outcome type       term    value
#>    <chr>   <chr>   <chr>      <chr>   <dbl>
#>  1 student Reading variance   NA       2500
#>  2 student Vocab   variance   NA          1
#>  3 class   Reading mean       NA        500
#>  4 class   Reading effect     Consc      20
#>  5 class   s_vocab mean       NA         30
#>  6 class   s_vocab effect     Consc      -4
#>  7 class   Consc   variance   NA          1
#>  8 class   Reading variance   NA        625
#>  9 class   Vocab   variance   NA          0
#> 10 class   s_vocab variance   NA        100
#> 11 class   Reading covariance s_vocab  -100
get_parameters(m, "Reading")
#> # A tibble: 8 × 5
#>   type       group    term        term2 value
#>   <chr>      <chr>    <chr>       <chr> <dbl>
#> 1 fixed      NA       (Intercept) NA      500
#> 2 fixed      NA       Vocab       NA       30
#> 3 fixed      NA       Consc       NA       20
#> 4 fixed      NA       Vocab:Consc NA       -4
#> 5 variance   class    (Intercept) NA      625
#> 6 variance   class    Vocab       NA      100
#> 7 covariance class    (Intercept) Vocab  -100
#> 8 variance   Residual NA          NA     2500
```
