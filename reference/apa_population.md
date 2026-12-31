# Make an APA-style table of population values

Makes a table with the apa7 package: of every value in a model, of the
values in the mixed model of one outcome, or of the latter beside the
estimates of a fitted model.

## Usage

``` r
apa_population(m, outcome = NULL, fit = NULL, labels = NULL, ...)

# S3 method for class 'ml_model'
apa_parameters(fit, ..., labels = NULL)
```

## Arguments

- m:

  model syntax or an
  [`ml_model()`](https://wjschne.github.io/simlevels/reference/ml_model.md)

- outcome:

  `NULL` (the default) for the values of every equation, or the name of
  an outcome for the values of its mixed model

- fit:

  a model of `outcome` fit with
  [`lme4::lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html) or
  [`lm()`](https://rdrr.io/r/stats/lm.html). If `outcome` is `NULL`, it
  is the outcome of `fit`.

- labels:

  named character vector of labels for variables and random slopes, such
  as `c(Consc = "Conscientiousness")`. By default, the random slope of
  `Vocab` is labeled *Vocab slope*.

- ...:

  for `apa_population()`, arguments passed to
  [`apa7::apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.html)
  with `fit`. Otherwise not used.

## Value

A tibble of class `apa7_tbl`

## Details

Variability is shown as standard deviations and correlations, as in
apa7's tables of mixed models, although models are written with
variances.
[`get_parameters()`](https://wjschne.github.io/simlevels/reference/get_parameters.md)
has the variances and covariances.

With only `m`, the table has a section for each level, and in it, the
equation of each outcome. The mean of a random slope is the *Constant*
of its equation. Effects that vary are marked *random*, and have their
own equations at a higher level. `apa7::apa_parameters(m)` gives the
same table.

With `fit`, a column of population values is added to the table from
`apa7::apa_parameters(fit)`, so
[`apa7::apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.html)
works. Terms of the fitted model that are not in the population model
have no population value.

The effects on a binary or count outcome are on the scale of its link,
such as log odds. A table with a `fit` from
[`lme4::glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html) is not
supported yet.

Tables are formatted automatically in Quarto and R Markdown documents.
Use
[`apa7::apa_flextable()`](https://wjschne.github.io/apa7/reference/apa_flextable.html)
to change how they look.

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
apa_population(m)
#> # A tibble: 17 × 2
#>    Variable                    Population
#>    <chr>                       <chr>     
#>  1 Student level               ""        
#>  2  Reading                    ""        
#>  3   Vocab                     "random"  
#>  4   Residual (*SD*)           " 50.00"  
#>  5  Vocab (*SD*)               "  1.00"  
#>  6 Class level                 ""        
#>  7  Reading                    ""        
#>  8   Constant                  "500.00"  
#>  9   Consc                     " 20.00"  
#> 10   Residual (*SD*)           " 25.00"  
#> 11  Vocab (*SD*)               "  0.00"  
#> 12  Consc (*SD*)               "  1.00"  
#> 13  Vocab slope                ""        
#> 14   Constant                  " 30.00"  
#> 15   Consc                     " −4.00"  
#> 16   Residual (*SD*)           " 10.00"  
#> 17  *r* (Reading, Vocab slope) "  −.40"  
apa_population(m, "Reading", labels = c(Consc = "Conscientiousness"))
#> # A tibble: 11 × 2
#>    Variable                   Population
#>    <chr>                      <chr>     
#>  1 Fixed effects              ""        
#>  2  Constant                  "500.00"  
#>  3  Vocab                     " 30.00"  
#>  4  Conscientiousness         " 20.00"  
#>  5  Vocab × Conscientiousness " −4.00"  
#>  6 Random effects (*SD*)      ""        
#>  7  Class                     ""        
#>  8   Constant                 " 25.00"  
#>  9   Vocab                    " 10.00"  
#> 10   *r* (Constant, Vocab)    "  −.40"  
#> 11  Residual                  " 50.00"  
# Beside estimates
d <- sim_multilevel(m, n = list(class = 40, student = 20))
fit <- lme4::lmer(get_formula(m, "Reading"), data = d)
apa_population(m, fit = fit)
#> # A tibble: 11 × 7
#>    Variable                Population `*B*`    `*SE*` `*t*`    `*df*`  `*p*`  
#>    <chr>                   <chr>      <chr>    <chr>  <chr>    <chr>   <chr>  
#>  1 Fixed effects           ""         ""       ""     ""       ""      ""     
#>  2  Constant               "500.00"   "502.37" "3.70" "135.84" "37.99" "<.001"
#>  3  Vocab                  " 30.00"   " 31.14" "2.59" " 12.00" "36.05" "<.001"
#>  4  Consc                  " 20.00"   " 24.60" "3.61" "  6.81" "38.02" "<.001"
#>  5  Vocab × Consc          " −4.00"   " −5.32" "2.52" " −2.11" "35.26" " .04 "
#>  6 Random effects (*SD*)   ""         ""       ""     ""       ""      ""     
#>  7  Class                  ""         ""       ""     ""       ""      ""     
#>  8   Constant              " 25.00"   " 19.74" ""     ""       ""      ""     
#>  9   Vocab                 " 10.00"   " 10.58" ""     ""       ""      ""     
#> 10   *r* (Constant, Vocab) "  −.40"   "  −.51" ""     ""       ""      ""     
#> 11  Residual               " 50.00"   " 50.23" ""     ""       ""      ""     
```
