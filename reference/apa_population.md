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
  [`lme4::lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html),
  [`nlme::lme()`](https://rdrr.io/pkg/nlme/man/lme.html), or
  [`lm()`](https://rdrr.io/r/stats/lm.html), or with
  [`lme4::glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html) or
  [`glm()`](https://rdrr.io/r/stats/glm.html) if it is a binary or count
  variable. If `outcome` is `NULL`, it is the outcome of `fit`. A list
  of models of the same outcome puts them side by side, with the names
  of the list as headings.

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

If `fit` is a list, such as the same model fit to complete and
incomplete data, the table has a column of estimates for each model. To
add other columns or measures of fit, use the arguments of
[`apa7::apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.html)
for lists, such as `predictor_parameters = c("Coefficient", "SE")` or
`performance_parameters = "R2"`.

The effects on a binary or count outcome are on the scale of its link,
such as log odds, and so are the estimates in apa7's column *B*. Its
columns of odds ratios (*OR*) and incidence rate ratios (*IRR*) are for
the estimates only. The family and link of `fit` must be those of the
model, because otherwise the values and the estimates would have
different scales.

For a fit from [`nlme::lme()`](https://rdrr.io/pkg/nlme/man/lme.html),
the autocorrelation of residuals has a population value if it is about
the same distances as in the model: `ar(.5)` goes with `corAR1()` or
`corAR1(form = ~ 1 | person)`, and `ar(.5, time)` goes with
`corCAR1(form = ~ time | person)`.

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
d <- sim_multilevel(m, n = list(class = 50, student = 10))
fit <- lme4::lmer(get_formula(m, "Reading"), data = d)
#> boundary (singular) fit: see help('isSingular')
apa_population(m, fit = fit)
#> # A tibble: 11 × 7
#>    Variable                Population `*B*`    `*SE*` `*t*`    `*df*`  `*p*`  
#>    <chr>                   <chr>      <chr>    <chr>  <chr>    <chr>   <chr>  
#>  1 Fixed effects           ""         ""       ""     ""       ""      ""     
#>  2  Constant               "500.00"   "496.52" "4.62" "107.52" "47.88" "<.001"
#>  3  Vocab                  " 30.00"   " 32.32" "2.79" " 11.60" "38.03" "<.001"
#>  4  Consc                  " 20.00"   " 26.44" "4.64" "  5.70" "48.06" "<.001"
#>  5  Vocab × Consc          " −4.00"   " −2.68" "2.65" " −1.01" "28.82" " .32 "
#>  6 Random effects (*SD*)   ""         ""       ""     ""       ""      ""     
#>  7  Class                  ""         ""       ""     ""       ""      ""     
#>  8   Constant              " 25.00"   " 26.99" ""     ""       ""      ""     
#>  9   Vocab                 " 10.00"   "  7.74" ""     ""       ""      ""     
#> 10   *r* (Constant, Vocab) "  −.40"   " −1.00" ""     ""       ""      ""     
#> 11  Residual               " 50.00"   " 52.00" ""     ""       ""      ""     

# Beside the estimates of several models
small <- lme4::lmer(get_formula(m, "Reading"), data = d[d$class <= 25, ])
#> boundary (singular) fit: see help('isSingular')
apa_population(m, fit = list("50 classes" = fit, "25 classes" = small))
#> # A tibble: 11 × 4
#>    Variable                Population `50 classes_*B*` `25 classes_*B*`
#>    <chr>                   <chr>      <chr>            <chr>           
#>  1 Fixed effects           ""         ""               ""              
#>  2  Constant               "500.00"   "496.52"         "492.70"        
#>  3  Vocab                  " 30.00"   " 32.32"         " 35.44"        
#>  4  Consc                  " 20.00"   " 26.44"         " 21.21"        
#>  5  Vocab × Consc          " −4.00"   " −2.68"         " −3.95"        
#>  6 Random effects (*SD*)   ""         ""               ""              
#>  7  Class                  ""         ""               ""              
#>  8   Constant              " 25.00"   " 26.99"         " 23.65"        
#>  9   Vocab                 " 10.00"   "  7.74"         "  9.91"        
#> 10   *r* (Constant, Vocab) "  −.40"   " −1.00"         " −1.00"        
#> 11  Residual               " 50.00"   " 52.00"         " 51.19"        
```
