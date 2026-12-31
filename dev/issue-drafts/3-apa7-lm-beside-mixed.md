<!-- Repo: wjschne/apa7
Title: Fixed effects of lm() and mixed models are in separate rows with models = "columns"
Label: bug -->

When an `lm()` model is beside a mixed model, the same predictors are in separate rows, so the coefficients cannot be compared across a row. Only the mixed model has the heading *Fixed effects*. The same happens with `nlme::lme()`.

```r
d <- lme4::sleepstudy
fits <- list(
  lm = lm(Reaction ~ Days, d),
  lmer = lme4::lmer(Reaction ~ Days + (Days | Subject), d)
)
apa7::apa_parameters(
  fits,
  models = "columns",
  predictor_parameters = "Coefficient",
  performance_parameters = NULL
) |>
  as.data.frame()
#>    Variable               lm_*B* lmer_*B*
#> 1  Constant               251.41         
#> 2  Days                    10.47         
#> 3  Fixed effects                         
#> 4   Constant                     251.41  
#> 5   Days                          10.47  
#> 6  Random effects (*SD*)                 
#> 7   Subject                              
#> 8    Constant                     24.74  
#> 9    Days                          5.92  
#> 10   *r* (Constant, Days)           .07  
#> 11  Residual                      25.59  
```

**Expected:** one row each for *Constant* and *Days* under *Fixed effects*, with both estimates:

```
Fixed effects
 Constant               251.41  251.41
 Days                    10.47   10.47
```

**Workaround:** `effect_headings = FALSE` lines up the rows, but removes the headings. Two `lmer()` models already line up.

**Why simlevels needs it:** `apa_population()` shows population values beside several fits, such as a model that ignores clusters and one that does not.

Seen with apa7 0.4.0.9000 (cfd94cf4) and lme4 2.1.0.

Drafted with AI assistance (Claude Opus 5.6, Anthropic). Reviewed and edited by W. Joel Schneider, CEHD, Temple University.
