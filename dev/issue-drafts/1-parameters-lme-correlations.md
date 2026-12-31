<!-- Repo: easystats/parameters
Title: model_parameters() of nlme::lme() omits or mislabels correlations of random slopes -->

`model_parameters()` gets the correlations of the random effects of `nlme::lme()` models wrong in two cases:

1. With three or more random effects, correlations between slopes are left out without a message.
2. Without a random intercept, a correlation of two slopes is labeled as a correlation with the intercept.

```r
d <- as.data.frame(nlme::bdf)
d$x1 <- as.numeric(scale(d$IQ.verb))
d$x2 <- as.numeric(scale(d$ses))
ctrl <- nlme::lmeControl(opt = "optim")

# 1. Three random effects
fit1 <- nlme::lme(langPOST ~ x1 + x2, d, random = ~ x1 + x2 | schoolNR, control = ctrl)
nlme::VarCorr(fit1)
#> schoolNR = pdLogChol(x1 + x2) 
#>             Variance   StdDev    Corr         
#> (Intercept)  9.0550680 3.0091640 (Intr) x1    
#> x1           1.0169089 1.0084190 -0.600       
#> x2           0.2873713 0.5360703 -0.246 -0.505
#> Residual    39.0948191 6.2525850              
as.data.frame(parameters::model_parameters(fit1, effects = "random"))[c("Parameter", "Coefficient")]
#>            Parameter Coefficient
#> 1     SD (Intercept)   3.0091640
#> 2            SD (x1)   1.0084190
#> 3            SD (x2)   0.5360703
#> 4 Cor (Intercept~x1)  -0.6000000
#> 5 Cor (Intercept~x2)  -0.2460000
#> 6  SD (Observations)   6.2525850

# 2. No random intercept
fit2 <- nlme::lme(langPOST ~ x1 + x2, d, random = ~ 0 + x1 + x2 | schoolNR, control = ctrl)
nlme::VarCorr(fit2)
#> schoolNR = pdLogChol(0 + x1 + x2) 
#>          Variance  StdDev   Corr 
#> x1        1.096406 1.047094 x1   
#> x2        1.745914 1.321330 -0.64
#> Residual 46.401555 6.811869      
as.data.frame(parameters::model_parameters(fit2, effects = "random"))[c("Parameter", "Coefficient")]
#>            Parameter Coefficient
#> 1            SD (x1)    1.047094
#> 2            SD (x2)    1.321330
#> 3 Cor (Intercept~x2)   -0.640000
#> 4  SD (Observations)    6.811869
```

**Expected:** `Cor (x1~x2)` = -0.505 in the first model, and `Cor (x1~x2)` = -0.64 in the second. Models from `lme4::lmer()` have these rows.

**Cause:** `as.data.frame.VarCorr.lme()` (`R/extract_random_variances.R`) reads only the column of `VarCorr()` named `Corr`, which has the correlations with the first random effect. The other columns of correlations have no name. It also sets `var1 = "(Intercept)"`, whatever the first random effect is.

Seen with parameters 0.32.0, insight 1.8.0, and nlme 3.1.173. The function in the development version (0.32.0.4, bbfa4e9) gives the same results.

Drafted with AI assistance (Claude Opus 5.6, Anthropic). Reviewed and edited by W. Joel Schneider, CEHD, Temple University.
