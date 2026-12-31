<!-- Repo: wjschne/apa7
Title: apa_parameters() of lme() models omits or mislabels correlations of random slopes
Label: bug
Post after draft 1, and replace UPSTREAM-URL. -->

In tables of `nlme::lme()` models:

1. With three or more random effects, correlations between slopes are left out without a message.
2. Without a random intercept, a correlation of two slopes is labeled *r* (Constant, ...). With `random_scale = "variance"`, its covariance is blank.

The cause is in parameters: UPSTREAM-URL. This issue is for a workaround in apa7, or for closing when parameters is fixed.

```r
d <- as.data.frame(nlme::bdf)
d$x1 <- as.numeric(scale(d$IQ.verb))
d$x2 <- as.numeric(scale(d$ses))
ctrl <- nlme::lmeControl(opt = "optim")

fit1 <- nlme::lme(langPOST ~ x1 + x2, d, random = ~ x1 + x2 | schoolNR, control = ctrl)
as.data.frame(apa7::apa_parameters(fit1)[1:2])
#> Random effects (*SD*)
#>  SchoolNR
#>   Constant             3.01
#>   X1                   1.01
#>   X2                   0.54
#>   *r* (Constant, X1)   -.60
#>   *r* (Constant, X2)   -.25
#>                               <- *r* (X1, X2) = -.505 is missing
#>  Residual              6.25

fit2 <- nlme::lme(langPOST ~ x1 + x2, d, random = ~ 0 + x1 + x2 | schoolNR, control = ctrl)
as.data.frame(apa7::apa_parameters(fit2)[1:2])
#> Random effects (*SD*)
#>  SchoolNR
#>   X1                   1.05
#>   X2                   1.32
#>   *r* (Constant, X2)   -.64   <- should be *r* (X1, X2)
#>  Residual              6.81
```

(Output shortened to the random effects.)

**Expected:** the same rows as for `lme4::lmer()` models.

**Why simlevels needs it:** `apa_population()` puts population values beside these rows. It has a workaround for the missing rows, but no population value can be shown for a row that is not there.

Seen with apa7 0.4.0.9000 (cfd94cf4), parameters 0.32.0, and nlme 3.1.173.

Drafted with AI assistance (Claude Opus 5.6, Anthropic). Reviewed and edited by W. Joel Schneider, CEHD, Temple University.
