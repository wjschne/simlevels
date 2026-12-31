# Changelog

## simlevels (development version)

- Variables can be ordinal, such as ratings.
  `Rating | -1*t1 + 0*t2 + 1.5*t3` gives a variable with the values 1 to
  4 its thresholds, in lavaan’s syntax. The link is the logit, or the
  probit or cauchit with `family`.
  [`get_formula()`](https://wjschne.github.io/simlevels/reference/get_formula.md)
  gives the formula for
  [`ordinal::clmm()`](https://rdrr.io/pkg/ordinal/man/clmm.html).
- [`apa_population()`](https://wjschne.github.io/simlevels/reference/apa_population.md)
  accepts a list of fitted models, and puts their estimates side by side
  next to the population values.
- [`apa_population()`](https://wjschne.github.io/simlevels/reference/apa_population.md)
  puts population values beside the estimates of models fit with
  [`nlme::lme()`](https://rdrr.io/pkg/nlme/man/lme.html), including the
  autocorrelation of residuals.
- [`apa_population()`](https://wjschne.github.io/simlevels/reference/apa_population.md)
  gives the population value of the correlation of two slopes if the fit
  has them in another order than the model. Before, the value was blank.
- Correlations in tables from
  [`apa_population()`](https://wjschne.github.io/simlevels/reference/apa_population.md)
  never have leading zeros. They did if no value in the table was
  negative.
- Residuals can be autocorrelated, as is common in longitudinal data.
  `Y ~~ 9*Y + ar(.5)*Y` makes neighboring residuals correlate .5, and
  `ar(.5, time)` uses a time variable, for occasions that are not evenly
  spaced.
- [`ml_model()`](https://wjschne.github.io/simlevels/reference/ml_model.md)
  has a new argument, `supplied`, for the names of variables whose
  values will be supplied to
  [`sim_multilevel()`](https://wjschne.github.io/simlevels/reference/sim_multilevel.md),
  such as times and treatment groups. Standardized models can now have
  them: the other variables have means of 0 and total variances of 1
  when the supplied values are 0. In other models, it is optional, and
  leaves their variances out of messages, equations, and parameters.

## simlevels 0.2.0

- [`ml_model()`](https://wjschne.github.io/simlevels/reference/ml_model.md)
  can make standardized models, in which every normal variable has a
  mean of 0 and a total variance of 1, with its new `standardized`
  argument. The residual variances and intercepts are solved for. Binary
  and count variables keep their own scale, and cannot predict
  standardized variables yet.
- [`get_equations()`](https://wjschne.github.io/simlevels/reference/get_equations.md)
  puts the names of variables in subscripts, not superscripts, which
  looked like powers. With `numbered = TRUE`, it numbers the
  coefficients of a model with one outcome, as many textbooks do.
- [`apa_population()`](https://wjschne.github.io/simlevels/reference/apa_population.md)
  puts population values beside the estimates of
  [`lme4::glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html) and
  [`glm()`](https://rdrr.io/r/stats/glm.html) fits. It stops if the fit
  and the model are on different scales, such as
  [`lm()`](https://rdrr.io/r/stats/lm.html) with a binary outcome.
- [`vignette("missing-data")`](https://wjschne.github.io/simlevels/articles/missing-data.md)
  simulates data that are missing completely at random, at random, and
  not at random, including class variables and dropout.

## simlevels 0.1.0

First release.

- [`ml_model()`](https://wjschne.github.io/simlevels/reference/ml_model.md)
  reads a multilevel path model in lavaan syntax and checks it.
- Variables can be binary or counts, with the `family` argument of
  [`ml_model()`](https://wjschne.github.io/simlevels/reference/ml_model.md).
  Their equations are about the log odds, the log of the mean, or
  another link, as in [`glm()`](https://rdrr.io/r/stats/glm.html).
- [`sim_multilevel()`](https://wjschne.github.io/simlevels/reference/sim_multilevel.md)
  simulates data from a model with any number of nested levels. Cluster
  sizes can be a number, a vector, or a function.
- [`sim_multilevel()`](https://wjschne.github.io/simlevels/reference/sim_multilevel.md)
  can use supplied values for predictors that have no equation, such as
  times and treatment groups, with its `values` argument.
- [`sim_multilevel()`](https://wjschne.github.io/simlevels/reference/sim_multilevel.md)
  warns when a design is likely to give singular fits in at least 25% of
  data sets. The data are not affected.
- [`get_formula()`](https://wjschne.github.io/simlevels/reference/get_formula.md)
  writes the lme4 formula of an outcome.
- [`get_parameters()`](https://wjschne.github.io/simlevels/reference/get_parameters.md)
  gets the population values of a model, or of the mixed model of one
  outcome, with the names that lme4 uses.
- [`get_equations()`](https://wjschne.github.io/simlevels/reference/get_equations.md)
  writes the equations in LaTeX, level by level or combined.
- [`vignette("simlevels")`](https://wjschne.github.io/simlevels/articles/simlevels.md)
  shows how to get started.
- [`vignette("item-scores")`](https://wjschne.github.io/simlevels/articles/item-scores.md)
  simulates item scores with the mirt package, scores the tests, and
  fits a multilevel model to the scores.
- [`apa_population()`](https://wjschne.github.io/simlevels/reference/apa_population.md)
  makes APA-style tables of population values with the apa7 package,
  alone or beside the estimates of a fitted model.
  [`apa7::apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.html)
  works with models, too.
