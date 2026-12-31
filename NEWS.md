# simlevels (development version)

- Variables can be ordinal, such as ratings. `Rating | -1*t1 + 0*t2 + 1.5*t3` gives a variable with the values 1 to 4 its thresholds, in lavaan's syntax. The link is the logit, or the probit or cauchit with `family`. `get_formula()` gives the formula for `ordinal::clmm()`.
- `apa_population()` accepts a list of fitted models, and puts their estimates side by side next to the population values.
- `apa_population()` puts population values beside the estimates of models fit with `nlme::lme()`, including the autocorrelation of residuals.
- `apa_population()` gives the population value of the correlation of two slopes if the fit has them in another order than the model. Before, the value was blank.
- Correlations in tables from `apa_population()` never have leading zeros. They did if no value in the table was negative.
- Residuals can be autocorrelated, as is common in longitudinal data. `Y ~~ 9*Y + ar(.5)*Y` makes neighboring residuals correlate .5, and `ar(.5, time)` uses a time variable, for occasions that are not evenly spaced.
- `ml_model()` has a new argument, `supplied`, for the names of variables whose values will be supplied to `sim_multilevel()`, such as times and treatment groups. Standardized models can now have them: the other variables have means of 0 and total variances of 1 when the supplied values are 0. In other models, it is optional, and leaves their variances out of messages, equations, and parameters.

# simlevels 0.2.0

- `ml_model()` can make standardized models, in which every normal variable has a mean of 0 and a total variance of 1, with its new `standardized` argument. The residual variances and intercepts are solved for. Binary and count variables keep their own scale, and cannot predict standardized variables yet.
- `get_equations()` puts the names of variables in subscripts, not superscripts, which looked like powers. With `numbered = TRUE`, it numbers the coefficients of a model with one outcome, as many textbooks do.
- `apa_population()` puts population values beside the estimates of `lme4::glmer()` and `glm()` fits. It stops if the fit and the model are on different scales, such as `lm()` with a binary outcome.
- `vignette("missing-data")` simulates data that are missing completely at random, at random, and not at random, including class variables and dropout.

# simlevels 0.1.0

First release.

- `ml_model()` reads a multilevel path model in lavaan syntax and checks it.
- Variables can be binary or counts, with the `family` argument of `ml_model()`. Their equations are about the log odds, the log of the mean, or another link, as in `glm()`.
- `sim_multilevel()` simulates data from a model with any number of nested levels. Cluster sizes can be a number, a vector, or a function.
- `sim_multilevel()` can use supplied values for predictors that have no equation, such as times and treatment groups, with its `values` argument.
- `sim_multilevel()` warns when a design is likely to give singular fits in at least 25% of data sets. The data are not affected.
- `get_formula()` writes the lme4 formula of an outcome.
- `get_parameters()` gets the population values of a model, or of the mixed model of one outcome, with the names that lme4 uses.
- `get_equations()` writes the equations in LaTeX, level by level or combined.
- `vignette("simlevels")` shows how to get started.
- `vignette("item-scores")` simulates item scores with the mirt package, scores the tests, and fits a multilevel model to the scores.
- `apa_population()` makes APA-style tables of population values with the apa7 package, alone or beside the estimates of a fitted model. `apa7::apa_parameters()` works with models, too.
