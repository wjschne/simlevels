# simlevels Conventions

The rules simlevels follows. Each has an ID (e.g., MOD-2) that commits, NEWS entries, and reviews can refer to. Where a rule is not given here, follow simstandard's `dev/CONVENTIONS.md` (documentation, tests, code, NEWS). [`ARCHITECTURE.md`](ARCHITECTURE.md) says how the package works.

Rules marked *Prototype* were tested in a two-level prototype, which the package replaced (deleted 2026-12-30; it is in the git history up to `78fc5c5`). `ml_model()` and `sim_multilevel()` are built and follow the rules below.

## Arguments

**ARG-1: The first argument is the model, `m`**: syntax or an `ml_model`, as in simstandard. Functions that compare a fit with a model take `fit` first.

**ARG-2: The same idea has the same name and default everywhere.**

| Idea | Name | Default |
|---|---|---|
| Model | `m` | none |
| Sizes, a list named by level | `n` | none |
| Families of binary and count variables, and links of ordinal ones, a list named by variable | `family` | `NULL` (all normal) |
| Give every variable a total variance of 1 | `standardized` | `FALSE` |
| Include random effects, slopes, and residuals | `errors` | `TRUE` |
| Values of variables that have no equation, a list named by variable | `values` | `NULL` |
| Center lower-level predictors on their true cluster means | `center` | `FALSE` |
| Smallest number of units in a cluster | `min_size` | `1` |
| Number of data sets | `reps` | `1` |

**ARG-3: No `seed` argument.** Users call `set.seed()`.

## Models

**MOD-1: Model text is lavaan syntax, and means the same thing**, except for `cor()`, `ar()` (MOD-12), MOD-5, and the default link of thresholds (MOD-13). Levels run from lowest to highest.

**MOD-2: A variable belongs to the lowest level where it appears.** Its equations at higher levels describe its random intercept there. *Prototype.*

**MOD-3: Every term needs a coefficient, a `rv()`, or a `cor()`.** `Y ~ X` is an error, because a simulation cannot guess the value. *Prototype.* So is `Y ~ s*X`, which lavaan reads as a label; the message suggests `rv("s")*X`.

**MOD-4: Defaults are announced.** Omitted means are 0. Omitted variances are 1, except those of random intercepts and slopes, which are 0. One message lists the variances. *Prototype.*

**MOD-5: Lower-level predictors are raw scores**, so a higher-level effect of the same variable is its *contextual* effect. In lavaan, it is the *between* effect. Anything that hands a model to lavaan must convert it, or stop and say why it cannot.

**MOD-6: The order of equations never matters**, not even to the random numbers drawn. *Prototype.*

**MOD-7: Problems are refused with the reason and a fix**: feedback loops (naming the loop), impossible covariance matrices, and slopes with no equation. *Prototype.*

**MOD-8: Text is never silently misread.** lavaan's warnings are errors here, and `check_text()` refuses what lavaan misreads without a warning. For example, lavaan reads `500*1 - 4*C` as `-3*C`, and `1*X, Z` as `1*Z`. New cases go in `test-parse.R`.

**MOD-9: In a standardized model, every normal variable has a mean of 0 and a total variance of 1**, over the units of the level where it belongs. It is made with `standardized = TRUE` in `ml_model()`. *Checked in `dev/checks/standardized.R`.*

- The residual variance at that level is solved for, so setting it is an error. A message lists the solutions, as it does defaults (MOD-4).
- Residual variances at higher levels are set by the user, and are 0 if omitted.
- The intercept is solved for too, so setting one other than 0 is an error. It is at the highest level, and is left out if it is 0. Products, powers, and predictors that affect both a slope and its predictor make it differ from 0.
- The mean and variance of a random slope are as given, not solved for.
- Cluster sizes and binary, ordinal, and count variables cannot predict standardized variables or their slopes for now.
- With supplied values, the mean is 0 and the variance is 1 when all of them are 0 (e.g., at time 0 in the control group), so the solution does not depend on which values are supplied. They must be named in `supplied` in `ml_model()`, because the variances are solved for before `sim_multilevel()` has the values. The alternative, a variance of 1 over all the values, would make the residual variance change with the times and group sizes (decided 2026-12-31).
- Binary, ordinal, and count variables are not standardized, and their equations can have anything, because nothing standardized depends on them.
- `cor()` stays a correlation of residuals, and a covariance stays a covariance, whatever the variances turn out to be.
- If a variable's effects and higher-level variances exceed 1, the error names the variable and the excess.
- The solution depends on `center`. The model has the one for `center = FALSE`, and `sim_multilevel(center = TRUE)` solves again.
- Effects are in total *SD* units, which the help page must say, because software that standardizes each level separately (e.g., Mplus) gives different values.

**MOD-10: Values can be supplied for variables that the model says nothing about but their effects.** An equation, variance, or covariance of a supplied variable is an error, not ignored. A function is called once for each cluster of the level above, so that it can give times and balanced assignment within clusters, and once at the highest level. Supplied values are never centered, and their true cluster means are not known, so they cannot be predictors above their own level. They can be named in `supplied` in `ml_model()`, which leaves their variances out of the model, and then `values` must have them. That is optional except in standardized models.

**MOD-13: A variable with thresholds is ordinal**, as in `Y | -1*t1 + 1*t2`, which is lavaan syntax (decided 2026-12-31). *Checked in `dev/checks/ordinal.R`.*

- Its values are the numbers 1, 2, 3, ..., so that it can be a predictor in the model and in lme4. `get_formula()` writes `factor(Y)`, which `ordinal::clmm()` needs.
- The probability of category *j* or lower is F(*t<sub>j</sub>* - linear predictor), so positive effects make higher values more likely, as in `clmm()`, `MASS::polr()`, and lavaan.
- The link is the logit, as for binary variables and in `clmm()`. **This differs from lavaan, where thresholds mean the probit link.** Another link goes in `family`, as in `binomial("probit")`. Links that are not symmetric are refused, because they would not agree with those of a binary variable.
- Thresholds take the place of the intercept, so an intercept at any level is an error.
- Thresholds are t1, t2, ... with none left out, they increase, and they are at the level where the variable belongs. lavaan does not check these (MOD-8).
- With one threshold at 0, the data are those of a binary variable plus 1, for the same random seed.
- The other rules in MOD-11 are the same for ordinal variables.

**MOD-12: `Y ~~ ar(.5)*Y` makes the residuals of `Y` at that level a first-order autoregressive series** within each cluster of the level above, or one series at the highest level (decided 2026-12-31). *Checked in `dev/checks/autocorrelation.R`.*

- It is in the text, beside the variance, because it is about the residuals. It is our second extension to lavaan syntax.
- `ar(.5)` goes by the order of the rows, as `nlme::corAR1()` does. `ar(.5, time)` goes by the differences in a variable of the same level, as `nlme::corCAR1()` does, and cannot be negative. Two units with the same time are an error.
- The variances and correlations of the residuals of one unit are not changed by it, so standardized models have the same solution (MOD-9). Correlations that are not possible with the autocorrelations are an error.
- Models without `ar()` give the same data as before, for the same random seed.
- lme4 cannot estimate it, so `get_formula()` says that the formula leaves it out, and there is no warning about singular fits for these outcomes.

**MOD-11: Families are part of the model but not of its text.** They go in `family` in `ml_model()`, with R's family objects, so that the text stays lavaan syntax (MOD-1) and every function that reads a model knows them.

- The equations of a binary or count variable are about its linear predictor. As a predictor, the variable has the values that were drawn.
- It has no residual variance at its own level, so setting one is an error. Random intercepts and slopes are on the scale of the link.
- An impossible expected value, such as a negative mean with the identity link, is an error, not changed to a possible one.
- Its true cluster mean is not known, so it cannot be a predictor above its own level, and it is never centered.

## Data

**DATA-1: `sim_multilevel()` returns a tibble**, one row per lowest-level unit.

**DATA-2: Columns are ordered** replication (only with more than one), IDs (highest level first), variables, sizes, then errors.

**DATA-3: Generated names**

| Column | Name |
|---|---|
| ID of a level but the lowest | the level's name, e.g., `class` |
| Number of students in a class | `n_student` |
| Residual of `x` at the level where it belongs | `e_x` (as in simstandard), if `x` has predictors or random effects at any level |
| Random effect of `x` at the class level | `u_x_class` |
| Linear predictor of a binary, ordinal, or count variable `x` | `eta_x` |
| Random slope `s` | `s` |

**DATA-4: IDs are unique within a data set** (each replication is one), so `(1 | class)` is right without `school:class`.

**DATA-5: Changed sizes are announced**: rounding, and raising to `min_size`, with the mean before and after. *Prototype.*

**DATA-6: Designs that are likely to give singular fits have a warning**, once per call, if the risk for any outcome is at least 25%. It has the class `simlevels_singular`, so that it can be suppressed alone. The check never changes the data or the user's random numbers. A change to `singular_risk()` is compared with `lmer()` in `dev/checks/singular.R`.

## Describing a model

**DESC-0: The vignette and help pages agree** (simstandard DOC-6). A change to arguments or output updates `vignettes/simlevels.qmd` in the same commit. The vignette uses MathML, because quarto's vignette engine leaves out MathJax. Look at the version that `R CMD build` makes: `quarto render` gives a different page, and `R CMD check` does not notice raw LaTeX.

**DESC-1: Descriptions come from one expansion.** Formulas, population values, and combined equations all use `expand_outcome()`, so that they cannot disagree. Terms are named as lme4 names them.

**DESC-2: Formulas have every lower-order term** of an interaction or power, even those that are 0 in the model. Their population values are listed as 0.

**DESC-4: Tables show *SD*s and correlations**, as apa7 does, although models and `get_parameters()` have variances and covariances. A list of fits is side by side, with only *B* unless more is asked for, because the table is for comparing estimates. An autocorrelation is put beside an estimate only if both are about the same distances: the order of the rows, or the same time variable. Slopes are labeled by their predictors (*Vocab slope*). Population values are put beside estimates only if the family and link of the fit are those of the model, because otherwise they would have different scales.

**DESC-3: LaTeX notation:** subscripts *i*, *j*, *k*... from the lowest level; random intercepts *b*, random effects *u*, residuals *e*, and true cluster means *mu*, with the variable's name in the subscript before the letters. Another unit of the same cluster has a prime (*i*′). Superscripts are only powers. An ordinal variable has thresholds *tau*, and its linear predictor is *eta*. With `numbered = TRUE`, the outcome's coefficients are *beta* and its random effects *u*, with a number for each level above the outcome's: 0 for an intercept, and 1, 2, ... for the random slopes of an equation. That needs one outcome, because numbers do not say whose they are. Combined equations with more than five terms have the random effects and residual on a second line.

## Working with other packages

**PKG-1: ggdiagram, apa7, lme4, mirt, nlme, and ordinal are in Suggests.** Simulating must not need them. `Remotes` in `DESCRIPTION` has the development version of apa7, for a list of fits. CRAN does not allow `Remotes`, so remove it when that version of apa7 is on CRAN.

**PKG-2: Functions return numbers, not formatted text,** except `apa_population()`. apa7 does the formatting and ggdiagram the drawing.

**PKG-3: What a diagram or table needs that the other package lacks is added there**, not worked around here.

## Tests

**TEST-1: Two kinds of evidence for every feature:** scores equal the hand-written equations exactly, and a mixed model recovers the parameters over many data sets.

**TEST-2: Recovery checks are not run on CRAN.**

---

*Drafted with AI assistance (Claude Opus 5.6, Anthropic). Reviewed and edited by W. Joel Schneider, CEHD, Temple University.*
