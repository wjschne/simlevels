# simlevels Development Priorities

Working checklist. Check items off (`- [x]`) as they are finished, and add new items under the right section.

Last reviewed: 2026-12-31

## Purpose

Simulate data from a multilevel path model written as equations: any number of nested levels, predictors with their own equations, random slopes, interactions within and across levels, and polynomials, in one call.

For two audiences:

- **Students**: the syntax mirrors the equations on the page, messages say what was assumed, and the true random effects are in the data.
- **Methodologists**: a model is checked once and simulated many times, and population values are available as data.

**Not in scope:** fitting models (lme4, lavaan), power analysis (mlmpower, simr), and drawing or formatting (ggdiagram, apa7).

## Decisions

### Made

- [x] New package, not part of simstandard (2026-12-30)
- [x] For both students and methodologists (2026-12-30)
- [x] Lower-level predictors are raw scores by default; centering is an option (2026-12-30)
- [x] As many levels as needed, polynomials, interactions, and cross-level interactions (2026-12-30)
- [x] Works with ggdiagram and apa7 (2026-12-30)
- [x] **1. Syntax** is lavaan's own, read by `lavaan::lavParseModelString()`: `rv("s")*V` for a random slope, `X:X` for a quadratic, `level: student` for a named level (2026-12-30). The prototype's shorter `s*V` is dropped, because lavaan reads it as a label. A name without `rv()` is an error that suggests `rv()`
- [x] **2. Correlations** are written `Y ~~ cor(-.4)*s`, our one extension to lavaan syntax. It is replaced with a covariance before lavaan sees the text (2026-12-30)
- [x] **3. Sample sizes** are one argument, `n`, a list named by level: `n = list(class = 200, student = \(k) rpois(k, 28))`. It replaces the prototype's `clusters` and `cluster_size`, which do not extend past two levels (2026-12-30)
- [x] **4. Replications:** `reps = 1000` returns one tibble with a `rep` column, not a list. Large studies could need a lot of memory, so the help page should suggest `errors = FALSE` and simulating in batches (2026-12-30)
- [x] **5. Meaning of "standardized":** every variable has a *total* variance of 1 across levels, and its residual variance at its own level is solved for (MOD-9, 2026-12-30). A variance of 1 within each level was the alternative, but then total variances would differ, which is awkward for generating item scores
- [x] **6. Name:** simlevels (2026-12-30). Not in use on CRAN, in its archive, on Bioconductor, or in the names of R repositories on GitHub that day

### Open

None.

## 0.1.0: the core

- [x] `ml_model()`: read and check a model (2026-12-30)
- [x] `sim_multilevel()`: any number of nested levels, random slopes, interactions, polynomials (2026-12-30)
- [x] Sizes at each level: a number, a vector, or a function (2026-12-30)
- [x] `get_parameters()`: population values as a tibble
- [x] `get_equations()`: the equations, level by level and combined, as LaTeX
- [x] `get_formula()`: the lme4 formula for one outcome
- [x] Port the prototype's tests, and add a three-level recovery check (2026-12-30: `dev/checks/recovery.R`)
- [x] Vignette from `dev/examples.md` (2026-12-30: `vignettes/simlevels.qmd`)

## 0.2.0: standardized models, missing data, and tables

- [x] **apa7:** `apa_population()`: tables of population values, alone or beside estimates, and an `apa_parameters()` method for `ml_model` (2026-12-30)
- [x] `apa_population()` beside fits from `glmer()` and `glm()` (2026-12-31), on the scale of the link, as apa7's *B* is. A fit with another family or link is an error
- [x] `apa_population()` beside fits from `nlme::lme()`, with the autocorrelation of residuals (2026-12-31)
- [x] `apa_population()` beside a list of fits, side by side (2026-12-31). Used in the item-scores and missing-data vignettes
- [x] Standardized coefficients (MOD-9) for models with fixed slopes: `standardized` in `ml_model()` (2026-12-31)
- [x] Binary and count variables in standardized models, if they do not predict standardized variables (2026-12-31)
- [x] Random slopes, products, and powers in standardized models (2026-12-31). Slopes keep the values that they are given, and intercepts are solved for so that means are 0
- [x] **Evaluate** whether to add functions that make data missing completely at random (MCAR), at random (MAR), and not at random (MNAR), including dropout in longitudinal data (2026-12-31). None are needed: a binary variable in the model can say what is missing, with its own equation at any level (trial: `dev/checks/missing_trial.R`). `lmer()` recovered the population values with MCAR and MAR data, and was biased with MNAR data, as it should be. Dropout that depends on the previous score needs a few lines of R after simulating. `mice::ampute()` gives the same results for students in classes, but it has one strength of dependence (a log odds of 1 per *SD*), removes a class variable for only some students of a class, and needs the same occasions for everyone. simstudy's `defMiss()` has formulas and dropout, judging by its documentation; it was not tried
- [x] Vignette on missing data (2026-12-31: `vignettes/missing-data.qmd`): MCAR, MAR, and MNAR as equations, a class variable missing for whole classes, and dropout
- [x] `get_equations()`: names in subscripts, because superscripts looked like powers, and `numbered = TRUE` for models with one outcome (DESC-3, 2026-12-31)

## Later

- [ ] Use `apa7::as_apa7_tbl()` in `apa_population()`, so that `apa_note()` works for tables without a `fit`, too. apa7 fixed both gaps on 2026-12-30 (c8b46535, after 0.4.0): it has `as_apa7_tbl(note = )`, and `apa_parameters()` no longer warns about arguments of other packages' methods, so `apa_parameters()` for `ml_model` can have the options of `apa_population()`
- [x] **apa7, tables of `lme()` fits** (PKG-3, found and fixed in apa7 2026-12-31, 9f1bbd21; the cause is in parameters: [easystats/parameters#1389](https://github.com/easystats/parameters/issues/1389), [apa7#3](https://github.com/wjschne/apa7/issues/3)): with three or more random effects, correlations between two slopes were left out without a message; and without a random intercept, the first slope was called *Constant* in the correlations. `apa_population()` has values in the new rows
- [ ] **Split `apa_population()` between apa7 and simlevels** (decided 2026-12-31), because simlevels has to work out which row of apa7's table is which, and the function is the exception to PKG-2. The part beside fits goes to apa7, as a general function that puts a column of known values beside one or more fits, given a plain table of terms and values. It would not need to know about simlevels. simlevels keeps the values of a model on the right scale, and tables of a model alone (`apa_parameters()` for `ml_model`). Until then, add little to the part beside fits
  - [ ] Release the next apa7 to CRAN without it, so that it is not delayed
  - [ ] Decide the columns of the table of terms and values. It must tell apart fixed effects, *SD*s and correlations by cluster, residuals, and autocorrelations
  - [ ] Before simlevels is on CRAN: finish the split, or mark `apa_population()` as experimental, so that it can move without being deprecated
- [ ] Before the next release to CRAN: wait for apa7 after 0.4.0 to be there, and remove `Remotes` (PKG-1)
- [x] **apa7, `lm()` and `lmer()` fits side by side** (PKG-3, found and fixed in apa7 2026-12-31, 9f1bbd21: [apa7#4](https://github.com/wjschne/apa7/issues/4)): their fixed effects were in separate rows, because only the mixed model had the heading *Fixed effects*. `apa_population()` works with both versions
- [ ] **ggdiagram:** draw an `ml_model`. *Blocked:* `ob_path_diagram()` stops at `level:` syntax. "Two-level lavaan models" is already in ggdiagram's priorities. It does draw `lmer()` fits with one grouping variable, which covers one outcome of a two-level model now.
- [ ] More than two levels in diagrams (ggdiagram)
- [x] **Binary and count outcomes** with their own equations, which can also be predictors at their own level: `family` in `ml_model()` (MOD-11, 2026-12-31). With 200 schools, `glmer()` overestimates a large effect on a rare outcome a little (-3.14 for -3), but not with 1,000 schools (`dev/checks/recovery.R`)
- [ ] True cluster means of binary and count variables, so that they can be predictors at a higher level (an error until then)
- [x] **Supplied values for predictors that have no equation**, such as times and treatment groups: `values` in `sim_multilevel()` (MOD-10, 2026-12-30). A function is called once per cluster of the level above, and once at the highest level, which suits both `time` and `intervention`
- [ ] Equations for cluster size (e.g., better-resourced schools have smaller classes), with a log link
- [ ] True cluster means of variables that depend on products or polynomials (an error until then; see ARCHITECTURE). The polynomials in `moments.R` may give these means
- [x] Supplied values in standardized models, such as times and treatment groups (2026-12-31): `supplied` in `ml_model()`. Variances are 1 when supplied values are 0
- [ ] Binary and count variables that predict standardized variables, which needs their variances
- [x] Ordinal outcomes, with thresholds in lavaan's syntax (MOD-13, 2026-12-31). `ordinal::clmm()` recovers the values (`dev/checks/ordinal.R`)
- [ ] Population values beside fits from `ordinal::clmm()`. Wait for the split of `apa_population()`
- [ ] Non-normal residuals
- [x] A warning when a design is likely to give a singular fit (2026-12-30: `warn_singular()`, checked in `dev/checks/singular.R`). In the blog post's design (slope *SD* 0.4, 200 classes of 28), 48% of 200 fits were singular, and 0% with a slope *SD* of 10
- [ ] Latent variables (`=~`)
- [x] **Evaluate** whether to integrate with mirt, mirtverse, or both, so that item scores can be generated (2026-12-30). No integration is needed: `mirt::simdata()` takes simulated variables in its `Theta` argument (trial: `dev/checks/mirt_trial.R`). `vignette("item-scores")` shows the whole process. mirtverse is for analysis and reporting, judging by its description and function list, so it was not tried
- [x] Autocorrelated residuals for longitudinal data (MOD-12, 2026-12-31): `ar(.5)` by order, or `ar(.5, time)` by time. `nlme::lme()` recovers the values (`dev/checks/autocorrelation.R`)
- [ ] Other residual structures (e.g., moving average, or variances that change over time)
- [ ] Cross-classified and multiple-membership data. The nesting rule in ARCHITECTURE assumes that each unit has one parent, so this would be a real redesign

---

*Drafted with AI assistance (Claude Opus 5.6, Anthropic). Reviewed and edited by W. Joel Schneider, CEHD, Temple University.*
