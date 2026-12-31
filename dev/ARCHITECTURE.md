# simlevels architecture

How model text becomes data. Built so far: `parse.R`, `model.R`, `family.R`, `ordinal.R`, `standardize.R`, `moments.R`, `sizes.R`, `values.R`, `autocorrelation.R`, `simulate.R`, `singular.R`, `describe.R`, `equations.R`, and `apa7.R`. The rest is a plan. Rules are in [`CONVENTIONS.md`](CONVENTIONS.md).

## The shape of it

```
model text
   │  cor() replaced; lavaan::lavParseModelString()
   ▼
ml_model(m)        levels, equations, covariances: checked once
   │
   ├─ sim_multilevel(m, n)   ──► tibble ──► lme4, lavaan
   ├─ get_parameters(m)      ──► tibble ──► apa_population() ──► apa7
   ├─ get_equations(m)       ──► LaTeX
   ├─ get_formula(m, "Y")    ──► lme4 formula
   └─ (the model itself)     ──► ggdiagram
```

## One rule for every level

Everything with an equation is a **quantity**: a variable, or a random slope. The value of quantity *q* for a unit at level *l* is

> *q* one level up, for the unit's parent + *q*'s equation at level *l* + *q*'s residual at level *l*

At the top level, the first part is 0. In an equation, a coefficient is a number or a random slope, and a random slope is a quantity one level up. This one rule gives:

| Feature | Why it needs nothing extra |
|---|---|
| Random intercepts | The part of *q* from one level up |
| Random slopes | A coefficient that is a quantity |
| Cross-level interactions | A predictor of a slope: `s ~ -4*C` |
| Three-way cross-level interactions | A slope's predictor with its own random slope |
| Polynomials and interactions | Products of quantities at the same level: `X:X`, `A:B` |
| More levels | The rule is applied again |

**Order of computation.** A quantity is computed when first needed and then stored. This handles exogenous before endogenous and higher levels before lower without sorting equations. Needing a quantity while computing it is a feedback loop.

**Evidence.** The tests rebuild every variable from the returned random effects and residuals, for models with one to four levels. `dev/checks/recovery.R` simulates two models and fits them with `lmer()`, using `get_formula()` and comparing with `get_parameters()`: a two-level path model with very uneven classes (17 parameters) and a three-level model with a quadratic (14 parameters). Over 150 data sets each, no mean estimate was more than 1.7 standard errors from its population value (2026-12-30).

## The model object

An `ml_model` holds what the text said, so every later step reads the same tables:

- `levels`: names, lowest first
- `terms`: one row per term: level, outcome, value or slope, and the variables multiplied
- `cov`: one residual covariance matrix per level
- `ar`: one row per autocorrelation, with its level, variable, value, and time variable (MOD-12)
- `variables`: each variable, random slope, and size used, with the level where it belongs
- `assumed`: the variances that were not specified
- `family`: one row per binary, ordinal, or count variable, with its family and link
- `thresholds`: one row per threshold of an ordinal variable, with its level, variable, number, and value (MOD-13)
- `standardized`: whether the residual variances were solved for (MOD-9)
- `supplied`: names of the variables whose values will be supplied, which have no variances in `cov` (MOD-10)
- `text`: the original syntax

## Sizes

Sizes are made from the top down. A function in `n` receives the number of parent units and returns one size for each. The sizes are stored as a variable of the parent level (`n_student`), so they can be predictors now and have equations later.

## Hard parts

**True cluster means.** When `V` predicts something at the class level, the value used is its expected class mean, not the sample's. That is simple for linear equations. When `V` depends on `X:X` or `A:B`, it also needs variances and covariances within the class. The same is true of random slopes that vary below the level of the mean, and the mean of a cluster size is not known at all. Until that is worked out, it is an error.

**Raw scores and lavaan (MOD-5).** The conversion from contextual to between effects is a sum when slopes are fixed. With random slopes it is not that simple, so exporting those models may have to be refused.

**lavaan's parser.** Its table has the `rv` column only in recent versions; checked with 0.7-4. It does not read `I(X^2)` or `cor()`, and it misreads some text (MOD-8). One file should be the only one that touches it.

**Reproducibility.** Residuals are drawn before anything is computed, in a fixed order, so that reordering equations gives the same data (MOD-6).

**Standardized models.** Every normal variable is a polynomial in the residuals of all levels, because the rule above only adds and multiplies. `variable_polynomial()` finds it, and the moments of normal variables (Isserlis' theorem) give its exact mean and variance, so random slopes, cross-level interactions, products, and powers need nothing extra. A variable's own residual appears once, with a coefficient of 1, so its variance is a quadratic function of its residual *SD*. A residual affects only its own variable and what that variable causes, so solving causes first gives an exact answer in one pass. In `dev/checks/standardized.R`, 60 random three-level models with correlated random slopes, cross-level interactions, and products had 420 variables. In simulated data, their variances averaged 1.000 (from .98 to 1.03) and their means averaged 0 (from -.02 to .03) (2026-12-31).

**Singular fits.** The risk is the chance that the estimated covariance matrix of the random effects is not positive definite, treating the clusters' estimated effects as Wishart. The information about each cluster's effects is summed from the lowest level up, so any number of levels works. In `dev/checks/singular.R` (15 designs, one run of 200 data sets each and one of 100, 2026-12-30), predictions were mostly within .05 of the observed rates. They were too low with two random slopes (.39 predicted, .48 and .53 observed) and with 15 schools (about .4 predicted, .48 and .60 observed), so the risk is understated when several effects vary. `lmer()` also had singular fits in 1% to 4% of data sets from some designs with a predicted risk of 0. For binary and count outcomes, each unit's information is that of a generalized linear model at its true linear predictor. In 4 designs with 100 data sets each, predictions were within .05 of the rates from `glmer()`.

## Files

| File | What it does |
|---|---|
| `parse.R` | Text to tables. The only file that calls lavaan |
| `model.R` | `ml_model()`, checks (including `check_loops()`, which follows quantities in the order the simulation will), print method |
| `family.R` | Binary and count variables: checks, expected values, and draws. In `sim_once()`, the rule gives the linear predictor, and the value is drawn from it with a uniform number that was drawn beforehand (MOD-6) |
| `ordinal.R` | Ordinal variables: reading and checking thresholds, and draws. They are in `m$family`, too, so rules about binary and count variables apply to them |
| `standardize.R` | Standardized models: checks, and the residual variances and intercepts that give every variable a total variance of 1 and a mean of 0 |
| `moments.R` | Exact means and variances: variables as polynomials in the residuals. Used only for standardized models |
| `sizes.R` | `n` to nested IDs |
| `autocorrelation.R` | `ar()`: reading it, checks, and `ar_series()`, which turns independent normal variables into autocorrelated residuals. `sim_once()` calls it when a residual is first needed, because it may need times |
| `values.R` | Supplied values: checks, and one value for each unit. In `sim_once()`, they take the place of the rule |
| `simulate.R` | `sim_multilevel()` and the rule above |
| `singular.R` | `warn_singular()`: the chance of a singular fit, from the model and one data set. Uses `expand_outcome()` |
| `describe.R` | `get_formula()` and `get_parameters()`. `expand_outcome()` substitutes the equations of slopes into those of an outcome |
| `equations.R` | `get_equations()`: notation and LaTeX. Combined equations use `expand_outcome()` too |
| `apa7.R` | `apa_population()` and the `apa_parameters()` method, registered only if apa7 is installed. Uses only what apa7 exports; with a `fit`, it adds a column to apa7's own table |
| `ggdiagram.R` (not built) | Path diagrams |

---

*Drafted with AI assistance (Claude Opus 5.6, Anthropic). Reviewed and edited by W. Joel Schneider, CEHD, Temple University.*
