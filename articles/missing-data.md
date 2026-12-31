# Simulating Missing Data

Real data sets have missing values. Whether they cause bias depends on
*why* the values are missing. There are three possibilities:

- **Missing completely at random (MCAR):** whether a value is missing
  has nothing to do with the data.
- **Missing at random (MAR):** whether a value is missing depends only
  on values that were observed.
- **Missing not at random (MNAR):** whether a value is missing depends
  on values that were not observed, such as the missing value itself.

With real data, we cannot be sure which one is true. With simulated
data, we decide. The simlevels package has no special functions for
this, because none are needed: whether a value is missing is a binary
variable, and it can have its own equation.

``` r

library(simlevels)
```

## Write an equation for what is missing

Here, students’ vocabulary and their teacher’s conscientiousness affect
their reading. The model also has three binary variables, one for each
kind of missing data:

``` r

m <- ml_model('
level: student
  Reading ~ .4*Vocab
  mcar ~ -0.85*1
  mar  ~ -1*1 + 1*Vocab
  mnar ~ -1*1 + 1*Reading
level: class
  Reading ~ .2*Consc
  Reading ~~ .1*Reading
  Vocab   ~~ .2*Vocab
', family = list(mcar = binomial, mar = binomial, mnar = binomial), standardized = TRUE)
#> Variances not specified, so assumed:
#>   0 at the class level: mar, mcar, mnar
#> Residual variances that give normal variables a total variance of 1:
#>   at the student level: Reading = 0.7, Vocab = 0.8
#>   at the class level: Consc = 1
```

With `standardized = TRUE`, vocabulary, conscientiousness, and reading
each have a mean of 0 and a total variance of 1. The binary variables
are not standardized.

The equations of a binary variable are about the log odds that it is 1.
Here, 1 means that the student’s reading score is missing:

- `mcar` has only an intercept, so all students are equally likely to
  have a missing score.
- `mar` depends on vocabulary, which is observed for everyone. Students
  with larger vocabularies are more likely to have a missing score.
- `mnar` depends on the reading score itself. Better readers are more
  likely to have a missing score.

## Remove the values

Simulate complete data first. Then set the values to `NA` where the
binary variable is 1:

``` r

d <- sim_multilevel(m, n = list(class = 200, student = 20), errors = FALSE)

d_mcar <- d_mar <- d_mnar <- d
d_mcar$Reading[d$mcar == 1] <- NA
d_mar$Reading[d$mar == 1] <- NA
d_mnar$Reading[d$mnar == 1] <- NA

d_mar[c("class", "Vocab", "mar", "Reading")]
#> # A tibble: 4,000 × 4
#>    class  Vocab   mar Reading
#>    <int>  <dbl> <dbl>   <dbl>
#>  1     1 -0.266     0  -1.68 
#>  2     1 -1.70      0  -0.950
#>  3     1 -0.607     0  -2.34 
#>  4     1 -0.807     1  NA    
#>  5     1 -1.33      0  -0.426
#>  6     1 -2.98      0  -2.17 
#>  7     1 -1.39      0  -1.70 
#>  8     1 -1.64      0  -1.48 
#>  9     1 -0.630     0  -1.31 
#> 10     1 -1.16      0  -1.70 
#> # ℹ 3,990 more rows
```

The complete data are still in `d`, so we can always see what is
missing.

## What missing data do to the estimates

We fit the same model to the complete data and to each incomplete data
set. The `lmer()` function leaves out students with missing scores.

``` r

f <- get_formula(m, "Reading")
f
#> Reading ~ Vocab + Consc + (1 | class)

data_sets <- list(Complete = d, MCAR = d_mcar, MAR = d_mar, MNAR = d_mnar)
fits <- lapply(data_sets, \(x) lme4::lmer(f, data = x))
```

If `fit` is a list of models,
[`apa_population()`](https://wjschne.github.io/simlevels/reference/apa_population.md)
puts their estimates side by side, next to the population values:

``` r

apa_population(m, fit = fits)
```

| Variable            | Population | Complete |     | MCAR |     | MAR  |     | MNAR  |
|---------------------|------------|----------|-----|------|-----|------|-----|-------|
|                     |            | B        |     | B    |     | B    |     | B     |
| Fixed effects       |            |          |     |      |     |      |     |       |
| Constant            | 0.00       | 0.00     |     | 0.01 |     | 0.02 |     | −0.21 |
| Vocab               | 0.40       | 0.41     |     | 0.41 |     | 0.43 |     |  0.37 |
| Consc               | 0.20       | 0.17     |     | 0.16 |     | 0.17 |     |  0.13 |
| Random effects (SD) |            |          |     |      |     |      |     |       |
| Class               |            |          |     |      |     |      |     |       |
| Constant            | 0.32       | 0.34     |     | 0.33 |     | 0.34 |     |  0.30 |
| Residual            | 0.84       | 0.85     |     | 0.85 |     | 0.85 |     |  0.80 |

Table 1: Estimates From Complete and Incomplete Data

With MCAR and MAR data, the estimates are near the population values.
There is less information, so they are less precise, but they are not
biased. With MNAR data, they are biased. Because the best readers are
often missing, the mean of reading is too low, and so are the effects of
its predictors.

### MAR data can cause bias, too

MAR data do not cause bias here because the model includes `Vocab`,
which is what makes scores missing. If we leave it out and estimate only
the mean of reading, which is 0 in the population, the result is
different:

``` r

get_mean <- function(data) {
  unname(lme4::fixef(lme4::lmer(Reading ~ 1 + (1 | class), data = data)))
}
round(sapply(data_sets, get_mean), 2)
#> Complete     MCAR      MAR     MNAR 
#>    -0.01     0.00    -0.08    -0.26
```

Students with large vocabularies tend to be good readers, and their
scores are often missing. A model without vocabulary cannot take that
into account, so its estimate of the mean is too low.

## Choose how much is missing

If nothing predicts what is missing, the intercept is the log odds of
the proportion you want. For 30%:

``` r

qlogis(.30)
#> [1] -0.8472979
```

If there are predictors, the intercept also depends on how much they
vary. Find it with simulated data: Look for the intercept that makes the
mean probability equal to the proportion you want. For 30% missing and a
slope of 1 for `Vocab`:

``` r

too_many <- function(intercept) {
  mean(plogis(intercept + 1 * d$Vocab)) - .30
}
uniroot(too_many, interval = c(-10, 10))$root
#> [1] -1.00753
```

That is why the intercepts in the model above are about -1. The
proportion that is missing in each data set varies around 30%:

``` r

colMeans(d[c("mcar", "mar", "mnar")])
#>    mcar     mar    mnar 
#> 0.30425 0.30100 0.30600
```

The slope says how strongly missing values depend on the predictor. A
slope of 0 is the same as MCAR.

## A class variable that is missing for whole classes

If a teacher does not fill out a questionnaire, the teacher’s
conscientiousness is missing for every student in the class. To simulate
this, put the equation at the class level. In this model, teachers of
classes with fewer resources are less likely to respond:

``` r

m_class <- ml_model('
level: student
  Reading ~ .4*Vocab
level: class
  Reading ~ .2*Consc
  Reading ~~ .1*Reading
  Vocab   ~~ .2*Vocab
  no_response ~ -1*1 + -0.5*Resources
', family = list(no_response = binomial), standardized = TRUE)
#> Residual variances that give normal variables a total variance of 1:
#>   at the student level: Reading = 0.7, Vocab = 0.8
#>   at the class level: Consc = 1, Resources = 1

d_class <- sim_multilevel(m_class, n = list(class = 100, student = 20), errors = FALSE)
d_class$Consc[d_class$no_response == 1] <- NA
```

`Consc` is missing for all 20 students of a class, or for none of them:

``` r

n_missing <- tapply(is.na(d_class$Consc), d_class$class, sum)
table(n_missing)
#> n_missing
#>  0 20 
#> 69 31
```

A mixed model with `Consc` as a predictor would leave out all the
students in these classes, including their reading scores.

## Dropout

In longitudinal studies, people drop out. Once they have left, all their
later scores are missing.

Here, people are measured on 5 occasions, and their scores go up by 2
points each time, on average. On each occasion, people with low scores
are more likely to drop out:

``` r

growth <- ml_model('
level: occasion
  Score ~ rv("s_time")*time
  Score ~~ 25*Score
  drop ~ 8*1 + -0.2*Score
level: person
  Score  ~ 50*1
  s_time ~ 2*1
  Score  ~~ 25*Score
  s_time ~~ 1*s_time
', family = list(drop = binomial))
#> Variances not specified, so assumed:
#>   1 at the occasion level: time
#>   0 at the person level: drop, time

d_growth <- sim_multilevel(
  growth,
  n = list(person = 500, occasion = 5),
  values = list(time = 0:4),
  errors = FALSE
)
```

The message about the variance of `time` can be ignored, because its
values are supplied in `values`.

For a person with a score of 50, the log odds of dropping out are 8 -
0.2 × 50 = -2, which is a probability of 0.12.

### Dropout that depends on the current score (MNAR)

The score that makes a person drop out is never observed, so these data
are MNAR. Two steps are needed:

1.  Nobody drops out on the first occasion, so that everyone has at
    least one score.
2.  After the first time that `drop` is 1, everything is missing. Within
    each person, [`cummax()`](https://rdrr.io/r/base/cumsum.html)
    changes all the values after the first 1 to 1.

``` r

remove_after_dropout <- function(data, drop) {
  drop[data$time == 0] <- 0
  gone <- ave(drop, data$person, FUN = cummax)
  data$Score[gone == 1] <- NA
  data
}

growth_mnar <- remove_after_dropout(d_growth, d_growth$drop)
```

This works because the rows of each person are in order of time.

### Dropout that depends on the previous score (MAR)

People might drop out because of how they did *last* time. That score
was observed, so these data are MAR. An equation cannot refer to an
earlier occasion, so this kind of dropout is simulated afterward. The
numbers are the same as in the equation of `drop`:

``` r

previous <- ave(d_growth$Score, d_growth$person, FUN = \(x) c(NA, x[-length(x)]))
probability <- plogis(8 - 0.2 * previous)
probability[d_growth$time == 0] <- 0
drop_mar <- rbinom(nrow(d_growth), size = 1, prob = probability)

growth_mar <- remove_after_dropout(d_growth, drop_mar)
```

### Compare the results

The percentage of people who are still in the study at each time:

``` r

growth_sets <- list(Complete = d_growth, MAR = growth_mar, MNAR = growth_mnar)
remaining <- sapply(growth_sets, \(x) tapply(!is.na(x$Score), x$time, mean))
round(100 * remaining)
#>   Complete MAR MNAR
#> 0      100 100  100
#> 1      100  78   86
#> 2      100  67   79
#> 3      100  63   74
#> 4      100  59   71
```

The mean of the observed scores at each time:

``` r

observed <- sapply(growth_sets, \(x) tapply(x$Score, x$time, mean, na.rm = TRUE))
round(observed, 1)
#>   Complete  MAR MNAR
#> 0     49.9 49.9 49.9
#> 1     52.0 52.7 53.3
#> 2     54.3 55.7 55.7
#> 3     55.8 57.3 57.6
#> 4     58.0 59.9 60.1
```

In both incomplete data sets, the observed means go up too fast, because
the people with low scores have left. Mixed models do better than the
means:

``` r

f_growth <- get_formula(growth, "Score")
growth_fits <- lapply(growth_sets, \(x) lme4::lmer(f_growth, data = x))
```

``` r

apa_population(growth, fit = growth_fits)
```

| Variable            | Population | Complete |     | MAR   |     | MNAR  |
|---------------------|------------|----------|-----|-------|-----|-------|
|                     |            | B        |     | B     |     | B     |
| Fixed effects       |            |          |     |       |     |       |
| Constant            | 50.00      | 49.99    |     | 49.92 |     | 50.21 |
| Time                |  2.00      |  2.00    |     |  1.91 |     |  2.30 |
| Random effects (SD) |            |          |     |       |     |       |
| Person              |            |          |     |       |     |       |
| Constant            |  5.00      |  5.54    |     |  5.66 |     |  5.41 |
| Time                |  1.00      |  1.10    |     |  1.10 |     |  0.99 |
| r (Constant, Time)  |   .00      |  −.21    |     |  −.20 |     |  −.42 |
| Residual            |  5.00      |  4.97    |     |  4.89 |     |  4.89 |

Table 2: Estimates of Growth With and Without Dropout

With MAR dropout, the estimated growth is near the population value of
2, even though the observed means are misleading. The model uses each
person’s earlier scores, and those are what dropout depends on. With
MNAR dropout, the model overestimates growth.

## Ideas for a simulation study

One data set shows what can happen, but not how often or how much on
average. To find out, simulate many data sets with the `reps` argument
of
[`sim_multilevel()`](https://wjschne.github.io/simlevels/reference/sim_multilevel.md),
and repeat these steps for each one (see
[`vignette("simlevels")`](https://wjschne.github.io/simlevels/articles/simlevels.md)).
You could compare

- weak and strong dependence, by changing the slope of the missing data
  equation
- mixed models, multiple imputation, and leaving out everyone with any
  missing value
- values that are missing for students with those that are missing for
  whole classes

If you need an exact percentage of missing values, or many patterns of
missing values at once, see `ampute()` in the
[mice](https://amices.org/mice/) package. It treats each row of the data
as separate from the others, so it cannot remove a class variable for
whole classes unless you give it a data set with one row for each class.

------------------------------------------------------------------------

*Drafted with AI assistance (Claude Opus 5.6, Anthropic). Reviewed and
edited by W. Joel Schneider, CEHD, Temple University.*
