# Getting Started with simlevels

The simlevels package simulates multilevel data, such as students in
classes in schools. You write a model as a set of equations, say how
many units there are at each level, and get a data set in which the
equations are true.

- *Students* can see what each part of a multilevel model does to data.
- *Methodologists* can simulate many data sets from a model with any
  number of nested levels.

``` r

library(simlevels)
```

## A first model

Suppose that students’ vocabulary predicts their reading scores, and
that students are in classes whose teachers differ in conscientiousness.
Teachers matter in two ways:

- Classes with more conscientious teachers have higher reading scores.
- In those classes, reading depends less on vocabulary.

Each level of the model has its own block of equations, starting with
the lowest level:

``` r

m <- ml_model('
level: student
  Reading ~ rv("s_vocab")*Vocab
  Reading ~~ 2500*Reading
  Vocab   ~~ 1*Vocab
level: class
  Reading ~ 500*1 + 20*Consc
  s_vocab ~ 30*1 + -4*Consc
  Consc   ~~ 1*Consc
  Reading ~~ 625*Reading
  s_vocab ~~ 100*s_vocab
  Reading ~~ cor(-.4)*s_vocab
')
#> Variances not specified, so assumed:
#>   0 at the class level: Vocab
```

The message lists every variance that you did not specify, along with
the value it was given. Here, average vocabulary does not differ from
class to class.

The equations use the syntax of the [lavaan](https://lavaan.ugent.be/)
package:

| Syntax | Meaning |
|:---|:---|
| `Reading ~ 20*Consc` | The effect of `Consc` on `Reading` is 20 |
| `Reading ~ 500*1` | The intercept of `Reading` is 500 |
| `Reading ~ rv("s_vocab")*Vocab` | The effect of `Vocab` is a random slope named `s_vocab` |
| `Reading ~~ 625*Reading` | The residual variance of `Reading` at this level is 625 |
| `Reading ~~ 5*Vocab` | The residual covariance is 5 |
| `Reading ~~ cor(-.4)*s_vocab` | The residual correlation is −.4 (not in lavaan) |
| `X:Z` | The product of `X` and `Z` |
| `X:X` | `X` squared |

Table 1: Model syntax

A random slope is an outcome like any other. In this model, `s_vocab`
has its own equation at the class level: its mean is 30, and it falls by
4 points for each unit of `Consc`. An effect on a slope is a
*cross-level interaction*.

A variable *belongs* to the lowest level where it appears. `Reading` is
a student-level variable, so its equation at the class level is about
the class’s intercept.

To see the whole model in mathematical notation, use
[`get_equations()`](https://wjschne.github.io/simlevels/reference/get_equations.md):

``` r

get_equations(m)
```

``` math
\begin{aligned}
&\textbf{Level 1: student} \\
\text{Reading}_{ij} &= b_{\text{Reading},j} + \text{s\_vocab}_{j} \, \text{Vocab}_{ij} + e_{\text{Reading},ij} \\
e_{\text{Reading},ij} &\sim N(0, 2500) \\
\text{Vocab}_{ij} &\sim N(0, 1) \\
&\textbf{Level 2: class} \\
b_{\text{Reading},j} &= 500 + 20\text{Consc}_{j} + u_{\text{Reading},j} \\
\text{s\_vocab}_{j} &= 30 - 4\text{Consc}_{j} + u_{\text{s\_vocab},j} \\
\begin{bmatrix} u_{\text{Reading},j} \\ u_{\text{s\_vocab},j} \end{bmatrix} &\sim N\left(\begin{bmatrix} 0 \\ 0 \end{bmatrix}, \begin{bmatrix} 625 & -100 \\ -100 & 100 \end{bmatrix}\right) \\
\text{Consc}_{j} &\sim N(0, 1)
\end{aligned}
```

The name in a subscript says which variable a random intercept (*b*),
random effect (*u*), or residual (*e*) belongs to. If a model has only
one outcome, as this one does, its coefficients can be numbered instead,
as in many textbooks:

``` r

get_equations(m, numbered = TRUE)
```

``` math
\begin{aligned}
&\textbf{Level 1: student} \\
\text{Reading}_{ij} &= \beta_{0j} + \beta_{1j} \, \text{Vocab}_{ij} + e_{ij} \\
e_{ij} &\sim N(0, 2500) \\
\text{Vocab}_{ij} &\sim N(0, 1) \\
&\textbf{Level 2: class} \\
\beta_{0j} &= 500 + 20\text{Consc}_{j} + u_{0j} \\
\beta_{1j} &= 30 - 4\text{Consc}_{j} + u_{1j} \\
\begin{bmatrix} u_{0j} \\ u_{1j} \end{bmatrix} &\sim N\left(\begin{bmatrix} 0 \\ 0 \end{bmatrix}, \begin{bmatrix} 625 & -100 \\ -100 & 100 \end{bmatrix}\right) \\
\text{Consc}_{j} &\sim N(0, 1)
\end{aligned}
```

## Simulate data

The `n` argument has one entry for each level. For the highest level, it
is the number of units. For lower levels, it is the number of units in
each cluster.

``` r

d <- sim_multilevel(m, n = list(class = 100, student = 25))
d
#> # A tibble: 2,500 × 9
#>    class Reading  Vocab Consc n_student s_vocab u_Reading_class u_s_vocab_class
#>    <int>   <dbl>  <dbl> <dbl>     <int>   <dbl>           <dbl>           <dbl>
#>  1     1    504.  0.963 -1.20        25    29.3            25.5           -5.47
#>  2     1    544. -0.409 -1.20        25    29.3            25.5           -5.47
#>  3     1    472. -0.785 -1.20        25    29.3            25.5           -5.47
#>  4     1    485. -0.713 -1.20        25    29.3            25.5           -5.47
#>  5     1    554.  0.668 -1.20        25    29.3            25.5           -5.47
#>  6     1    652.  0.854 -1.20        25    29.3            25.5           -5.47
#>  7     1    571.  1.11  -1.20        25    29.3            25.5           -5.47
#>  8     1    543. -0.318 -1.20        25    29.3            25.5           -5.47
#>  9     1    488. -0.284 -1.20        25    29.3            25.5           -5.47
#> 10     1    531.  0.187 -1.20        25    29.3            25.5           -5.47
#> # ℹ 2,490 more rows
#> # ℹ 1 more variable: e_Reading <dbl>
```

There is one row for each student. After the class ID and the variables
are

- `n_student`, the number of students in the class
- `s_vocab`, the class’s true slope
- `u_Reading_class` and `u_s_vocab_class`, the class’s random effects
- `e_Reading`, the student’s residual

With real data, we never see the last four of these columns. With
simulated data, we can check that each score is exactly what the
equations say it is:

``` r

rebuilt <- with(
  d,
  500 + 20 * Consc + u_Reading_class + s_vocab * Vocab + e_Reading
)
all.equal(d$Reading, rebuilt)
#> [1] TRUE
```

If you do not need the random effects and residuals, use
`errors = FALSE`.

In [Figure 1](#fig-slopes), each gray line is the true regression line
of one class. The lines differ in height because the intercepts vary,
and in steepness because the slopes vary.

``` r

library(ggplot2)
classes <- d[!duplicated(d$class), ]
classes$intercept <- 500 + 20 * classes$Consc + classes$u_Reading_class

ggplot(d, aes(Vocab, Reading)) +
  geom_point(size = 0.4, alpha = 0.25) +
  geom_abline(
    data = classes,
    aes(intercept = intercept, slope = s_vocab),
    color = "gray50",
    alpha = 0.5
  ) +
  geom_abline(
    intercept = 500,
    slope = 30,
    color = "#a41e35",
    linewidth = 1.5
  ) +
  labs(x = "Vocabulary", y = "Reading") +
  theme_minimal(base_size = 14)
```

![Scatterplot of reading by vocabulary for 2,500 students. One hundred
gray lines, one for each class, mostly slope upward, with different
heights and steepness. A thick red line, for a class with an average
teacher, runs through the
middle.](simlevels_files/figure-html/fig-slopes-1.png)

Figure 1: The True Regression Lines of 100 Classes, With the Line for a
Class With an Average Teacher in Red

## Fit the model

[`get_formula()`](https://wjschne.github.io/simlevels/reference/get_formula.md)
writes the formula that the [lme4](https://github.com/lme4/lme4) package
needs, and
[`get_parameters()`](https://wjschne.github.io/simlevels/reference/get_parameters.md)
gets the population values that the fitted model is trying to estimate:

``` r

f <- get_formula(m, "Reading")
f
#> Reading ~ Vocab + Consc + Vocab:Consc + (1 + Vocab | class)
p <- get_parameters(m, "Reading")
p
#> # A tibble: 8 × 5
#>   type       group    term        term2 value
#>   <chr>      <chr>    <chr>       <chr> <dbl>
#> 1 fixed      <NA>     (Intercept) <NA>    500
#> 2 fixed      <NA>     Vocab       <NA>     30
#> 3 fixed      <NA>     Consc       <NA>     20
#> 4 fixed      <NA>     Vocab:Consc <NA>     -4
#> 5 variance   class    (Intercept) <NA>    625
#> 6 variance   class    Vocab       <NA>    100
#> 7 covariance class    (Intercept) Vocab  -100
#> 8 variance   Residual <NA>        <NA>   2500
```

The formula has the interaction of `Vocab` and `Consc` because `Consc`
predicts the slope of `Vocab`. To see why, substitute the equation of
the slope into the equation of `Reading`:

``` r

get_equations(m, combined = TRUE)
```

``` math
\begin{aligned}
\text{Reading}_{ij} &= 500 + 30\text{Vocab}_{ij} + 20\text{Consc}_{j} - 4\text{Vocab}_{ij} \, \text{Consc}_{j} \\
&\quad {} + u_{\text{Reading},j} + u_{\text{s\_vocab},j} \, \text{Vocab}_{ij} + e_{\text{Reading},ij} \\
\begin{bmatrix} u_{\text{Reading},j} \\ u_{\text{s\_vocab},j} \end{bmatrix} &\sim N\left(\begin{bmatrix} 0 \\ 0 \end{bmatrix}, \begin{bmatrix} 625 & -100 \\ -100 & 100 \end{bmatrix}\right) \\
\text{Consc}_{j} &\sim N(0, 1) \\
e_{\text{Reading},ij} &\sim N(0, 2500) \\
\text{Vocab}_{ij} &\sim N(0, 1)
\end{aligned}
```

Now we can compare the estimates with the truth:

``` r

fit <- lme4::lmer(f, data = d)
data.frame(
  population = p$value[p$type == "fixed"],
  estimate = round(lme4::fixef(fit), 2)
)
#>             population estimate
#> (Intercept)        500   499.95
#> Vocab               30    28.49
#> Consc               20    23.90
#> Vocab:Consc         -4    -5.56
```

The estimates are near the population values, but not equal to them,
because this is only one sample of 100 classes.

## Tables for a paper

With the [apa7](https://wjschne.github.io/apa7/) package,
[`apa_population()`](https://wjschne.github.io/simlevels/reference/apa_population.md)
makes an APA-style table of the population values. Variability is shown
as standard deviations and correlations, even though the model is
written with variances.

``` r

apa_population(m, labels = c(Consc = "Conscientiousness"))
```

| Variable                 | Population |
|--------------------------|------------|
| Student level            |            |
| Reading                  |            |
| Vocab                    | random     |
| Residual (SD)            |  50.00     |
| Vocab (SD)               |   1.00     |
| Class level              |            |
| Reading                  |            |
| Constant                 | 500.00     |
| Conscientiousness        |  20.00     |
| Residual (SD)            |  25.00     |
| Conscientiousness (SD)   |   1.00     |
| Vocab slope              |            |
| Constant                 |  30.00     |
| Conscientiousness        |  −4.00     |
| Residual (SD)            |  10.00     |
| r (Reading, Vocab slope) |   −.40     |

Table 2: Population Values of the Reading Model

With a fitted model, the population values are beside the estimates:

``` r

apa_population(m, fit = fit)
#> ℹ Degrees of freedom are Satterthwaite approximations, because Kenward-Roger is
#>   slow with more than 2,000 rows.
#> ℹ Use `ci_method = "kenward"` for Kenward-Roger.
#> This message is displayed once every 8 hours.
```

| Variable            | Population | B      | SE   | t      | df    | p      |
|---------------------|------------|--------|------|--------|-------|--------|
| Fixed effects       |            |        |      |        |       |        |
| Constant            | 500.00     | 499.95 | 2.66 | 188.07 | 97.83 | \<.001 |
| Vocab               |  30.00     |  28.49 | 1.52 |  18.72 | 98.55 | \<.001 |
| Consc               |  20.00     |  23.90 | 2.48 |   9.65 | 97.99 | \<.001 |
| Vocab × Consc       |  −4.00     |  −5.56 | 1.42 |  −3.92 | 99.35 | \<.001 |
| Random effects (SD) |            |        |      |        |       |        |
| Class               |            |        |      |        |       |        |
| Constant            |  25.00     |  24.36 |      |        |       |        |
| Vocab               |  10.00     |  11.12 |      |        |       |        |
| r (Constant, Vocab) |   −.40     |   −.52 |      |        |       |        |
| Residual            |  50.00     |  49.08 |      |        |       |        |

Table 3: Population Values and Estimates

## Cluster sizes that vary

Real classes are not all the same size. The size of the clusters can be

- a number, if they are all the same size: `student = 25`
- a vector with one size for each cluster: `student = c(18, 25, 31)`
- a function that is given the number of clusters and returns a size for
  each

A function lets the sizes come from any distribution. Here, class sizes
have a Poisson distribution with a mean of 12:

``` r

d <- sim_multilevel(m, n = list(class = 200, student = \(k) rpois(k, 12)))
summary(d$n_student[!duplicated(d$class)])
#>    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
#>    4.00   10.00   12.00   12.05   14.00   25.00
```

Every cluster has at least `min_size` units, which is 1 unless you
change it. If a size is rounded or raised to the minimum, a message says
so. Raising sizes makes the mean size larger than the one you asked for:

``` r

d <- sim_multilevel(
  m,
  n = list(class = 200, student = \(k) rpois(k, 12)),
  min_size = 10
)
#> 56 of 200 sizes in `n$student` were raised to `min_size`, 10. The mean size went from 12.12 to 12.72.
```

## Predictors with their own equations

Predictors can have equations too, which makes the model a multilevel
path analysis. In this model, the resources for each class affect its
teacher, the teacher affects vocabulary, and vocabulary affects reading.
The size of the class, `n_student`, is a predictor as well.

``` r

m_path <- ml_model('
level: student
  Vocab   ~ rv("s_ses")*SES
  Reading ~ 5*SES + rv("s_vocab")*Vocab
  Reading ~~ 2500*Reading
level: class
  Consc   ~ 0.5*Resources
  Vocab   ~ 0.3*Consc
  s_ses   ~ 0.4*1
  s_vocab ~ 30*1 + -4*Consc
  Reading ~ 500*1 + 20*Consc + -1*n_student
  Reading ~~ 625*Reading
')
#> Variances not specified, so assumed:
#>   1 at the student level: SES, Vocab
#>   1 at the class level: Consc, Resources
#>   0 at the class level: SES, Vocab, s_ses, s_vocab
sim_multilevel(
  m_path,
  n = list(class = 50, student = \(k) rpois(k, 20)),
  errors = FALSE
)
#> # A tibble: 1,069 × 7
#>    class   Vocab Reading Consc     SES Resources n_student
#>    <int>   <dbl>   <dbl> <dbl>   <dbl>     <dbl>     <int>
#>  1     1  0.847     462.  1.45 -0.0407     0.687        19
#>  2     1  1.33      514.  1.45  0.976      0.687        19
#>  3     1  1.01      528.  1.45 -1.31       0.687        19
#>  4     1 -0.193     510.  1.45  0.102      0.687        19
#>  5     1 -2.15      419.  1.45 -1.89       0.687        19
#>  6     1  0.753     409.  1.45 -0.0874     0.687        19
#>  7     1  1.33      544.  1.45 -0.415      0.687        19
#>  8     1  0.720     562.  1.45 -0.576      0.687        19
#>  9     1 -0.0952    431.  1.45 -0.794      0.687        19
#> 10     1 -0.186     475.  1.45  2.62       0.687        19
#> # ℹ 1,059 more rows
```

You do not need to simulate the predictors first, or to put the
equations in any order. simlevels works out what depends on what. A
model in which a variable affects itself, directly or through other
variables, is an error.

Because the model has several outcomes, each has its own formula:

``` r

get_formula(m_path, "Vocab")
#> Vocab ~ SES + Consc
get_formula(m_path, "Reading")
#> Reading ~ SES + Vocab + Consc + n_student + Vocab:Consc + (1 | 
#>     class)
```

## Three levels and a curve

A model can have as many levels as you need. Here, students are in
classes, and classes are in schools. Practice improves skill, but less
and less: the effect of `Practice:Practice`, or practice squared, is
negative. The effect of practice differs across both classes and
schools.

``` r

m3 <- ml_model('
level: student
  Skill    ~ rv("s_prac")*Practice + -2*Practice:Practice
  Skill    ~~ 25*Skill
  Practice ~~ 1*Practice
level: class
  Skill    ~ 3*Consc
  s_prac   ~ 1.5*Consc
  Consc    ~~ 1*Consc
  Skill    ~~ 9*Skill
  s_prac   ~~ 1*s_prac
level: school
  Skill     ~ 50*1 + 4*Resources
  s_prac    ~ 5*1 + 1*Resources
  Consc     ~ 0.5*Resources
  Resources ~~ 1*Resources
  Skill     ~~ 4*Skill
  s_prac    ~~ 0.5*s_prac
')
#> Variances not specified, so assumed:
#>   0 at the class level: Practice
#>   0 at the school level: Consc, Practice
sim_multilevel(
  m3,
  n = list(
    school = 40,
    class = \(k) rpois(k, 6),
    student = \(k) sample(15:30, k, replace = TRUE)
  ),
  errors = FALSE
)
#> # A tibble: 5,163 × 8
#>    school class Skill Practice Consc Resources n_student n_class
#>     <int> <int> <dbl>    <dbl> <dbl>     <dbl>     <int>   <int>
#>  1      1     1  55.4 -0.404   0.774     0.340        20      10
#>  2      1     1  61.3  0.785   0.774     0.340        20      10
#>  3      1     1  46.7 -0.0965  0.774     0.340        20      10
#>  4      1     1  43.9 -1.42    0.774     0.340        20      10
#>  5      1     1  52.2 -0.0102  0.774     0.340        20      10
#>  6      1     1  59.3  0.348   0.774     0.340        20      10
#>  7      1     1  56.7 -0.0852  0.774     0.340        20      10
#>  8      1     1  55.1  0.231   0.774     0.340        20      10
#>  9      1     1  56.3  1.15    0.774     0.340        20      10
#> 10      1     1  54.9 -0.00957 0.774     0.340        20      10
#> # ℹ 5,153 more rows
get_formula(m3, "Skill")
#> Skill ~ Practice + Consc + Resources + I(Practice^2) + Practice:Consc + 
#>     Practice:Resources + (1 + Practice | class) + (1 + Practice | 
#>     school)
```

## Growth over time

In a longitudinal study, occasions are nested in people. Some predictors
in such a study are not random draws from a normal distribution. The
researcher decides when to measure people and who gets the treatment.
Use the `values` argument for variables like these.

In this model, scores grow by about 2 points per occasion, and by 3 more
in the treatment group:

``` r

m_growth <- ml_model('
level: occasion
  Score ~ rv("s_time")*time
  Score ~~ 9*Score
level: person
  Score  ~ 50*1
  s_time ~ 2*1 + 3*treatment
  Score  ~~ 25*Score
  s_time ~~ 1*s_time
', supplied = c("time", "treatment"))
d_growth <- sim_multilevel(
  m_growth,
  n = list(person = 100, occasion = 5),
  values = list(
    time = 0:4,
    treatment = \(k) rbinom(k, size = 1, prob = .5)
  ),
  errors = FALSE
)
d_growth
#> # A tibble: 500 × 5
#>    person Score  time treatment n_occasion
#>     <int> <dbl> <dbl>     <dbl>      <int>
#>  1      1  45.7     0         0          5
#>  2      1  49.7     1         0          5
#>  3      1  53.8     2         0          5
#>  4      1  54.4     3         0          5
#>  5      1  48.7     4         0          5
#>  6      2  52.5     0         0          5
#>  7      2  60.8     1         0          5
#>  8      2  57.7     2         0          5
#>  9      2  58.7     3         0          5
#> 10      2  56.8     4         0          5
#> # ℹ 490 more rows
```

The model does not say anything about `time` and `treatment` except
their effects. Naming them in `supplied` tells
[`ml_model()`](https://wjschne.github.io/simlevels/reference/ml_model.md)
that you will give their values later. Without it, the data would be the
same, but the model would list a variance for each, which
[`sim_multilevel()`](https://wjschne.github.io/simlevels/reference/sim_multilevel.md)
would not use.

An entry in `values` can be

- a vector with the values in every cluster, such as `0:4`, if the
  clusters all have that size
- a function that is given the number of units in a cluster and returns
  a value for each

If people have different numbers of occasions, use a function for the
times: `time = \(k) seq_len(k) - 1`. The function is called once for
each person. A variable at the highest level, such as `treatment`, has
no clusters above it, so its function is called once, for all of the
people.

### Autocorrelated residuals

A person who scores higher than expected on one occasion often does so
on the next one, too. To make residuals that are close in time alike,
add [`ar()`](https://rdrr.io/r/stats/ar.html) to the residual variance:

``` r

m_ar <- ml_model('
level: occasion
  Score ~ rv("s_time")*time
  Score ~~ 9*Score + ar(.5, time)*Score
level: person
  Score  ~ 50*1
  s_time ~ 2*1
  Score  ~~ 25*Score
  s_time ~~ 1*s_time
', supplied = "time")
d_ar <- sim_multilevel(
  m_ar,
  n = list(person = 200, occasion = 6),
  values = list(time = c(0, 1, 2, 4, 6, 9))
)
```

With `ar(.5, time)`, residuals that are 1 unit of time apart correlate
.5, those that are 2 apart correlate .5² = .25, and those that are 3
apart correlate .5³ = 0.125. The residual variance is still 9. If you
leave out the time variable, as in `ar(.5)`, the residuals of
neighboring occasions correlate .5, however far apart they are in time.

lme4 cannot estimate autocorrelations, but the nlme package can. Its
`corCAR1()` goes with `ar(.5, time)`, and its `corAR1()` with `ar(.5)`:

``` r

fit_ar <- nlme::lme(
  Score ~ time,
  random = ~ time | person,
  correlation = nlme::corCAR1(form = ~ time | person),
  data = d_ar
)
```

The last row of the table is the autocorrelation:

``` r

apa_population(m_ar, fit = fit_ar)
```

| Variable                     | Population | B     | SE   | t(999) | p      |
|------------------------------|------------|-------|------|--------|--------|
| Fixed effects                |            |       |      |        |        |
| Constant                     | 50.00      | 50.72 | 0.40 | 126.87 | \<.001 |
| Time                         |  2.00      |  1.98 | 0.07 |  26.72 | \<.001 |
| Random effects (SD)          |            |       |      |        |        |
| Person                       |            |       |      |        |        |
| Constant                     |  5.00      |  5.13 |      |        |        |
| Time                         |  1.00      |  0.95 |      |        |        |
| r (Constant, Time)           |   .00      |  −.01 |      |        |        |
| Residual                     |  3.00      |  2.88 |      |        |        |
| Residual autocorrelation (φ) |   .50      |   .48 |      |        |        |

Table 4: Population Values and Estimates With Autocorrelated Residuals

The estimates are near the population values. A model without the
autocorrelation would estimate the average growth well, but it would
mistake some of the autocorrelation for differences between people, and
overestimate the variances of the random intercepts and slopes.

## Binary, count, and ordinal outcomes

Some outcomes are not normal. In this model, students with lower grades
have more absences, which is a count, and students with more absences
are more likely to drop out, which is binary. Some schools have a
program to prevent dropout. The `family` argument of
[`ml_model()`](https://wjschne.github.io/simlevels/reference/ml_model.md)
says which variables are not normal:

``` r

m_dropout <- ml_model('
level: student
  Absences ~ 1.5*1 + -0.3*GPA
  Dropout  ~ 0.5*Absences + -0.6*GPA
level: school
  Dropout  ~ -2*1 + -1*Program
  Dropout  ~~ 1*Dropout
',
family = list(Absences = poisson, Dropout = binomial), supplied = c("GPA", "Program"))
#> Variances not specified, so assumed:
#>   0 at the school level: Absences
get_equations(m_dropout)
```

``` math
\begin{aligned}
&\textbf{Level 1: student} \\
\text{Absences}_{ij} &\sim \text{Poisson}(\lambda_{\text{Absences},ij}) \\
\log(\lambda_{\text{Absences},ij}) &= 1.5 - 0.3\text{GPA}_{ij} \\
\text{Dropout}_{ij} &\sim \text{Bernoulli}(\pi_{\text{Dropout},ij}) \\
\text{logit}(\pi_{\text{Dropout},ij}) &= b_{\text{Dropout},j} + 0.5\text{Absences}_{ij} - 0.6\text{GPA}_{ij} \\
&\textbf{Level 2: school} \\
b_{\text{Dropout},j} &= -2 - \text{Program}_{j} + u_{\text{Dropout},j} \\
u_{\text{Dropout},j} &\sim N(0, 1)
\end{aligned}
```

As in [`glm()`](https://rdrr.io/r/stats/glm.html), the equations are
about a function of the expected value. By default, that is the log odds
for a binary variable and the log of the mean for a count. For another
link, use the family with its link, such as `binomial("probit")` or
`poisson("identity")`.

These variables have no residual variance to specify, because it depends
on the expected value. The random intercept of `Dropout` has a variance
of 1 on the log odds scale.

`GPA` and `Program` have no equations, so we can supply their values:

``` r

d_dropout <- sim_multilevel(
  m_dropout,
  n = list(school = 100, student = 30),
  values = list(
    GPA = \(k) 4 * rbeta(k, 2, 1.2),
    Program = \(k) rbinom(k, size = 1, prob = .5)
  )
)
d_dropout
#> # A tibble: 3,000 × 9
#>    school Absences Dropout   GPA Program n_student eta_Absences eta_Dropout
#>     <int>    <dbl>   <dbl> <dbl>   <dbl>     <int>        <dbl>       <dbl>
#>  1      1        2       0 3.06        1        30        0.582      -3.09 
#>  2      1        0       0 3.51        1        30        0.448      -4.35 
#>  3      1        1       0 1.26        1        30        1.12       -2.51 
#>  4      1        0       0 2.16        1        30        0.853      -3.54 
#>  5      1        5       0 1.45        1        30        1.07       -0.618
#>  6      1        0       0 3.46        1        30        0.463      -4.32 
#>  7      1        3       0 2.91        1        30        0.627      -2.50 
#>  8      1        1       0 3.06        1        30        0.582      -3.59 
#>  9      1        2       0 2.85        1        30        0.645      -2.96 
#> 10      1        3       0 0.456       1        30        1.36       -1.02 
#> # ℹ 2,990 more rows
#> # ℹ 1 more variable: u_Dropout_school <dbl>
```

The columns `eta_Absences` and `eta_Dropout` are what the equations add
up to: each student’s log mean and log odds. For example,
`plogis(d_dropout$eta_Dropout)` gives each student’s true probability of
dropping out.

The formula is used with
[`lme4::glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html) and the same
family:

``` r

fit_dropout <- lme4::glmer(
  get_formula(m_dropout, "Dropout"),
  data = d_dropout,
  family = binomial
)
```

[`apa_population()`](https://wjschne.github.io/simlevels/reference/apa_population.md)
works with these fits, too. The population values and *B* are both log
odds. The odds ratios (*OR*) are for the estimates:

``` r

apa_population(m_dropout, fit = fit_dropout)
```

| Variable            | Population | B     | SE   | OR   | z     | p      |
|---------------------|------------|-------|------|------|-------|--------|
| Fixed effects       |            |       |      |      |       |        |
| Constant            | −2.00      | −2.57 | 0.31 | 0.08 | −8.32 | \<.001 |
| Absences            |  0.50      |  0.60 | 0.05 | 1.82 | 12.85 | \<.001 |
| GPA                 | −0.60      | −0.60 | 0.08 | 0.55 | −7.08 | \<.001 |
| Program             | −1.00      | −0.82 | 0.23 | 0.44 | −3.56 | \<.001 |
| Random effects (SD) |            |       |      |      |       |        |
| School              |            |       |      |      |       |        |
| Constant            |  1.00      |  0.83 |      |      |       |        |

Table 5: Population Values and Estimates for a Binary Outcome

### Ordinal outcomes

Many surveys have ratings, such as *disagree*, *neutral*, *agree*, and
*strongly agree*. A variable is ordinal if the model has *thresholds*
for it, with `|`. Three thresholds make four categories, which have the
values 1, 2, 3, and 4:

``` r

m_rating <- ml_model('
level: student
  Belonging | -1.5*t1 + -0.5*t2 + 1*t3
  Belonging ~ 0.6*Support
level: school
  Belonging ~~ 0.5*Belonging
')
#> Variances not specified, so assumed:
#>   1 at the student level: Support
#>   0 at the school level: Support
get_equations(m_rating)
```

``` math
\begin{aligned}
&\textbf{Level 1: student} \\
\text{logit}(P(\text{Belonging}_{ij} \le c)) &= \tau_{\text{Belonging},c} - \eta_{\text{Belonging},ij} \\
\tau_{\text{Belonging}} &= (-1.5, -0.5, 1) \\
\eta_{\text{Belonging},ij} &= b_{\text{Belonging},j} + 0.6\text{Support}_{ij} \\
\text{Support}_{ij} &\sim N(0, 1) \\
&\textbf{Level 2: school} \\
b_{\text{Belonging},j} &= u_{\text{Belonging},j} \\
u_{\text{Belonging},j} &\sim N(0, 0.5)
\end{aligned}
```

The first threshold is the log odds of a 1, the second is the log odds
of a 1 or 2, and the third is the log odds of a 1, 2, or 3, for a
student whose predictors and random effects are 0. As probabilities, the
differences between them are the probabilities of the categories:

``` r

diff(c(0, plogis(c(-1.5, -0.5, 1)), 1))
#> [1] 0.1824255 0.1951151 0.3535179 0.2689414
```

The thresholds take the place of an intercept. A positive effect makes
higher values more likely: here, students with more support are more
likely to feel that they belong.

``` r

d_rating <- sim_multilevel(m_rating, n = list(school = 100, student = 20), errors = FALSE)
table(d_rating$Belonging)
#> 
#>   1   2   3   4 
#> 425 379 584 612
```

The formula is for
[`ordinal::clmm()`](https://rdrr.io/pkg/ordinal/man/clmm.html), which
needs the outcome to be a factor:

``` r

f_rating <- get_formula(m_rating, "Belonging")
f_rating
#> factor(Belonging) ~ Support + (1 | school)
fit_rating <- ordinal::clmm(f_rating, data = d_rating)
p_rating <- get_parameters(m_rating, "Belonging")
data.frame(
  population = p_rating$value[p_rating$type %in% c("threshold", "fixed")],
  estimate = round(coef(fit_rating), 2)
)
#>         population estimate
#> 1|2           -1.5    -1.54
#> 2|3           -0.5    -0.49
#> 3|4            1.0     0.95
#> Support        0.6     0.53
```

The link is the logit unless you choose another. In lavaan, thresholds
mean the probit link: a normal variable is cut into categories. For that
model, use `family = list(Belonging = binomial("probit"))` in
[`ml_model()`](https://wjschne.github.io/simlevels/reference/ml_model.md),
and `link = "probit"` in `clmm()`.

## Standardized models

So far, we have chosen every variance ourselves. With
`standardized = TRUE`, every variable has a mean of 0 and a total
variance of 1, and the residual variances that make this true are found
for you:

``` r

m_std <- ml_model('
level: student
  Reading ~ .4*Vocab
level: class
  Reading ~ .2*Consc
  Reading ~~ .1*Reading
  Vocab   ~~ .2*Vocab
', standardized = TRUE)
#> Residual variances that give every variable a total variance of 1:
#>   at the student level: Reading = 0.7, Vocab = 0.8
#>   at the class level: Consc = 1
```

You choose the effects and the variances at higher levels:

- `Vocab ~~ .2*Vocab` at the class level means that 20% of the variance
  of vocabulary is between classes. The other 80% is within classes.
- Reading has variance from `Vocab` (.4² = .16), from `Consc` (.2² =
  .04), and from the random intercepts of classes (.1). Its residual
  variance is what is left: 1 - .16 - .04 - .1 = .7.

If the effects and variances that you choose already add up to more than
1, an error says so.

The effects are in units of *total* standard deviations. Here, if a
student’s vocabulary is 1 standard deviation higher, we expect the
student’s reading to be .4 standard deviations higher, where both
standard deviations are those of all students, not of students within a
class. Software that standardizes each level separately, such as Mplus,
gives different values.

### Random slopes

Random slopes keep the means and variances that you give them. Here, the
effect of vocabulary is .3 on average, with a standard deviation of .1
(a variance of .01) among classes with equally conscientious teachers.
It is smaller in classes with more conscientious teachers, who also have
students with larger vocabularies:

``` r

m_slopes <- ml_model('
level: student
  Reading ~ rv("s_vocab")*Vocab
level: class
  Reading ~ .2*Consc
  s_vocab ~ .3*1 + -.1*Consc
  s_vocab ~~ .01*s_vocab
  Vocab   ~ .4*Consc
  Vocab   ~~ .1*Vocab
  Reading ~~ .1*Reading
', standardized = TRUE)
#> Residual variances that give every variable a total variance of 1:
#>   at the student level: Reading = 0.7, Vocab = 0.74
#>   at the class level: Consc = 1
#> Intercepts that give them a mean of 0:
#>   at the class level: Reading = 0.04
```

This time, reading has an intercept. Large vocabularies are most common
in the classes where they matter least, which would make the mean of
reading -0.04 instead of 0. The intercept makes up for that. If `Consc`
did not affect both the slope and `Vocab`, the intercept would be 0.

### Growth and treatment effects

Supplied values, such as times and treatment groups, keep their own
units. The other variables have a mean of 0 and a total variance of 1
*when all supplied values are 0*. Here, that is at time 0 in the control
group:

``` r

m_growth_std <- ml_model('
level: occasion
  Score ~ rv("s_time")*time
level: person
  Score  ~ .5*treatment
  s_time ~ .3*1
  Score  ~~ .5*Score
  s_time ~~ .04*s_time
', standardized = TRUE, supplied = c("time", "treatment"))
#> Residual variances that give normal variables a total variance of 1 when time and treatment are 0:
#>   at the occasion level: Score = 0.5
```

The effect of the treatment is half of the standard deviation of people
who are measured at the same time in the same group, at time 0. That is
like Cohen’s *d*. On average, scores grow by .3 of these standard
deviations per occasion.

The variance is 1 only at time 0. Because people grow at different
rates, it is 1 + .04 × 4² = 1.64 at time 4. To have a variance of 1 at
the last occasion instead, make that occasion time 0, with times such as
`-4:0`.

### What is not standardized

Binary, ordinal, and count variables are not standardized. Their
equations are about their own scale, such as the log odds. For now, they
cannot predict standardized variables, and neither can cluster sizes.

## Many data sets

For a simulation study, use `reps`. All the data sets are in one tibble,
and the `rep` column tells them apart. IDs start over in each data set,
so fit the model to one `rep` at a time.

How well are the effects in the first model estimated with only 30
classes of 10 students? One hundred data sets are enough to show how to
find out. A real study would need more.

``` r

many <- sim_multilevel(
  m,
  n = list(class = 30, student = 10),
  reps = 100,
  errors = FALSE
)
#> Warning: With this design, mixed models are likely to have singular fits:
#>   Reading: about 25% of data sets
#> The random effects vary too little to estimate well from these clusters. Use more clusters, larger clusters, or larger variances of random effects.
estimates <- sapply(split(many, many$rep), function(x) {
  fit <- suppressMessages(lme4::lmer(f, data = x))
  lme4::fixef(fit)
})
data.frame(
  population = p$value[p$type == "fixed"],
  mean = round(rowMeans(estimates), 2),
  sd = round(apply(estimates, 1, sd), 2)
)
#>             population   mean   sd
#> (Intercept)        500 500.05 5.40
#> Vocab               30  30.30 3.54
#> Consc               20  20.23 5.66
#> Vocab:Consc         -4  -4.49 3.95
```

The *SD* of the estimates shows how much they vary from sample to
sample.

With data sets this small, lme4 sometimes warns that a model did not
converge. In a real study, count these warnings and report them, because
they are part of how well a design works.

The warning from
[`sim_multilevel()`](https://wjschne.github.io/simlevels/reference/sim_multilevel.md)
is about another problem. A fit is *singular* if an estimated variance
is 0, or if the random effects are estimated to be perfectly correlated.
This happens when the random effects vary too little to estimate well
from the clusters in the design.
[`sim_multilevel()`](https://wjschne.github.io/simlevels/reference/sim_multilevel.md)
warns you if at least 25% of data sets are likely to have a singular
fit. The data are still what the model says they should be, and with
more or larger classes, singular fits are less likely.

To add measurement error by simulating the items of a test, see
[`vignette("item-scores")`](https://wjschne.github.io/simlevels/articles/item-scores.md).

For large studies, `errors = FALSE` saves memory. If the data sets still
do not fit in memory, simulate them in batches.

## Student-level predictors at the class level

A student-level variable can also be a predictor at the class level.
There, it is the *true mean* of the class: the mean that the class would
have if it had infinitely many students.

``` r

m_context <- ml_model('
level: student
  Reading ~ 2*Vocab
  Reading ~~ 1*Reading
  Vocab   ~~ 1*Vocab
level: class
  Reading ~ 3*Vocab
  Reading ~~ 1*Reading
  Vocab   ~~ 1*Vocab
')
get_formula(m_context, "Reading")
#> The formula uses observed cluster means, ave(), in place of the true cluster means in the model.
#> Reading ~ Vocab + ave(Vocab, class) + (1 | class)
```

What the 3 means depends on the `center` argument:

- **Raw scores** (`center = FALSE`, the default). The 3 is a
  *contextual* effect. If two students have the same vocabulary, but the
  mean of one’s class is 1 point higher, that student’s expected reading
  score is 3 points higher.
- **Centered scores** (`center = TRUE`). Vocabulary at the student level
  is the difference from the class’s true mean, and the 3 is the
  *between-class* effect. If the mean of one class is 1 point higher
  than another’s, its expected mean reading score is 3 points higher.

With raw scores, the between-class effect is the sum of the two effects:
2 + 3 = 5.

A real study has only the *observed* class means, so that is what the
formula uses. In small classes, observed means are imprecise, and the
estimate of the contextual effect is biased. Simulating data is a good
way to see how large the bias is for a given design.

------------------------------------------------------------------------

*Drafted with AI assistance (Claude Opus 5.6, Anthropic). Reviewed and
edited by W. Joel Schneider, CEHD, Temple University.*
