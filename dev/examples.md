# simlevels worked examples

Written as if the package existed, to find awkward syntax before it is built. Each model below can be read by lavaan 0.7-4, except for the `cor()` extension. `ml_model()` and `sim_multilevel()` are built, as are `get_formula()`, `get_parameters()`, and `get_equations()`. So is `apa_population()`; ggdiagram methods are not.

## 1. The blog post's model

Two levels, a random slope, and a cross-level interaction.

```r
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

d <- sim_multilevel(m, n = list(class = 200, student = \(k) rpois(k, 28)))
lme4::lmer(get_formula(m, "Reading"), data = d)
#> Reading ~ Vocab + Consc + Vocab:Consc + (1 + Vocab | class)
```

## 2. Predictors with their own equations

School resources affect teachers, who affect vocabulary, which affects reading. Class size is a predictor too.

```r
m <- ml_model('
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
```

## 3. Three levels and a quadratic

Practice helps less and less (`Practice:Practice`), and its effect differs by class and by school.

```r
m <- ml_model('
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

d <- sim_multilevel(m, n = list(
  school  = 40,
  class   = \(k) rpois(k, 6),
  student = \(k) sample(15:30, k, replace = TRUE)
))
```

## 4. A simulation study

The model is checked once, then simulated 1,000 times.

```r
d <- sim_multilevel(m, n = list(school = 40, class = 6, student = 20),
                    reps = 1000, errors = FALSE)

d |>
  tidyr::nest(.by = rep) |>
  dplyr::mutate(fit = purrr::map(data, \(x) lme4::lmer(get_formula(m, "Skill"), x)))
```

## 5. For a class or a paper

```r
get_equations(m)              # LaTeX, one equation per level
apa_population(m)             # APA table of population values
apa_population(m, fit = fit)  # beside the estimates of a fitted model
ggdiagram::ggdiagram() +
  ggdiagram::ob_path_diagram(m)   # needs two-level support in ggdiagram
```

## What the examples show

- **`rv("s_vocab")*Vocab` is wordy** for students, compared with the prototype's `s_vocab*Vocab`. The gain is that the same text is valid in lavaan. Decided 2026-12-30: use `rv()`.
- **`n` reads well at any number of levels**, and the top level is always a count.
- **Variances take the most lines.** *SD*s are easier to think in than variances. An `sd()` modifier like `cor()` might be worth adding.

---

*Drafted with AI assistance (Claude Opus 5.6, Anthropic). Reviewed and edited by W. Joel Schneider, CEHD, Temple University.*
