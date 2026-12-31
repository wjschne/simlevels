# Get the equations of a model in LaTeX

Writes a multilevel path model as LaTeX equations, either level by level
or with one combined equation for each variable.

## Usage

``` r
get_equations(m, combined = FALSE, numbered = FALSE)
```

## Arguments

- m:

  model syntax or an
  [`ml_model()`](https://wjschne.github.io/simlevels/reference/ml_model.md)

- combined:

  substitute the equations of random intercepts and slopes, so that each
  variable has one equation? Default is `FALSE`.

- numbered:

  number the coefficients of the outcome instead of naming them? Default
  is `FALSE`. The model must have only one outcome (see Details).

## Value

A string of class `ml_equations`

## Details

Units of the lowest level have the subscript *i*, and those of higher
levels *j*, *k*, and so on. Random intercepts are *b*, random effects
are *u*, and residuals are *e*, each with the name of its variable in
the subscript, before the letters of the units. The true cluster mean of
a variable is \\\mu\\. A variable with no predictors or random effects
has only its distribution. For a binary variable, \\\pi\\ is the
probability of 1, and for a count, \\\lambda\\ is its mean. An ordinal
variable has thresholds, \\\tau\\, and its equation gives \\\eta\\,
which is subtracted from them.

**Numbered coefficients.** With `numbered = TRUE`, the random intercepts
and slopes of the outcome are \\\beta\_{0j}\\, \\\beta\_{1j}\\, and so
on, as in many textbooks, and their random effects are \\u\_{0j}\\,
\\u\_{1j}\\, and so on. Slopes are numbered in the order of the
outcome's equation. Fixed effects are shown as their values, so they
have no numbers. With three levels, there are two numbers:
\\\beta\_{10k}\\ is the intercept of the equation of \\\beta\_{1jk}\\,
and \\\beta\_{11k}\\ is its first random slope.

This is possible only if one variable has predictors, because the
numbers do not say which outcome they belong to. If no variable has
predictors, one variable must have a random intercept. Predictors with
random intercepts of their own keep their names in the subscript.

In a Quarto or R Markdown document, the equations are shown as math when
the value is printed. To use them elsewhere,
[`as.character()`](https://rdrr.io/r/base/character.html) gives the
LaTeX as plain text, without `$$`.

## Examples

``` r
m <- ml_model('
  level: student
    Reading ~ rv("s_vocab")*Vocab
    Reading ~~ 2500*Reading
    Vocab ~~ 1*Vocab
  level: class
    Reading ~ 500*1 + 20*Consc
    s_vocab ~ 30*1 + -4*Consc
    Consc ~~ 1*Consc
    Vocab ~~ 0*Vocab
    Reading ~~ 625*Reading + cor(-.4)*s_vocab
    s_vocab ~~ 100*s_vocab
')
get_equations(m)
#> \begin{aligned}
#> &\textbf{Level 1: student} \\
#> \text{Reading}_{ij} &= b_{\text{Reading},j} + \text{s\_vocab}_{j} \, \text{Vocab}_{ij} + e_{\text{Reading},ij} \\
#> e_{\text{Reading},ij} &\sim N(0, 2500) \\
#> \text{Vocab}_{ij} &\sim N(0, 1) \\
#> &\textbf{Level 2: class} \\
#> b_{\text{Reading},j} &= 500 + 20\text{Consc}_{j} + u_{\text{Reading},j} \\
#> \text{s\_vocab}_{j} &= 30 - 4\text{Consc}_{j} + u_{\text{s\_vocab},j} \\
#> \begin{bmatrix} u_{\text{Reading},j} \\ u_{\text{s\_vocab},j} \end{bmatrix} &\sim N\left(\begin{bmatrix} 0 \\ 0 \end{bmatrix}, \begin{bmatrix} 625 & -100 \\ -100 & 100 \end{bmatrix}\right) \\
#> \text{Consc}_{j} &\sim N(0, 1)
#> \end{aligned}
get_equations(m, combined = TRUE)
#> \begin{aligned}
#> \text{Reading}_{ij} &= 500 + 30\text{Vocab}_{ij} + 20\text{Consc}_{j} - 4\text{Vocab}_{ij} \, \text{Consc}_{j} \\
#> &\quad {} + u_{\text{Reading},j} + u_{\text{s\_vocab},j} \, \text{Vocab}_{ij} + e_{\text{Reading},ij} \\
#> \begin{bmatrix} u_{\text{Reading},j} \\ u_{\text{s\_vocab},j} \end{bmatrix} &\sim N\left(\begin{bmatrix} 0 \\ 0 \end{bmatrix}, \begin{bmatrix} 625 & -100 \\ -100 & 100 \end{bmatrix}\right) \\
#> \text{Consc}_{j} &\sim N(0, 1) \\
#> e_{\text{Reading},ij} &\sim N(0, 2500) \\
#> \text{Vocab}_{ij} &\sim N(0, 1)
#> \end{aligned}
get_equations(m, numbered = TRUE)
#> \begin{aligned}
#> &\textbf{Level 1: student} \\
#> \text{Reading}_{ij} &= \beta_{0j} + \beta_{1j} \, \text{Vocab}_{ij} + e_{ij} \\
#> e_{ij} &\sim N(0, 2500) \\
#> \text{Vocab}_{ij} &\sim N(0, 1) \\
#> &\textbf{Level 2: class} \\
#> \beta_{0j} &= 500 + 20\text{Consc}_{j} + u_{0j} \\
#> \beta_{1j} &= 30 - 4\text{Consc}_{j} + u_{1j} \\
#> \begin{bmatrix} u_{0j} \\ u_{1j} \end{bmatrix} &\sim N\left(\begin{bmatrix} 0 \\ 0 \end{bmatrix}, \begin{bmatrix} 625 & -100 \\ -100 & 100 \end{bmatrix}\right) \\
#> \text{Consc}_{j} &\sim N(0, 1)
#> \end{aligned}
```
