# Get the equations of a model in LaTeX

Writes a multilevel path model as LaTeX equations, either level by level
or with one combined equation for each variable.

## Usage

``` r
get_equations(m, combined = FALSE)
```

## Arguments

- m:

  model syntax or an
  [`ml_model()`](https://wjschne.github.io/simlevels/reference/ml_model.md)

- combined:

  substitute the equations of random intercepts and slopes, so that each
  variable has one equation? Default is `FALSE`.

## Value

A string of class `ml_equations`

## Details

Units of the lowest level have the subscript *i*, and those of higher
levels *j*, *k*, and so on. Random intercepts are *b*, random effects
are *u*, and residuals are *e*, each with the name of its variable as a
superscript. The true cluster mean of a variable is \\\mu\\. A variable
with no predictors or random effects has only its distribution. For a
binary variable, \\\pi\\ is the probability of 1, and for a count,
\\\lambda\\ is its mean.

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
#> \text{Reading}_{ij} &= b_{j}^{\text{Reading}} + \text{s\_vocab}_{j} \, \text{Vocab}_{ij} + e_{ij}^{\text{Reading}} \\
#> e_{ij}^{\text{Reading}} &\sim N(0, 2500) \\
#> \text{Vocab}_{ij} &\sim N(0, 1) \\
#> &\textbf{Level 2: class} \\
#> b_{j}^{\text{Reading}} &= 500 + 20\text{Consc}_{j} + u_{j}^{\text{Reading}} \\
#> \text{s\_vocab}_{j} &= 30 - 4\text{Consc}_{j} + u_{j}^{\text{s\_vocab}} \\
#> \begin{bmatrix} u_{j}^{\text{Reading}} \\ u_{j}^{\text{s\_vocab}} \end{bmatrix} &\sim N\left(\begin{bmatrix} 0 \\ 0 \end{bmatrix}, \begin{bmatrix} 625 & -100 \\ -100 & 100 \end{bmatrix}\right) \\
#> \text{Consc}_{j} &\sim N(0, 1)
#> \end{aligned}
get_equations(m, combined = TRUE)
#> \begin{aligned}
#> \text{Reading}_{ij} &= 500 + 30\text{Vocab}_{ij} + 20\text{Consc}_{j} - 4\text{Vocab}_{ij} \, \text{Consc}_{j} \\
#> &\quad {} + u_{j}^{\text{Reading}} + u_{j}^{\text{s\_vocab}} \, \text{Vocab}_{ij} + e_{ij}^{\text{Reading}} \\
#> \begin{bmatrix} u_{j}^{\text{Reading}} \\ u_{j}^{\text{s\_vocab}} \end{bmatrix} &\sim N\left(\begin{bmatrix} 0 \\ 0 \end{bmatrix}, \begin{bmatrix} 625 & -100 \\ -100 & 100 \end{bmatrix}\right) \\
#> \text{Consc}_{j} &\sim N(0, 1) \\
#> e_{ij}^{\text{Reading}} &\sim N(0, 2500) \\
#> \text{Vocab}_{ij} &\sim N(0, 1)
#> \end{aligned}
```
