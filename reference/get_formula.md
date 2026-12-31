# Get the lme4 formula of an outcome

Writes the mixed model of one outcome of a multilevel path model as a
formula for [`lme4::lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html). A
path model has several outcomes, each with its own formula.

## Usage

``` r
get_formula(m, outcome)
```

## Arguments

- m:

  model syntax or an
  [`ml_model()`](https://wjschne.github.io/simlevels/reference/ml_model.md)

- outcome:

  name of the outcome variable

## Value

A formula

## Details

The equations of random slopes are substituted into the equation of the
outcome, so an effect on a slope becomes a cross-level interaction. The
formula also has the lower-order terms of interactions and powers (e.g.,
`X` and `Z` for `X:Z`), even if their effects are 0 in the model.

**Cluster means.** If the model has an effect of the true cluster mean
of a lower-level variable, the formula uses the mean of the units in the
data instead, as in `ave(X, class)`, with a message. With small
clusters, the estimates of such effects are biased, because the observed
mean is not the true mean. The formula assumes that data were simulated
with `center = FALSE`.

**Binary and count outcomes** use the same formula in
[`lme4::glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html), with the
family that the model has, such as `family = binomial`.

**Ordinal outcomes** use the formula in
[`ordinal::clmm()`](https://rdrr.io/pkg/ordinal/man/clmm.html), which
needs a factor, so the formula has
[`factor()`](https://rdrr.io/r/base/factor.html) around the outcome. If
the model does not have the logit link, use the `link` argument. If the
formula has no random effects, use
[`ordinal::clm()`](https://rdrr.io/pkg/ordinal/man/clm.html).

**Outcomes above the lowest level** need data with one row for each unit
of their level, such as `d[!duplicated(d$class), ]` for a class-level
outcome. If the formula has no random effects, use
[`lm()`](https://rdrr.io/r/stats/lm.html).

## See also

[`get_parameters()`](https://wjschne.github.io/simlevels/reference/get_parameters.md)
for the population values of its terms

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
get_formula(m, "Reading")
#> Reading ~ Vocab + Consc + Vocab:Consc + (1 + Vocab | class)
```
