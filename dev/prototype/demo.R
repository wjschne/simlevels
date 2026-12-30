# Demo: the blog post's reading model, extended so predictors have their own equations
source("sim_multilevel.R")
library(lme4)

model <- "
level: 1
  Reading ~ 5*SES + s_vocab*Vocab
  Reading ~~ 2500*Reading
  Vocab   ~ s_ses*SES
  Vocab   ~~ 0.7*Vocab
  SES     ~~ 1*SES
level: 2
  Reading   ~ 500*1 + 20*Consc
  Reading   ~~ 625*Reading + cor(-.4)*s_vocab
  s_vocab   ~ 30*1 + -4*Consc          # cross-level interaction
  s_vocab   ~~ 100*s_vocab
  Vocab     ~ 0.3*Consc
  Vocab     ~~ 0.2*Vocab
  s_ses     ~ 0.4*1
  s_ses     ~~ 0.04*s_ses
  Consc     ~ 0.5*Resources
  Consc     ~~ 0.75*Consc
  Resources ~~ 1*Resources
  SES       ~~ 0*SES
"

set.seed(9)

# Four ways to set class sizes
real_sizes <- c(18, 22, 24, 25, 25, 26, 28, 31)
d_same    <- sim_multilevel(model, clusters = 200, cluster_size = 28)
d_vector  <- sim_multilevel(model, clusters = 200, cluster_size = rep(c(20, 35), 100))
d_mimic   <- sim_multilevel(model, clusters = 200, cluster_size = \(k) sample(real_sizes, k, replace = TRUE))
d_poisson <- sim_multilevel(model, clusters = 200, cluster_size = \(k) rpois(k, 28))

print(head(d_poisson))
print(summary(d_poisson$size[!duplicated(d_poisson$cluster)]))

fit <- lmer(Reading ~ SES + Consc * Vocab + (1 + Vocab | cluster), data = d_poisson)
print(summary(fit), correlation = FALSE)
