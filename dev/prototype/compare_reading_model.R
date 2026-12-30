# The blog post's reading model in simglm and mlmpower
# install.packages(c("mlmpower", "simglm", "lme4"))
library(mlmpower)
library(simglm)

# Population values (slope SD raised from 0.4 to 10 so the slope variance is estimable)
b_00 <- 500; b_01 <- 20; b_10 <- 30; b_11 <- -4
tau_00 <- 25^2; tau_11 <- 10^2; r_10 <- -.4; sigma2 <- 50^2
k <- 200

# simglm: raw parameters, unequal class sizes ---------------------------------
set.seed(9)
args <- list(
  formula = Reading ~ 1 + C + V + C:V + (1 + V | id),
  fixed = list(C = list(var_type = "continuous", mean = 0, sd = 1, var_level = 2),
               V = list(var_type = "continuous", mean = 0, sd = 1)),
  randomeffect = list(int_id = list(variance = tau_00, var_level = 2),
                      V_id   = list(variance = tau_11, var_level = 2)),
  correlate = list(random = data.frame(x = "int_id", y = "V_id", corr = r_10)),
  error = list(variance = sigma2),
  reg_weights = c(b_00, b_01, b_10, b_11),
  sample_size = list(level1 = pmax(rpois(k, 28), 1), level2 = k))

d_simglm <- simulate_fixed(data = NULL, args) |>
  simulate_randomeffect(args) |>
  correlate_variables(args) |>
  simulate_error(args) |>
  generate_response(args)

# mlmpower: variance shares, equal class sizes ---------------------------------
# Weights cannot be negative, so simulate with all-positive effects and the
# opposite random-effect correlation, then reverse the outcome and predictors.
total <- b_10^2 + b_11^2 + tau_11 + b_01^2 + tau_00 + sigma2
model <- outcome("Reading", mean = b_00, sd = sqrt(total)) +
  within_predictor("V", icc = 0) +
  between_predictor("C") +
  product("V", "C") +
  random_slope("V") +
  effect_size(icc = (b_01^2 + tau_00) / total,
              within = b_10^2 / total,
              product = b_11^2 / total,
              random_slope = tau_11 / total,
              between = b_01^2 / total) +
  correlations(randeff = fixed(-r_10))
d_mlmpower <- as.data.frame(generate(model, n_within = 28, n_between = k)) |>
  transform(Reading = 2 * b_00 - Reading, V = -V, C = -C)
names(d_mlmpower)[1] <- "id"

# Fit both ---------------------------------------------------------------------
print(summary(lme4::lmer(Reading ~ C * V + (1 + V | id), data = d_simglm)), correlation = FALSE)
print(summary(lme4::lmer(Reading ~ C * V + (1 + V | id), data = d_mlmpower)), correlation = FALSE)
