# simlevels 0.0.0.9000

- `ml_model()` reads a multilevel path model in lavaan syntax and checks it.
- `sim_multilevel()` simulates data from a model with any number of nested levels. Cluster sizes can be a number, a vector, or a function.
- `get_formula()` writes the lme4 formula of an outcome.
- `get_parameters()` gets the population values of a model, or of the mixed model of one outcome, with the names that lme4 uses.
- `get_equations()` writes the equations in LaTeX, level by level or combined.
- `vignette("simlevels")` shows how to get started.
