# imv4sem 1.1.0

## New prediction rule

* `imvsem()`, `predict_sem()`, `predict_insample()` and `fold()` use a new
  prediction rule: each response is predicted from the person's responses to
  all other items, integrating over the posterior distribution of the factor
  scores. The item being predicted is no longer used to estimate the factor
  scores, and factor-score uncertainty is taken into account.
* New argument `integration` (`"auto"`, `"sparse_grid"`, `"genz_bretz"`) in
  `imvsem()`, `predict_sem()`, `predict_insample()` and `fold()`. The default
  `"auto"` uses two-centre sparse-grid quadrature, and Genz-Bretz integration
  of the multivariate normal (package `mvtnorm`, now imported) if a
  standardized loading of .9 or higher is estimated, because the sparse grid
  can be inaccurate for nearly deterministic items, or if the sparse grid
  would need more than 20 integration dimensions. Genz-Bretz integration is
  generally more accurate for such items but can take much longer; the argument
  `cores` (below) reduces the time by computing in parallel. A message (class
  `"imv4sem_genz_bretz"`) reports the switch. The method used is stored in the
  attribute `"integration"` of the results of `predict_sem()`,
  `predict_insample()` and `imvsem()`, and printed by `summary_imvsem()`.
* New argument `cores` (default 2) in `imvsem()`, `predict_sem()`,
  `predict_insample()` and `fold()`: the predictions are computed in parallel
  (package `parallel`, socket workers on all platforms), split over persons
  for the sparse grid and over distinct orthant probabilities for
  Genz-Bretz. The results are identical for any number of cores. Computations
  estimated below about 5 seconds stay on one core. Use `cores = 1` if
  `imvsem()` is itself run in parallel.
* The prediction rule of version 1.0.0 has been removed. Results of that
  version can be reproduced with imv4sem 1.0.0.

## Other changes

* With `nfold > 1`, the prevalence baseline (`model2 = NULL`) is now estimated
  in the training folds.
* Missing responses are allowed: test persons are predicted from the
  responses they gave.
* If a model cannot be fitted in a fold, that fold is `NA` and a warning is
  given. `imvsem()` stops only if no fold can be fitted.
* `nfold` and `seed` are checked.
* If `model1` and `model2` have different observed variables, `imvsem()` and
  `fold()` give a warning of class `"imv4sem_indicator_sets"`: each model
  predicts the items in `vary` from all of its observed variables, so the IMV
  then also reflects the information in the variables used by only one model.
* IMV values differ from those of version 1.0.0, because the prediction rule
  changed (for example, the 6-factor model of the BPI example over the
  prevalence baseline).
* All columns of `data` are passed to the models; models with observed
  covariates and multiple-group models give an error. Matrices and tibbles are
  accepted as `data`.
* `seed` sets the fold assignment without changing the random number stream of
  the session.
* `summary_imvsem()` reports the number of folds used when some folds are `NA`;
  `print()` of the summary returns it invisibly; `plot4imv()` accepts a named
  vector.
* Requires R >= 3.6.0; new dependencies `mvtnorm` and `pbivnorm`.
* The vignette uses `summary_imvsem()` and `plot4imv()`.
* The help page of `imvsem()` now gives the correct name of the IMV,
  InterModel Vigorish.
