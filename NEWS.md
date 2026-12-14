# ngboostr 0.1.0

First release.

* `ngboost()` fits natural gradient boosting with a formula or with predictors
  and a response, for the normal, lognormal, Poisson and Bernoulli
  distributions. It supports validation data, early stopping, and sampling of
  rows and columns.
* `predict()` returns means, parameters, quantiles, intervals, full
  distributions, probabilities and classes.
* `ngboostr_importance()` gives the importance of each variable for each
  parameter. `print()`, `summary()` and `plot()` describe a fit.
* `parsnip::boost_tree()` has a new engine, `"ngboostr"`, for regression and
  two-class classification. It is registered when the package is loaded.
* Two vignettes: "Getting started with ngboostr" and "ngboostr with tidymodels".
