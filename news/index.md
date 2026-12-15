# Changelog

## ngboostr 0.1.0

First release.

- [`ngboost()`](https://bonijoao.github.io/ngboostr/reference/ngboost.md)
  fits natural gradient boosting with a formula or with predictors and a
  response, for the normal, lognormal, Poisson and Bernoulli
  distributions. It supports validation data, early stopping, and
  sampling of rows and columns.
- [`predict()`](https://rdrr.io/r/stats/predict.html) returns means,
  parameters, quantiles, intervals, full distributions, probabilities
  and classes.
- [`ngboostr_importance()`](https://bonijoao.github.io/ngboostr/reference/ngboostr_importance.md)
  gives the importance of each variable for each parameter.
  [`print()`](https://rdrr.io/r/base/print.html),
  [`summary()`](https://rdrr.io/r/base/summary.html) and
  [`plot()`](https://rdrr.io/r/graphics/plot.default.html) describe a
  fit.
- [`parsnip::boost_tree()`](https://parsnip.tidymodels.org/reference/boost_tree.html)
  has a new engine, `"ngboostr"`, for regression and two-class
  classification. It is registered when the package is loaded.
- Two vignettes: “Getting started with ngboostr” and “ngboostr with
  tidymodels”.
