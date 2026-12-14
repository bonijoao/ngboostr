# ngboostr: Natural Gradient Boosting for Probabilistic Prediction

A native R implementation of Natural Gradient Boosting (NGBoost, Duan et
al., 2020) for probabilistic prediction, with no ‘Python’ dependency.

Documentation: <https://bonijoao.github.io/ngboostr/>

## Status

Under development. The API is not stable and the package is not yet on
CRAN.

## Installation

``` r

# install.packages("remotes")
remotes::install_github("bonijoao/ngboostr")
```

## With ‘tidymodels’

Loading ngboostr registers `"ngboostr"` as an engine of
[`parsnip::boost_tree()`](https://parsnip.tidymodels.org/reference/boost_tree.html),
for regression and two-class classification. The distribution is an
engine argument.

``` r

library(parsnip)
library(ngboostr)

fit <- boost_tree(trees = 20, learn_rate = 0.05) |>
  set_engine("ngboostr", dist = "lognormal") |>
  set_mode("regression") |>
  fit(mpg ~ wt + hp, data = mtcars)

predict(fit, mtcars[1:3, ])
```

[`predict()`](https://rdrr.io/r/stats/predict.html) gives the mean here,
and classes or probabilities in classification. For the predictive
distribution, take the model out of the fit:

``` r

extract_fit_engine(fit) |>
  predict(mtcars[1:3, ], type = "interval", level = 0.9)
```

`type = "quantile"` and `type = "dist"` work the same way. Of the main
arguments, `trees`, `learn_rate`, `tree_depth` and `sample_size` are
used.

Too many trees make the intervals too narrow, above all with few rows.
Tune `trees`, or pass `validation_data` and `early_stopping_rounds` to
[`set_engine()`](https://parsnip.tidymodels.org/reference/set_engine.html).
