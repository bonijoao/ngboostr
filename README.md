# ngboostr: Natural Gradient Boosting for Probabilistic Prediction

<!-- badges: start -->
[![R-CMD-check](https://github.com/bonijoao/ngboostr/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/bonijoao/ngboostr/actions/workflows/R-CMD-check.yaml)
[![License: MIT](https://img.shields.io/badge/license-MIT-blue.svg)](https://cran.r-project.org/web/licenses/MIT)
<!-- badges: end -->

Most regression models return one number per row. ngboostr returns a probability
distribution per row, so every prediction carries its own uncertainty. It
implements Natural Gradient Boosting (NGBoost, Duan et al., 2020) in R, with
trees grown by 'rpart' and no dependency on 'Python'.

Documentation: <https://bonijoao.github.io/ngboostr/>

## Installation

The package is not on CRAN yet. Install it from GitHub:

``` r
# install.packages("remotes")
remotes::install_github("bonijoao/ngboostr")
```

## Example

Fit the price of houses around Boston, with some rows kept aside to decide when
to stop:

``` r
library(ngboostr)

set.seed(1)
valid <- sample(nrow(MASS::Boston), 100)
fit <- ngboost(medv ~ lstat + rm + dis, data = MASS::Boston[-valid, ],
               learning_rate = 0.05,
               validation_data = MASS::Boston[valid, ],
               early_stopping_rounds = 20)

new <- data.frame(lstat = c(5, 12, 30), rm = c(7, 6, 5.5), dis = c(4, 4, 2))
predict(fit, new)                                  # means
predict(fit, new, type = "params")                 # mean and sd of each row
predict(fit, new, type = "interval", level = 0.9)  # predictive intervals
```

The response can be numeric (`dist = "normal"`), positive (`"lognormal"`), a
count (`"poisson"`) or have two classes (`"bernoulli"`).

Too many iterations make the intervals too narrow. Keep validation rows, as
above, and check the coverage before you rely on an interval.

## With 'tidymodels'

Loading ngboostr registers `"ngboostr"` as an engine of
`parsnip::boost_tree()`, for regression and two-class classification:

``` r
library(parsnip)

boost_tree(trees = 20, learn_rate = 0.05) |>
  set_engine("ngboostr", dist = "lognormal") |>
  set_mode("regression") |>
  fit(mpg ~ wt + hp, data = mtcars)
```

## Learn more

* [Getting started with ngboostr](https://bonijoao.github.io/ngboostr/articles/ngboostr.html)
* [ngboostr with tidymodels](https://bonijoao.github.io/ngboostr/articles/tidymodels.html)

## Reference

Duan, T., Anand, A., Ding, D. Y., Thai, K. K., Basu, S., Ng, A. and Schuler, A.
(2020). NGBoost: Natural Gradient Boosting for Probabilistic Prediction.
<https://doi.org/10.48550/arXiv.1910.03225>
