# Fit a model from predictors and a response, for 'parsnip'

This is the function that the `"ngboostr"` engine of
[`parsnip::boost_tree()`](https://parsnip.tidymodels.org/reference/boost_tree.html)
calls. It passes its arguments to the default method of
[`ngboost()`](https://bonijoao.github.io/ngboostr/reference/ngboost.md).
Use
[`ngboost()`](https://bonijoao.github.io/ngboostr/reference/ngboost.md)
directly outside 'tidymodels'.

## Usage

``` r
ngboost_fit_xy(x, y, ...)
```

## Arguments

- x:

  A data frame or matrix of predictors.

- y:

  The response, with one value per row of `x`.

- ...:

  Other arguments of
  [`ngboost()`](https://bonijoao.github.io/ngboostr/reference/ngboost.md).

## Value

An object of class `ngboostr`; see
[`ngboost()`](https://bonijoao.github.io/ngboostr/reference/ngboost.md).

## Details

Loading 'ngboostr' registers the engine for the modes `"regression"` and
`"classification"`. The main arguments of
[`parsnip::boost_tree()`](https://parsnip.tidymodels.org/reference/boost_tree.html)
are translated as follows; arguments left out keep the defaults of
[`ngboost()`](https://bonijoao.github.io/ngboostr/reference/ngboost.md).

|  |  |
|----|----|
| [`boost_tree()`](https://parsnip.tidymodels.org/reference/boost_tree.html) | [`ngboost()`](https://bonijoao.github.io/ngboostr/reference/ngboost.md) |
| `trees` | `n_estimators` |
| `learn_rate` | `learning_rate` |
| `tree_depth` | `max_depth` |
| `sample_size` | `minibatch_frac` (a proportion, not a number of rows) |

The other main arguments (`mtry`, `min_n`, `loss_reduction` and
`stop_iter`) have no counterpart and 'parsnip' drops them without a
message. To sample predictors, set `col_sample`.

With a formula, 'parsnip' builds the predictors itself before calling
this function, and it keeps every variable of the formula, so
`y ~ . - z` still passes `z`. Drop the column from the data, or use a
recipe, instead.

Other arguments of
[`ngboost()`](https://bonijoao.github.io/ngboostr/reference/ngboost.md),
such as `dist` and `col_sample`, are given to
[`parsnip::set_engine()`](https://parsnip.tidymodels.org/reference/set_engine.html).
The default `dist` is `"normal"` for regression and `"bernoulli"` for
classification, which takes two classes.

For early stopping, give `early_stopping_rounds` and `validation_data`
to
[`parsnip::set_engine()`](https://parsnip.tidymodels.org/reference/set_engine.html).
`validation_data` is a list with elements `x` and `y`, as in the default
method of
[`ngboost()`](https://bonijoao.github.io/ngboostr/reference/ngboost.md);
a preprocessing recipe is not applied to it.

Predictions made through 'parsnip' are the mean (`type = "numeric"`),
the class or the class probabilities. For intervals, quantiles and the
full distribution, take the model out with
[`parsnip::extract_fit_engine()`](https://parsnip.tidymodels.org/reference/reexports.html)
and see
[`predict.ngboostr()`](https://bonijoao.github.io/ngboostr/reference/predict.ngboostr.md).
[`vignette("tidymodels", package = "ngboostr")`](https://bonijoao.github.io/ngboostr/articles/tidymodels.md)
shows the whole route.

'parsnip' checks new data before this package does. From version 1.7.0
it turns a factor level not seen in training into `NA`, with a warning,
where
[`predict.ngboostr()`](https://bonijoao.github.io/ngboostr/reference/predict.ngboostr.md)
gives an error.

## Examples

``` r
spec <- parsnip::boost_tree(trees = 20, learn_rate = 0.05) |>
  parsnip::set_engine("ngboostr", dist = "lognormal") |>
  parsnip::set_mode("regression")
fit <- parsnip::fit(spec, mpg ~ wt + hp, data = mtcars)
predict(fit, mtcars[1:3, ])
#> # A tibble: 3 × 1
#>   .pred
#>   <dbl>
#> 1  21.1
#> 2  21.1
#> 3  22.3

# The predictive distribution comes from the engine fit
predict(parsnip::extract_fit_engine(fit), mtcars[1:3, ], type = "interval")
#> # A tibble: 3 × 2
#>   .pred_lower .pred_upper
#>         <dbl>       <dbl>
#> 1        16.6        26.5
#> 2        16.6        26.5
#> 3        17.5        27.9
```
