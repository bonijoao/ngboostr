# Variable importance of a natural gradient boosting model

Measures how much each predictor contributes to each parameter of the
predictive distribution. For one parameter, the importance of a variable
is the sum over the first `n_iter` iterations of the absolute
line-search scale of the iteration times the `variable.importance` that
[`rpart::rpart()`](https://rdrr.io/pkg/rpart/man/rpart.html) reports for
that parameter's tree in that iteration (0 when the variable does not
appear in the tree). The values are then divided by their sum, so that
within each parameter they add to 1.

## Usage

``` r
ngboostr_importance(object, n_iter = object$best_iter)
```

## Arguments

- object:

  A fitted model of class `ngboostr`, from
  [`ngboost()`](https://bonijoao.github.io/ngboostr/reference/ngboost.md).

- n_iter:

  Number of boosting iterations to use, a whole number from 0 to the
  number of iterations in the fit. The default is `object$best_iter`.

## Value

A tibble with one row for each combination of parameter and predictor,
and columns `parameter` (the internal parameter names of the
distribution, such as `loc` and `log_scale` for the normal), `variable`
(every predictor of the model, in the order used for training) and
`importance`. A predictor that is never used has importance 0. If all
importances of a parameter are 0 (no tree has a split, `n_iter = 0`, or
the fit has no iterations), they are left at 0 instead of being divided
by 0, so the result never contains `NaN`.

## Details

The tree importance is the `variable.importance` of
[`rpart::rpart()`](https://rdrr.io/pkg/rpart/man/rpart.html). The trees
of the model grow no surrogate or competing splits, so it reflects only
the primary splits.

## Examples

``` r
fit <- ngboost(mpg ~ wt + hp + qsec, data = mtcars, n_estimators = 20,
               learning_rate = 0.05)
ngboostr_importance(fit)
#> # A tibble: 6 × 3
#>   parameter variable importance
#>   <chr>     <chr>         <dbl>
#> 1 loc       wt           0.724 
#> 2 loc       hp           0.232 
#> 3 loc       qsec         0.0442
#> 4 log_scale wt           0.673 
#> 5 log_scale hp           0.151 
#> 6 log_scale qsec         0.176 
```
