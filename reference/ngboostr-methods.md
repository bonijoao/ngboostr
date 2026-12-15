# Print, summarise and plot a natural gradient boosting model

[`print()`](https://rdrr.io/r/base/print.html) shows the distribution,
the number of iterations used (`best_iter`) and fitted, the learning
rate, the final training loss and, when the model was fitted with
validation data, the validation loss at `best_iter`. For a Bernoulli
model it also shows the two classes.
[`summary()`](https://rdrr.io/r/base/summary.html) adds the five most
important variables for each parameter of the distribution, from
[`ngboostr_importance()`](https://bonijoao.github.io/ngboostr/reference/ngboostr_importance.md).
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) draws the
training loss against the iteration, adds the validation loss when there
is one, and marks `best_iter` with a vertical line.

## Usage

``` r
# S3 method for class 'ngboostr'
print(x, ...)

# S3 method for class 'ngboostr'
summary(object, ...)

# S3 method for class 'summary.ngboostr'
print(x, ...)

# S3 method for class 'ngboostr'
plot(x, ...)
```

## Arguments

- x, object:

  A fitted model of class `ngboostr`, from
  [`ngboost()`](https://bonijoao.github.io/ngboostr/reference/ngboost.md);
  for [`print()`](https://rdrr.io/r/base/print.html) of a summary, the
  result of [`summary()`](https://rdrr.io/r/base/summary.html).

- ...:

  For [`plot()`](https://rdrr.io/r/graphics/plot.default.html), further
  arguments passed to
  [`graphics::plot()`](https://rdrr.io/r/graphics/plot.default.html)
  (for example `main`, `ylim` or `col`; `col` applies to the training
  curve). Not used by the other methods.

## Value

[`print()`](https://rdrr.io/r/base/print.html) and
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) return `x`
invisibly. [`summary()`](https://rdrr.io/r/base/summary.html) returns an
object of class `summary.ngboostr`, a list with the fitted model
(`object`) and its importance (`importance`, a tibble from
[`ngboostr_importance()`](https://bonijoao.github.io/ngboostr/reference/ngboostr_importance.md)).
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) signals an
error of class `ngboostr_error_no_iterations` when the fit has no
iterations, because there is no curve to draw.

## Examples

``` r
fit <- ngboost(mpg ~ wt + hp, data = mtcars, n_estimators = 20,
               learning_rate = 0.05)
fit
#> <ngboostr> NGBoost model
#>   Distribution:   Normal
#>   Iterations:     20 used of 20 fitted
#>   Learning rate:  0.05
#>   Train loss:     2.06839 (final)
summary(fit)
#> <ngboostr> NGBoost model
#>   Distribution:   Normal
#>   Iterations:     20 used of 20 fitted
#>   Learning rate:  0.05
#>   Train loss:     2.06839 (final)
#> 
#> Top variables by importance:
#>   loc
#>     wt  0.766
#>     hp  0.234
#>   log_scale
#>     wt  0.797
#>     hp  0.203
plot(fit)
```
