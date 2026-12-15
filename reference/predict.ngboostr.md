# Predict from a natural gradient boosting model

Computes the predictive distribution of a fitted
[`ngboost()`](https://bonijoao.github.io/ngboostr/reference/ngboost.md)
model for new rows and returns a summary of it. The parameters of row
`i` are the initial parameters plus, for each of the first `n_iter`
iterations, minus the learning rate times the line-search scale times
the tree outputs.

## Usage

``` r
# S3 method for class 'ngboostr'
predict(
  object,
  newdata,
  type = c("response", "params", "quantile", "interval", "dist", "prob", "class"),
  probs = c(0.1, 0.5, 0.9),
  level = 0.95,
  n_iter = object$best_iter,
  ...
)
```

## Arguments

- object:

  A fitted model of class `ngboostr`, from
  [`ngboost()`](https://bonijoao.github.io/ngboostr/reference/ngboost.md).

- newdata:

  A data frame or tibble with the predictors used for training. A matrix
  is also accepted, and is treated like the `x` of the default method of
  [`ngboost()`](https://bonijoao.github.io/ngboostr/reference/ngboost.md)
  (a matrix without column names gets the names `x1`, `x2`, and so on).
  Training data are not stored, so `newdata` is required. Each predictor
  must have the type it had in training (character and factor columns
  may replace each other), and only the columns of variables used by the
  model are needed. Predictors may contain `NA`, also in a whole column;
  rows with `NA` go to the majority side of each split. A factor level
  that is not among the training levels is an error. A level that is
  among them but had no training rows goes to the majority side, like
  `NA`.

- type:

  What to return:

  - `"response"`: the mean of the predictive distribution, a numeric
    vector;

  - `"params"`: a tibble with the natural parameters of the distribution
    (for the normal, `mean` and `sd`);

  - `"quantile"`: a tibble with one column per element of `probs`, named
    `.pred_q10`, `.pred_q50`, and so on (`.pred_q2.5` for 0.025);

  - `"interval"`: a tibble with `.pred_lower` and `.pred_upper`, the
    central predictive interval of coverage `level`;

  - `"dist"`: a vector of distributions from the 'distributional'
    package, which must be installed;

  - `"prob"`: for `dist = "bernoulli"`, a tibble with the probability of
    each class, in columns `.pred_<level>` named after `object$y_levels`
    (they sum to 1); an error for the other distributions;

  - `"class"`: for `dist = "bernoulli"`, a factor with levels
    `object$y_levels`: the second level when its probability is above
    0.5, otherwise the first (so a probability of exactly 0.5 gives the
    first level); an error for the other distributions.

  For `dist = "bernoulli"`, `"response"` is the probability of the
  second class, and `"quantile"` and `"interval"` use the binomial
  quantile function, so they take only the values 0 and 1.

- probs:

  For `type = "quantile"`, the probabilities, a numeric vector of
  distinct values strictly between 0 and 1.

- level:

  For `type = "interval"`, the coverage, a number strictly between 0 and
  1.

- n_iter:

  Number of boosting iterations to use, a whole number from 0 to the
  number of iterations in the fit. The default is `object$best_iter`; 0
  gives the initial (marginal) distribution for every row.

- ...:

  Not used; supplying arguments here is an error, which catches
  misspelled argument names.

## Value

Depending on `type`: a numeric vector (`"response"`); a tibble with one
row per row of `newdata` (`"params"`, `"quantile"`, `"interval"`,
`"prob"`); a factor (`"class"`); or a `distributional` vector with one
element per row (`"dist"`).

## Examples

``` r
fit <- ngboost(mpg ~ wt + hp, data = mtcars, n_estimators = 20,
               learning_rate = 0.05)
new <- mtcars[1:3, ]
predict(fit, new)
#> [1] 21.07194 21.07194 22.28721
predict(fit, new, type = "params")
#> # A tibble: 3 × 2
#>    mean    sd
#>   <dbl> <dbl>
#> 1  21.1  2.40
#> 2  21.1  2.40
#> 3  22.3  2.40
predict(fit, new, type = "interval", level = 0.9)
#> # A tibble: 3 × 2
#>   .pred_lower .pred_upper
#>         <dbl>       <dbl>
#> 1        17.1        25.0
#> 2        17.1        25.0
#> 3        18.3        26.2
predict(fit, new, type = "quantile", probs = c(0.25, 0.75))
#> # A tibble: 3 × 2
#>   .pred_q25 .pred_q75
#>       <dbl>     <dbl>
#> 1      19.5      22.7
#> 2      19.5      22.7
#> 3      20.7      23.9
```
