# Fit a natural gradient boosting model

Fits the parameters of a predictive distribution by boosting regression
trees along the natural gradient of a proper scoring rule (Duan et al.,
2020). Instead of one number per observation the model learns, for every
row, all parameters of the chosen distribution.

## Usage

``` r
ngboost(x, ...)

# S3 method for class 'formula'
ngboost(
  formula,
  data,
  dist = "normal",
  n_estimators = 500L,
  learning_rate = 0.01,
  minibatch_frac = 1,
  col_sample = 1,
  natural_gradient = TRUE,
  max_depth = 3L,
  validation_data = NULL,
  early_stopping_rounds = NULL,
  tol = 1e-04,
  verbose = FALSE,
  ...
)

# Default S3 method
ngboost(
  x,
  y,
  dist = "normal",
  n_estimators = 500L,
  learning_rate = 0.01,
  minibatch_frac = 1,
  col_sample = 1,
  natural_gradient = TRUE,
  max_depth = 3L,
  validation_data = NULL,
  early_stopping_rounds = NULL,
  tol = 1e-04,
  verbose = FALSE,
  ...
)
```

## Arguments

- x:

  For the default method, a data frame or matrix of predictors. A matrix
  without column names gets the names `x1`, `x2`, and so on. The generic
  dispatches on this argument, which is a formula for the formula
  method.

- ...:

  Not used; supplying arguments here is an error, which catches
  misspelled argument names.

- formula:

  A formula with the response on the left, for example `y ~ x1 + x2`.

- data:

  A data frame (or tibble) with the variables in `formula`.

- dist:

  Name of the predictive distribution: `"normal"` (any numeric
  response), `"lognormal"` (positive response), `"poisson"` (counts,
  with a positive mean) or `"bernoulli"` (a factor with two levels, a
  logical or a numeric 0/1 response; the second level is the class whose
  probability is modelled).

- n_estimators:

  Maximum number of boosting iterations, a whole number of at least 1.

- learning_rate:

  Shrinkage applied to every step, a number in (0, 1\].

- minibatch_frac:

  Fraction of the rows used to fit the trees in each iteration, a number
  in (0, 1\].

- col_sample:

  Fraction of the predictors offered to the trees in each iteration, a
  number in (0, 1\].

- natural_gradient:

  If `TRUE` (the default) trees are fitted to the natural gradient; if
  `FALSE`, to the ordinary gradient.

- max_depth:

  Maximum depth of each tree, a whole number from 1 to 30.

- validation_data:

  Optional data used to monitor the out-of-sample score. For the formula
  method, a data frame with the response and the training predictors.
  For the default method, a list with elements `x` (data frame or
  matrix) and `y`. With `dist = "bernoulli"` the response must be of the
  same kind as in training (factor, logical or 0/1).

- early_stopping_rounds:

  `NULL` (no early stopping) or the number of iterations without
  improvement of the validation score after which boosting stops. It
  needs `validation_data`; without it a warning is given and the
  argument is ignored.

- tol:

  Boosting stops when the mean norm of the step proposed by the trees
  falls below this positive number.

- verbose:

  If `TRUE`, prints the training (and validation) score during fitting.

- y:

  For the default method, the response vector, with one value per row of
  `x`.

## Value

An object of class `ngboostr`, a list with

- `init`: the initial parameters (the marginal fit), on the internal
  scale;

- `models`: one element per iteration, with the columns used (`cols`)
  and one tree per parameter (`learners`);

- `scalings`: the line-search scale of each iteration;

- `learning_rate`: the learning rate used;

- `train_loss`: mean training score after each iteration;

- `val_loss`: mean validation score after each iteration, or `NULL`;

- `best_iter`: the iteration with the lowest validation score, or the
  number of iterations when there is no validation data;

- `dist_name`, `n_params`: the distribution and its number of
  parameters;

- `terms`, `xlevels`, `predictors`, `call`: what is needed to rebuild
  the predictors from new data;

- `y_levels`: for `dist = "bernoulli"`, the two class labels (the levels
  of a factor response, `c("FALSE", "TRUE")` for a logical one,
  `c("0", "1")` for a numeric one); otherwise `NULL`.

## Details

Each boosting iteration computes the natural gradient of the score for
every parameter, fits one regression tree per parameter to it, chooses a
common scale by a line search, and moves the parameters by
`learning_rate` times that scaled tree output. Trees are grown with
[`rpart::rpart()`](https://rdrr.io/pkg/rpart/man/rpart.html); missing
predictor values are allowed and are sent to the majority side of a
split.

The predictors are the variables of the terms that remain in the
formula: `y ~ . - z` leaves `z` out, and `y ~ a:b` uses `a` and `b`. The
trees find interactions themselves, so interaction terms add nothing
beyond their variables. Offsets are not supported.

Character predictors are converted to factors, with a warning. When
`minibatch_frac` and `col_sample` are both 1 no random numbers are used.
Otherwise each iteration draws rows and columns without replacement, so
results depend on the random seed.

## References

Duan, T., Anand, A., Ding, D. Y., Thai, K. K., Basu, S., Ng, A. and
Schuler, A. (2020). NGBoost: Natural Gradient Boosting for Probabilistic
Prediction.
[doi:10.48550/arXiv.1910.03225](https://doi.org/10.48550/arXiv.1910.03225)

## Examples

``` r
fit <- ngboost(mpg ~ wt + hp, data = mtcars, n_estimators = 20,
               learning_rate = 0.1)
fit$train_loss[c(1, length(fit$train_loss))]
#> [1] 3.051433 1.194801

# Same model through the matrix interface
fit2 <- ngboost(mtcars[c("wt", "hp")], mtcars$mpg, n_estimators = 20,
                learning_rate = 0.1)
all.equal(fit$train_loss, fit2$train_loss)
#> [1] TRUE
```
