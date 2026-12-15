# Getting started with ngboostr

## A distribution for every row

Most regression models return one number per row. That number says
nothing about how wrong it may be, and the error is rarely the same
everywhere: the price of an ordinary house is easier to predict than the
price of an unusual one. A probabilistic model returns a whole
distribution per row instead, so each prediction carries its own
uncertainty. From it you can read a mean, an interval, a quantile or the
probability of any event.

Natural Gradient Boosting (NGBoost, Duan et al., 2020) gets there with
ordinary regression trees. You choose a family, such as the normal, and
the model boosts all of its parameters at once: the mean *and* the
standard deviation both depend on the predictors. Steps follow the
natural gradient, which takes into account how much a change in each
parameter changes the distribution, and so lets parameters on different
scales be learned together. **ngboostr** implements the method in R,
with trees grown by ‘rpart’.

``` r

library(ngboostr)
```

## Fit a regression

The `Boston` data, from the MASS package, hold the median house value
(`medv`, in thousands of dollars) of 506 areas around Boston. We split
the rows in three: one part to grow the trees, one to decide when to
stop, and one to judge the result.

``` r

set.seed(1)
part <- sample(rep(c("train", "valid", "test"), c(306, 100, 100)))
boston <- split(MASS::Boston, part)
```

``` r

form <- medv ~ lstat + rm + dis + crim + nox + ptratio + age
fit <- ngboost(form, data = boston$train, learning_rate = 0.05,
               validation_data = boston$valid, early_stopping_rounds = 20)
fit
#> <ngboostr> NGBoost model
#>   Distribution:   Normal
#>   Iterations:     32 used of 52 fitted
#>   Learning rate:  0.05
#>   Train loss:     1.96263 (final)
#>   Val. loss:      2.63485 (at iteration 32)
```

`n_estimators` is the maximum number of iterations (500 by default).
Here boosting stopped long before that, because the loss on the
validation rows had gone 20 iterations without improving. The loss is
the mean negative log of the density that the model gives to the
observed values, so lower is better. [Choosing when to
stop](#choosing-when-to-stop) shows why this matters.

## Ask for what you need

One fit answers several questions. `newdata` is always required, because
the model does not keep the training data.

``` r

new <- boston$test[1:4, ]
predict(fit, new)
#> [1] 29.44319 32.44620 24.33618 17.42853
predict(fit, new, type = "params")
#> # A tibble: 4 × 2
#>    mean    sd
#>   <dbl> <dbl>
#> 1  29.4  3.27
#> 2  32.4  3.82
#> 3  24.3  2.76
#> 4  17.4  3.22
predict(fit, new, type = "interval", level = 0.9)
#> # A tibble: 4 × 2
#>   .pred_lower .pred_upper
#>         <dbl>       <dbl>
#> 1        24.1        34.8
#> 2        26.2        38.7
#> 3        19.8        28.9
#> 4        12.1        22.7
predict(fit, new, type = "quantile", probs = c(0.1, 0.5, 0.9))
#> # A tibble: 4 × 3
#>   .pred_q10 .pred_q50 .pred_q90
#>       <dbl>     <dbl>     <dbl>
#> 1      25.3      29.4      33.6
#> 2      27.5      32.4      37.3
#> 3      20.8      24.3      27.9
#> 4      13.3      17.4      21.6
```

The second column of `"params"` is what sets this model apart: each area
has its own standard deviation, so the intervals differ in width.

With the ‘distributional’ package installed, `type = "dist"` returns the
distributions themselves, printed as `N(mean, variance)`. Here is the
probability that the value of each area is above 25 thousand dollars.

``` r

d <- predict(fit, new, type = "dist")
d
#> <distribution[4]>
#> [1] N(29, 11)  N(32, 15)  N(24, 7.6) N(17, 10)
1 - distributional::cdf(d, 25)
#> [1] 0.912897565 0.974289341 0.404970214 0.009433646
```

## Can the intervals be trusted?

An interval of 90% should contain about 90% of the values the model has
not seen. The plot shows the test rows in order of their predicted mean,
each with its interval. The orange points fall outside.

``` r

test <- boston$test
p <- predict(fit, test, type = "interval", level = 0.9)
inside <- test$medv >= p$.pred_lower & test$medv <= p$.pred_upper

o <- order(predict(fit, test))
plot(seq_along(o), test$medv[o], type = "n",
     ylim = range(p, test$medv),
     xlab = "Test rows, by predicted mean", ylab = "Median value (1000 USD)")
segments(seq_along(o), p$.pred_lower[o], y1 = p$.pred_upper[o],
         col = "grey70", lwd = 3)
points(seq_along(o), test$medv[o], pch = 19, cex = 0.7,
       col = ifelse(inside[o], "#0072B2", "#D55E00"))
```

![Observed values and 90% predictive intervals for the 100 test rows, in
order of predicted mean. Widths vary, and the widest intervals belong to
the areas with the highest predicted values. Most observed values fall
inside.](ngboostr_files/figure-html/interval-plot-1.png)

``` r

mean(inside)
#> [1] 0.91
```

## Is it better than a linear model?

A linear model also has a predictive distribution: a normal with the
same standard deviation for every row. To compare the two, use the same
loss as above on the test rows, the mean negative log-likelihood (NLL).
It rewards a distribution for being in the right place and for having
the right width. The linear model has no use for validation rows, so it
is given those as training data.

``` r

lin <- lm(form, data = rbind(boston$train, boston$valid))

nll <- function(y, mu, sd) -mean(dnorm(y, mu, sd, log = TRUE))
pars <- predict(fit, test, type = "params")
mu_lm <- predict(lin, test)
c(ngboost = nll(test$medv, pars$mean, pars$sd),
  lm = nll(test$medv, mu_lm, sigma(lin)))
#>  ngboost       lm 
#> 2.555007 3.103185
```

The means alone, by root mean squared error:

``` r

c(ngboost = sqrt(mean((test$medv - pars$mean)^2)),
  lm = sqrt(mean((test$medv - mu_lm)^2)))
#>  ngboost       lm 
#> 3.275945 5.342606
```

And the mean width of the 90% intervals, with the coverage of the linear
model:

``` r

p_lm <- predict(lin, test, interval = "prediction", level = 0.9)
c(ngboost = mean(p$.pred_upper - p$.pred_lower),
  lm = mean(p_lm[, "upr"] - p_lm[, "lwr"]))
#>  ngboost       lm 
#> 11.61296 16.27459
mean(test$medv >= p_lm[, "lwr"] & test$medv <= p_lm[, "upr"])
#> [1] 0.89
```

Both sets of intervals cover close to what they promise, but those of
the linear model are wider on average. Its means are further from the
observed values, and it gives nearly the same width to every area. One
split is only one sample, so change the seed to see how much these
numbers move.

## Choosing when to stop

More iterations keep lowering the training loss, and at some point they
only memorise the data.
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) shows both
losses.

``` r

plot(fit)
```

![Training and validation loss by boosting iteration. The training loss
keeps falling while the validation loss reaches a minimum and then
rises.](ngboostr_files/figure-html/loss-1.png)

[`predict()`](https://rdrr.io/r/stats/predict.html) uses the iteration
with the lowest validation loss, stored in `fit$best_iter`, unless you
set `n_iter`.

Too many iterations do particular harm to a probabilistic model. The
trees chase the training rows, the remaining errors there shrink, and
the model concludes that it is far more certain than it is. The same
model without validation data, after 300 iterations:

``` r

fit_long <- ngboost(form, data = boston$train, learning_rate = 0.05,
                    n_estimators = 300)
p_long <- predict(fit_long, test, type = "interval", level = 0.9)
mean(test$medv >= p_long$.pred_lower & test$medv <= p_long$.pred_upper)
#> [1] 0.41
```

These intervals were also meant to cover 90%. Always keep some rows
aside, and check the coverage before using the intervals.

## Which variables matter

Each parameter has its own trees, so each has its own importances, which
add up to one. The names are those of the scale on which the trees work:
for the normal, `loc` is the mean and `log_scale` the logarithm of the
standard deviation. Importances come from the training rows. A variable
can matter for one and little for the other.

``` r

ngboostr_importance(fit)
#> # A tibble: 14 × 3
#>    parameter variable importance
#>    <chr>     <chr>         <dbl>
#>  1 loc       lstat       0.569  
#>  2 loc       rm          0.235  
#>  3 loc       dis         0.0979 
#>  4 loc       crim        0.0341 
#>  5 loc       nox         0.0356 
#>  6 loc       ptratio     0.0232 
#>  7 loc       age         0.00517
#>  8 log_scale lstat       0.181  
#>  9 log_scale rm          0.510  
#> 10 log_scale dis         0.180  
#> 11 log_scale crim        0.0798 
#> 12 log_scale nox         0.0212 
#> 13 log_scale ptratio     0.0235 
#> 14 log_scale age         0.00480
```

## Other distributions

The `dist` argument sets the family. Choose it from the kind of
response.

| `dist`        | Response         | Columns of `type = "params"` |
|:--------------|:-----------------|:-----------------------------|
| `"normal"`    | any number       | `mean`, `sd`                 |
| `"lognormal"` | positive numbers | `meanlog`, `sdlog`           |
| `"poisson"`   | counts           | `rate`                       |
| `"bernoulli"` | two classes      | `prob`                       |

### Counts

For counts, we simulate data whose true rate is known, so the fitted
rates can be compared with it. The fit uses only 50 iterations to keep
this example quick; with your own data, stop by validation as above.

``` r

set.seed(1)
counts <- data.frame(x1 = runif(600), x2 = runif(600))
counts$rate <- exp(0.5 + 2 * counts$x1 - counts$x2)
counts$y <- rpois(600, counts$rate)

fit_pois <- ngboost(y ~ x1 + x2, data = counts[1:400, ], dist = "poisson",
                    n_estimators = 50, learning_rate = 0.05)
held_out <- counts[401:600, ]
rate <- predict(fit_pois, held_out)
cor(rate, held_out$rate)
#> [1] 0.980247
c(fitted = mean(rate), true = mean(held_out$rate))
#>   fitted     true 
#> 3.538657 3.560933
predict(fit_pois, held_out[1:3, ], type = "interval", level = 0.9)
#> # A tibble: 3 × 2
#>   .pred_lower .pred_upper
#>         <dbl>       <dbl>
#> 1           1           6
#> 2           0           2
#> 3           2          10
```

The limits are whole numbers, as counts are, so the interval can cover
somewhat more than `level`.

### Two classes

`Pima.tr` and `Pima.te`, also from MASS, record whether women of Pima
heritage had diabetes (`type`), with a few health measurements. The
probability being modelled is that of the second level, `"Yes"`.

``` r

set.seed(1)
valid <- sample(nrow(MASS::Pima.tr), 50)
fit_pima <- ngboost(type ~ ., data = MASS::Pima.tr[-valid, ],
                    dist = "bernoulli", learning_rate = 0.05,
                    validation_data = MASS::Pima.tr[valid, ],
                    early_stopping_rounds = 20)
predict(fit_pima, MASS::Pima.te[1:4, ], type = "prob")
#> # A tibble: 4 × 2
#>   .pred_No .pred_Yes
#>      <dbl>     <dbl>
#> 1    0.217    0.783 
#> 2    0.858    0.142 
#> 3    0.923    0.0774
#> 4    0.832    0.168
predict(fit_pima, MASS::Pima.te[1:4, ], type = "class")
#> [1] Yes No  No  No 
#> Levels: No Yes
```

`"class"` picks the second level when its probability is above 0.5. On
the test data:

``` r

predicted <- predict(fit_pima, MASS::Pima.te, type = "class")
table(predicted, observed = MASS::Pima.te$type)
#>          observed
#> predicted  No Yes
#>       No  193  51
#>       Yes  30  58
mean(predicted == MASS::Pima.te$type)
#> [1] 0.7560241
mean(MASS::Pima.te$type == "No")
#> [1] 0.6716867
```

The last number is what you would get by always answering `"No"`.

## Common mistakes

Errors say which argument is wrong, what was supplied and what was
expected. A response that does not suit the distribution is one common
case:

``` r

ngboost(medv - 20 ~ lstat + rm, data = MASS::Boston, dist = "lognormal")
#> Error in `ngboost()`:
#> ! `y` must be positive for the lognormal distribution.
#> ✖ You supplied 215 values that are not positive (smallest: -15).
```

Another is an argument that does not exist. It is never ignored:

``` r

ngboost(medv ~ lstat + rm, data = MASS::Boston, n_trees = 100)
#> Error in `ngboost()`:
#> ! Unused arguments were supplied.
#> ✖ You supplied `n_trees`.
#> ℹ Check the spelling of the argument names.
```

## Where to go next

- [`?ngboost`](https://bonijoao.github.io/ngboostr/reference/ngboost.md)
  describes every argument, and
  [`?predict.ngboostr`](https://bonijoao.github.io/ngboostr/reference/predict.ngboostr.md)
  every type of prediction.
- The model is also an engine of
  [`parsnip::boost_tree()`](https://parsnip.tidymodels.org/reference/boost_tree.html),
  for use with ‘tidymodels’. See
  [`vignette("tidymodels", package = "ngboostr")`](https://bonijoao.github.io/ngboostr/articles/tidymodels.md).

## Reference

Duan, T., Anand, A., Ding, D. Y., Thai, K. K., Basu, S., Ng, A. and
Schuler, A. (2020). NGBoost: Natural Gradient Boosting for Probabilistic
Prediction. <https://doi.org/10.48550/arXiv.1910.03225>
