# ngboostr with tidymodels

Loading **ngboostr** adds an engine, `"ngboostr"`, to
[`boost_tree()`](https://parsnip.tidymodels.org/reference/boost_tree.html)
from the ‘parsnip’ package. The model then works with the rest of
‘tidymodels’: recipes, workflows, resampling and tuning. This vignette
covers that route, and one trap on the way: tuning by the error of the
mean says little about the quality of the intervals. For the model
itself, read
[`vignette("ngboostr")`](https://bonijoao.github.io/ngboostr/articles/ngboostr.md)
first.

``` r

library(parsnip)
library(recipes)
library(workflows)
library(rsample)
library(tune)
library(ngboostr)
```

## Specify and fit

``` r

spec <- boost_tree(trees = 50, learn_rate = 0.05) |>
  set_engine("ngboostr", dist = "lognormal") |>
  set_mode("regression")

set.seed(1)
quake_split <- initial_split(quakes, prop = 0.75)
quake_train <- training(quake_split)
quake_test <- testing(quake_split)

quake_fit <- spec |>
  fit(stations ~ mag + depth + lat + long, data = quake_train)
predict(quake_fit, quake_test[1:3, ])
#> # A tibble: 3 × 1
#>   .pred
#>   <dbl>
#> 1  19.0
#> 2  20.8
#> 3  27.0
```

The response is the number of stations that reported each of 1000
earthquakes near Fiji. `.pred` is the mean of the predictive
distribution.

Four main arguments of
[`boost_tree()`](https://parsnip.tidymodels.org/reference/boost_tree.html)
are used:

| [`boost_tree()`](https://parsnip.tidymodels.org/reference/boost_tree.html) | [`ngboost()`](https://bonijoao.github.io/ngboostr/reference/ngboost.md) |
|:---|:---|
| `trees` | `n_estimators` |
| `learn_rate` | `learning_rate` |
| `tree_depth` | `max_depth` |
| `sample_size` | `minibatch_frac`, a proportion |

‘parsnip’ drops the others (`mtry`, `min_n`, `loss_reduction`,
`stop_iter`) without a message. Everything else that
[`ngboost()`](https://bonijoao.github.io/ngboostr/reference/ngboost.md)
accepts, such as `dist` or `col_sample`, goes in
[`set_engine()`](https://parsnip.tidymodels.org/reference/set_engine.html).
The default `dist` is `"normal"` for regression and `"bernoulli"` for
classification.

## Get the distribution

[`predict()`](https://rdrr.io/r/stats/predict.html) from ‘parsnip’
returns the mean. For intervals, quantiles and the distribution itself,
take the model out with
[`extract_fit_engine()`](https://hardhat.tidymodels.org/reference/hardhat-extract.html).

``` r

quake_fit |>
  extract_fit_engine() |>
  predict(quake_test[1:3, ], type = "interval", level = 0.9)
#> # A tibble: 3 × 2
#>   .pred_lower .pred_upper
#>         <dbl>       <dbl>
#> 1        11.1        29.8
#> 2        12.6        31.8
#> 3        14.8        44.1
```

## Use a recipe

Most of these earthquakes lie along two lines that are tilted on the
map, while a tree can only split along latitude or longitude. Principal
components turn the axes, and a recipe learns that step from the
training rows only.

``` r

quake_rec <- recipe(stations ~ mag + depth + lat + long, data = quake_train) |>
  step_normalize(lat, long) |>
  step_pca(lat, long, num_comp = 2)

quake_wf <- workflow() |>
  add_recipe(quake_rec) |>
  add_model(spec)

wf_fit <- fit(quake_wf, quake_train)
predict(wf_fit, quake_test[1:3, ])
#> # A tibble: 3 × 1
#>   .pred
#>   <dbl>
#> 1  18.4
#> 2  20.8
#> 3  27.8
```

The workflow prepares new data before it predicts. The engine inside it
does not: it knows only the columns that the recipe made. Prepare the
data yourself before asking the engine for a distribution. A small
function does both.

``` r

predict_engine <- function(wf_fit, new_data, ...) {
  baked <- bake(extract_recipe(wf_fit), new_data, all_predictors())
  predict(extract_fit_engine(wf_fit), baked, ...)
}
predict_engine(wf_fit, quake_test[1:3, ], type = "interval", level = 0.9)
#> # A tibble: 3 × 2
#>   .pred_lower .pred_upper
#>         <dbl>       <dbl>
#> 1        11.0        28.4
#> 2        12.4        32.0
#> 3        15.6        44.6
```

## Tune

Mark the arguments to tune with
[`tune()`](https://hardhat.tidymodels.org/reference/tune.html) and give
the values to try.

``` r

tune_wf <- quake_wf |>
  update_model(
    boost_tree(trees = tune(), learn_rate = 0.05) |>
      set_engine("ngboostr", dist = "lognormal") |>
      set_mode("regression")
  )

set.seed(2)
folds <- vfold_cv(quake_train, v = 3)
grid <- data.frame(trees = c(25, 50, 100, 200))
tuned <- tune_grid(tune_wf, resamples = folds, grid = grid)

rmse <- subset(collect_metrics(tuned), .metric == "rmse")
rmse[order(rmse$trees), c("trees", "mean", "std_err")]
#> # A tibble: 4 × 3
#>   trees  mean std_err
#>   <dbl> <dbl>   <dbl>
#> 1    25  10.5   0.318
#> 2    50  10.3   0.223
#> 3   100  10.3   0.196
#> 4   200  10.5   0.196
```

The root mean squared error judges only the mean. Over the whole grid it
moves by about one standard error, so it gives no firm reason to avoid
200 trees.

The distribution tells another story. The next chunk scores the same
folds with the mean negative log-likelihood (NLL), which also judges the
spread, and with the coverage of the 90% intervals.

``` r

score_fold <- function(split, trees) {
  fitted <- tune_wf |>
    finalize_workflow(list(trees = trees)) |>
    fit(analysis(split))
  held_out <- assessment(split)
  pars <- predict_engine(fitted, held_out, type = "params")
  int <- predict_engine(fitted, held_out, type = "interval", level = 0.9)
  y <- held_out$stations
  c(nll = -mean(dlnorm(y, pars$meanlog, pars$sdlog, log = TRUE)),
    coverage = mean(y >= int$.pred_lower & y <= int$.pred_upper))
}

scores <- sapply(grid$trees, function(trees) {
  rowMeans(sapply(folds$splits, score_fold, trees = trees))
})
by_trees <- data.frame(trees = grid$trees, t(scores))
by_trees
#>   trees      nll  coverage
#> 1    25 3.652238 0.9400000
#> 2    50 3.681465 0.8360000
#> 3   100 4.029451 0.7453333
#> 4   200 4.827651 0.6413333
```

With more trees the model grows too sure of itself: the NLL gets worse
and the intervals cover less than the 90% they promise. Choose by the
NLL when you need the distribution.

``` r

best <- by_trees$trees[which.min(by_trees$nll)]
final_fit <- tune_wf |>
  finalize_workflow(list(trees = best)) |>
  fit(quake_train)

int <- predict_engine(final_fit, quake_test, type = "interval", level = 0.9)
c(trees = best,
  coverage = mean(quake_test$stations >= int$.pred_lower &
                    quake_test$stations <= int$.pred_upper))
#>    trees coverage 
#>   25.000    0.948
```

## Classification

The engine takes two classes and returns classes and probabilities.

``` r

pima_fit <- boost_tree(trees = 30, learn_rate = 0.05) |>
  set_engine("ngboostr") |>
  set_mode("classification") |>
  fit(type ~ ., data = MASS::Pima.tr)

predict(pima_fit, MASS::Pima.te[1:3, ])
#> # A tibble: 3 × 1
#>   .pred_class
#>   <fct>      
#> 1 Yes        
#> 2 No         
#> 3 No
predict(pima_fit, MASS::Pima.te[1:3, ], type = "prob")
#> # A tibble: 3 × 2
#>   .pred_No .pred_Yes
#>      <dbl>     <dbl>
#> 1    0.153    0.847 
#> 2    0.977    0.0233
#> 3    0.981    0.0194
```

`dist = "bernoulli"` models the probability of the second level, here
`"Yes"`. The metrics of ‘yardstick’ take the first level as the event
unless you set `event_level = "second"`, so pair each probability column
with the right level.

## Early stopping

`stop_iter` has no effect with this engine. To stop by validation, pass
the rows to
[`set_engine()`](https://parsnip.tidymodels.org/reference/set_engine.html)
as a list with `x` and `y`.

``` r

predictors <- c("mag", "depth", "lat", "long")
set.seed(3)
keep <- sample(nrow(quake_train), 600)
valid <- quake_train[-keep, ]

stopped <- boost_tree(trees = 500, learn_rate = 0.05) |>
  set_engine("ngboostr", dist = "lognormal",
             validation_data = list(x = valid[predictors], y = valid$stations),
             early_stopping_rounds = 20) |>
  set_mode("regression") |>
  fit(stations ~ mag + depth + lat + long, data = quake_train[keep, ])

extract_fit_engine(stopped)$best_iter
#> [1] 39
```

A recipe is not applied to these rows. In a workflow with a recipe, tune
`trees` instead, as above.
