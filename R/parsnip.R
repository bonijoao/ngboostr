#' Fit a model from predictors and a response, for 'parsnip'
#'
#' This is the function that the `"ngboostr"` engine of
#' [parsnip::boost_tree()] calls. It passes its arguments to the default method
#' of [ngboost()]. Use [ngboost()] directly outside 'tidymodels'.
#'
#' Loading 'ngboostr' registers the engine for the modes `"regression"` and
#' `"classification"`. The main arguments of [parsnip::boost_tree()] are
#' translated as follows; arguments left out keep the defaults of [ngboost()].
#'
#' | `boost_tree()` | `ngboost()` |
#' |:---------------|:------------|
#' | `trees`        | `n_estimators` |
#' | `learn_rate`   | `learning_rate` |
#' | `tree_depth`   | `max_depth` |
#' | `sample_size`  | `minibatch_frac` (a proportion, not a number of rows) |
#'
#' The other main arguments (`mtry`, `min_n`, `loss_reduction` and `stop_iter`)
#' have no counterpart and 'parsnip' drops them without a message. To sample
#' predictors, set `col_sample`.
#'
#' With a formula, 'parsnip' builds the predictors itself before calling this
#' function, and it keeps every variable of the formula, so `y ~ . - z` still
#' passes `z`. Drop the column from the data, or use a recipe, instead.
#'
#' Other arguments of [ngboost()], such as `dist` and `col_sample`, are given
#' to [parsnip::set_engine()]. The default `dist` is `"normal"` for regression
#' and `"bernoulli"` for classification, which takes two classes.
#'
#' For early stopping, give `early_stopping_rounds` and `validation_data` to
#' [parsnip::set_engine()]. `validation_data` is a list with elements `x` and
#' `y`, as in the default method of [ngboost()]; a preprocessing recipe is not
#' applied to it.
#'
#' Predictions made through 'parsnip' are the mean (`type = "numeric"`), the
#' class or the class probabilities. For intervals, quantiles and the full
#' distribution, take the model out with [parsnip::extract_fit_engine()] and
#' see [predict.ngboostr()]. `vignette("tidymodels", package = "ngboostr")`
#' shows the whole route.
#'
#' 'parsnip' checks new data before this package does. From version 1.7.0 it
#' turns a factor level not seen in training into `NA`, with a warning, where
#' [predict.ngboostr()] gives an error.
#'
#' @param x A data frame or matrix of predictors.
#' @param y The response, with one value per row of `x`.
#' @param ... Other arguments of [ngboost()].
#'
#' @return An object of class `ngboostr`; see [ngboost()].
#'
#' @examples
#' spec <- parsnip::boost_tree(trees = 20, learn_rate = 0.05) |>
#'   parsnip::set_engine("ngboostr", dist = "lognormal") |>
#'   parsnip::set_mode("regression")
#' fit <- parsnip::fit(spec, mpg ~ wt + hp, data = mtcars)
#' predict(fit, mtcars[1:3, ])
#'
#' # The predictive distribution comes from the engine fit
#' predict(parsnip::extract_fit_engine(fit), mtcars[1:3, ], type = "interval")
#' @keywords internal
#' @export
ngboost_fit_xy <- function(x, y, ...) {
  ngboost.default(x = x, y = y, ...)
}

# Registers the `"ngboostr"` engine of `parsnip::boost_tree()`. 'parsnip' keeps
# engines in its own environment, which outlives a reload of this package, so
# nothing is done when the engine is already there.
ngb_register_parsnip <- function() {
  if ("ngboostr" %in% parsnip::get_from_env("boost_tree")$engine) {
    return(invisible(FALSE))
  }
  main_args <- list(
    list(parsnip = "trees", original = "n_estimators", fun = "trees"),
    list(parsnip = "learn_rate", original = "learning_rate", fun = "learn_rate"),
    list(parsnip = "tree_depth", original = "max_depth", fun = "tree_depth"),
    list(parsnip = "sample_size", original = "minibatch_frac", fun = "sample_prop")
  )
  for (a in main_args) {
    parsnip::set_model_arg(
      model = "boost_tree", eng = "ngboostr", parsnip = a$parsnip,
      original = a$original, func = list(pkg = "dials", fun = a$fun),
      has_submodel = FALSE
    )
  }
  dists <- c(regression = "normal", classification = "bernoulli")
  for (mode in names(dists)) {
    parsnip::set_model_engine("boost_tree", mode = mode, eng = "ngboostr")
    parsnip::set_dependency("boost_tree", eng = "ngboostr", pkg = "ngboostr",
                            mode = mode)
    parsnip::set_fit(
      model = "boost_tree", eng = "ngboostr", mode = mode,
      value = list(
        interface = "data.frame",
        protect = c("x", "y"),
        func = c(pkg = "ngboostr", fun = "ngboost_fit_xy"),
        defaults = list(dist = dists[[mode]])
      )
    )
    parsnip::set_encoding(
      model = "boost_tree", eng = "ngboostr", mode = mode,
      options = list(predictor_indicators = "none", compute_intercept = FALSE,
                     remove_intercept = FALSE, allow_sparse_x = FALSE)
    )
  }
  ngb_set_parsnip_pred("regression", "numeric", "response")
  ngb_set_parsnip_pred("classification", "class", "class")
  ngb_set_parsnip_pred("classification", "prob", "prob")
  invisible(TRUE)
}

# `type` is the prediction type in 'parsnip', `own` the one in
# `predict.ngboostr()`.
ngb_set_parsnip_pred <- function(mode, type, own) {
  parsnip::set_pred(
    model = "boost_tree", eng = "ngboostr", mode = mode, type = type,
    value = list(
      pre = NULL, post = NULL, func = c(fun = "predict"),
      args = list(object = quote(object$fit), newdata = quote(new_data),
                  type = own)
    )
  )
}
