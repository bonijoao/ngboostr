#' Variable importance of a natural gradient boosting model
#'
#' Measures how much each predictor contributes to each parameter of the
#' predictive distribution. For one parameter, the importance of a variable is
#' the sum over the first `n_iter` iterations of the absolute line-search
#' scale of the iteration times the `variable.importance` that
#' [rpart::rpart()] reports for that parameter's tree in that iteration (0 when
#' the variable does not appear in the tree). The values are then divided by
#' their sum, so that within each parameter they add to 1.
#'
#' The `variable.importance` of [rpart::rpart()] counts the improvement of
#' every split on a variable, and also the improvement credited to it as a
#' surrogate or competing split, so it includes surrogate contributions.
#'
#' @param object A fitted model of class `ngboostr`, from [ngboost()].
#' @param n_iter Number of boosting iterations to use, a whole number from 0
#'   to the number of iterations in the fit. The default is `object$best_iter`.
#'
#' @return A tibble with one row for each combination of parameter and
#'   predictor, and columns `parameter` (the internal parameter names of the
#'   distribution, such as `loc` and `scale` for the normal), `variable` (every
#'   predictor of the model, in the order used for training) and `importance`.
#'   A predictor that is never used has importance 0. If all importances of a
#'   parameter are 0 (no tree has a split, `n_iter = 0`, or the fit has no
#'   iterations), they are left at 0 instead of being divided by 0, so the
#'   result never contains `NaN`.
#'
#' @examples
#' fit <- ngboost(mpg ~ wt + hp + qsec, data = mtcars, n_estimators = 30,
#'                learning_rate = 0.1)
#' ngboostr_importance(fit)
#' @export
ngboostr_importance <- function(object, n_iter = object$best_iter) {
  call <- rlang::current_env()
  if (!inherits(object, "ngboostr")) {
    ngb_abort(c("`object` must be a fitted `ngboostr` model.",
                supplied_bullet(object),
                i = "Fit one with `ngboost()`."),
              reason = "bad_object", call = call)
  }
  ngb_check_n_iter(n_iter, object, call)

  params <- ngb_get_dist(object$dist_name)$params
  vars <- object$predictors
  imp <- matrix(0, nrow = length(vars), ncol = length(params),
                dimnames = list(vars, params))
  for (m in seq_len(n_iter)) {
    rho <- abs(object$scalings[[m]])
    for (j in seq_along(params)) {
      vi <- object$models[[m]]$learners[[j]]$variable.importance
      if (length(vi) > 0L) {
        imp[names(vi), j] <- imp[names(vi), j] + rho * vi
      }
    }
  }
  totals <- colSums(imp)
  for (j in seq_along(params)) {
    if (totals[[j]] > 0) imp[, j] <- imp[, j] / totals[[j]]
  }
  tibble::tibble(parameter = rep(params, each = length(vars)),
                 variable = rep(vars, times = length(params)),
                 importance = as.vector(imp))
}
