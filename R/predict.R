#' Predict from a natural gradient boosting model
#'
#' Computes the predictive distribution of a fitted [ngboost()] model for new
#' rows and returns a summary of it. The parameters of row `i` are the initial
#' parameters plus, for each of the first `n_iter` iterations, minus the
#' learning rate times the line-search scale times the tree outputs.
#'
#' @param object A fitted model of class `ngboostr`, from [ngboost()].
#' @param newdata A data frame or tibble with the predictors used for
#'   training. A matrix is also accepted, and is treated like the `x` of the
#'   default method of [ngboost()] (a matrix without column names gets the
#'   names `x1`, `x2`, and so on). Training data are not stored, so `newdata`
#'   is required. Predictors may contain `NA`; a factor level not seen in
#'   training is an error.
#' @param type What to return:
#'   * `"response"`: the mean of the predictive distribution, a numeric vector;
#'   * `"params"`: a tibble with the natural parameters of the distribution
#'     (for the normal, `mean` and `sd`);
#'   * `"quantile"`: a tibble with one column per element of `probs`, named
#'     `.pred_q10`, `.pred_q50`, and so on (`.pred_q2.5` for 0.025);
#'   * `"interval"`: a tibble with `.pred_lower` and `.pred_upper`, the
#'     central predictive interval of coverage `level`;
#'   * `"dist"`: a vector of distributions from the 'distributional' package,
#'     which must be installed;
#'   * `"prob"`: for `dist = "bernoulli"`, a tibble with the probability of
#'     each class, in columns `.pred_<level>` named after `object$y_levels`
#'     (they sum to 1); an error for the other distributions;
#'   * `"class"`: for `dist = "bernoulli"`, a factor with levels
#'     `object$y_levels`: the second level when its probability is above 0.5,
#'     otherwise the first (so a probability of exactly 0.5 gives the first
#'     level); an error for the other distributions.
#'
#'   For `dist = "bernoulli"`, `"response"` is the probability of the second
#'   class, and `"quantile"` and `"interval"` use the binomial quantile
#'   function, so they take only the values 0 and 1.
#' @param probs For `type = "quantile"`, the probabilities, a numeric vector of
#'   distinct values strictly between 0 and 1.
#' @param level For `type = "interval"`, the coverage, a number strictly
#'   between 0 and 1.
#' @param n_iter Number of boosting iterations to use, a whole number from 0
#'   to the number of iterations in the fit. The default is `object$best_iter`;
#'   0 gives the initial (marginal) distribution for every row.
#' @param ... Not used; supplying arguments here is an error, which catches
#'   misspelled argument names.
#'
#' @return Depending on `type`: a numeric vector (`"response"`); a tibble with
#'   one row per row of `newdata` (`"params"`, `"quantile"`, `"interval"`,
#'   `"prob"`); a factor (`"class"`); or a `distributional` vector with one
#'   element per row (`"dist"`).
#'
#' @examples
#' fit <- ngboost(mpg ~ wt + hp, data = mtcars, n_estimators = 30,
#'                learning_rate = 0.1)
#' new <- mtcars[1:3, ]
#' predict(fit, new)
#' predict(fit, new, type = "params")
#' predict(fit, new, type = "interval", level = 0.9)
#' predict(fit, new, type = "quantile", probs = c(0.25, 0.75))
#' @export
predict.ngboostr <- function(object, newdata,
                             type = c("response", "params", "quantile",
                                      "interval", "dist", "prob", "class"),
                             probs = c(0.1, 0.5, 0.9), level = 0.95,
                             n_iter = object$best_iter, ...) {
  call <- rlang::current_env()
  if (!inherits(object, "ngboostr")) {
    ngb_abort(c("`object` must be a fitted `ngboostr` model.",
                supplied_bullet(object),
                i = "Fit one with `ngboost()`."),
              reason = "bad_object", call = call)
  }
  dots <- list(...)
  if (length(dots) > 0L) {
    nms <- names(dots)
    nms <- if (is.null(nms)) rep("", length(dots)) else nms
    shown <- ifelse(nzchar(nms), sprintf("`%s`", nms), "an unnamed argument")
    ngb_abort(c("Unused arguments were supplied.",
                x = paste0("You supplied ", paste(shown, collapse = ", "), "."),
                i = "Check the spelling of the argument names."),
              reason = "bad_dots", call = call)
  }
  type_choices <- eval(formals(predict.ngboostr)$type)
  if (missing(type)) type <- type_choices[[1L]]
  check_choice(type, type_choices, "type", call = call)
  if (missing(newdata)) {
    ngb_abort(c("`newdata` is required.",
                x = "You did not supply `newdata`.",
                i = "Training data are not stored in the model, so `newdata` is required."),
              reason = "missing_newdata", call = call)
  }
  dist <- ngb_get_dist(object$dist_name)
  if (type %in% c("prob", "class") && dist$name != "bernoulli") {
    ngb_abort(c(sprintf("`type = \"%s\"` is only available for classification distributions.",
                        type),
                x = sprintf("The model uses the \"%s\" distribution.", object$dist_name),
                i = "Use `type = \"response\"`, `\"params\"`, `\"quantile\"` or `\"interval\"`."),
              reason = "bad_type", call = call)
  }
  if (type == "quantile") ngb_check_probs(probs, call)
  if (type == "interval") {
    check_number(level, "level", min = 0, max = 1, include_min = FALSE,
                 include_max = FALSE, call = call)
  }
  n_max <- length(object$models)
  check_count(n_iter, "n_iter", min = 0L, call = call)
  if (n_iter > n_max) {
    ngb_abort(c("`n_iter` must not exceed the number of iterations in the fit.",
                x = sprintf("You supplied %s, but `object` has %d iteration%s.",
                            format(n_iter), n_max, if (n_max == 1L) "" else "s"),
                i = sprintf("Use a value of at most %d.", n_max)),
              reason = "bad_n_iter", call = call)
  }
  if (type == "dist") {
    rlang::check_installed("distributional",
                           reason = "to return `type = \"dist\"` predictions.")
  }

  if (is.matrix(newdata)) newdata <- ngb_as_predictors(newdata, "newdata", call)
  X <- ngb_rebuild_frame(object$terms, object$xlevels, object$predictors,
                         newdata, response = FALSE, arg = "newdata",
                         call = call)$X
  theta <- ngb_predict_theta(object, X, n_iter)

  switch(type,
    response = dist$mean(theta),
    params = tibble::as_tibble(dist$link_inv(theta)),
    quantile = ngb_quantile_tibble(dist, theta, probs),
    interval = {
      a <- (1 - level) / 2
      tibble::tibble(.pred_lower = dist$quantile(theta, a),
                     .pred_upper = dist$quantile(theta, 1 - a))
    },
    dist = dist$to_distributional(theta),
    prob = {
      p <- dist$mean(theta)
      out <- tibble::tibble(1 - p, p, .name_repair = "minimal")
      names(out) <- paste0(".pred_", object$y_levels)
      out
    },
    class = {
      lv <- object$y_levels
      factor(lv[1L + (dist$mean(theta) > 0.5)], levels = lv)
    }
  )
}

# Replays the boosting updates of `ngb_fit_engine()` for the first `n_iter`
# iterations on predictor data frame `X`.
ngb_predict_theta <- function(object, X, n_iter) {
  k <- object$n_params
  n <- nrow(X)
  dist <- ngb_get_dist(object$dist_name)
  theta <- matrix(rep(object$init, each = n), nrow = n, ncol = k,
                  dimnames = list(NULL, dist$params))
  if (n == 0L) return(theta)
  learner <- ngb_tree_learner()
  for (m in seq_len(n_iter)) {
    mod <- object$models[[m]]
    X_cols <- X[, mod$cols, drop = FALSE]
    pred <- do.call(cbind, lapply(mod$learners, function(l) learner$predict(l, X_cols)))
    theta <- theta - object$learning_rate * object$scalings[[m]] * pred
  }
  theta
}

ngb_check_probs <- function(probs, call) {
  ok <- is.numeric(probs) && !is.object(probs) && length(probs) >= 1L &&
    !anyNA(probs) && all(probs > 0 & probs < 1)
  if (!ok) {
    ngb_abort(c("`probs` must be a non-empty numeric vector with values in (0, 1).",
                supplied_bullet(probs)),
              reason = "bad_probs", call = call)
  }
  if (anyDuplicated(probs) > 0L) {
    ngb_abort(c("`probs` must not contain duplicated values.",
                x = sprintf("Duplicated: %s.",
                            paste(unique(probs[duplicated(probs)]), collapse = ", "))),
              reason = "bad_probs", call = call)
  }
  invisible(probs)
}

ngb_quantile_tibble <- function(dist, theta, probs) {
  nm <- paste0(".pred_q", format(round(100 * probs, 10), trim = TRUE,
                                 scientific = FALSE, drop0trailing = TRUE))
  cols <- lapply(probs, function(p) dist$quantile(theta, p))
  names(cols) <- nm
  tibble::as_tibble(cols)
}
