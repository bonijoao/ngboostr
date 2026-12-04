#' Regression-tree base learner.
#'
#' `ngb_tree_learner()` returns a list with two functions: `fit(X, g)` grows a
#' regression tree for the numeric vector `g` on the predictor data frame `X`,
#' and `predict(model, X)` returns its predictions as a plain numeric vector.
#' Trees are grown with `rpart::rpart()`; a missing predictor value goes to the
#' majority side of a split (`usesurrogate = 2`, no surrogate splits), so rows
#' with `NA` are accepted at fit and prediction time. The fitted object drops
#' `where`, `y` and `call`, and the formula environment is the base
#' environment, so a tree does not keep the training data alive.
#'
#' @noRd
NULL

ngb_tree_learner <- function(max_depth = 3L, min_split = 2L, min_bucket = 1L) {
  control <- rpart::rpart.control(
    maxdepth = max_depth, minsplit = min_split, minbucket = min_bucket,
    cp = 0, xval = 0, maxcompete = 0, maxsurrogate = 0, usesurrogate = 2
  )
  list(
    fit = function(X, g) {
      # The response column must not collide with a predictor name.
      gname <- make.unique(c(names(X), ".g"))[[ncol(X) + 1L]]
      data <- X
      data[[gname]] <- g
      formula <- stats::reformulate(sprintf("`%s`", names(X)),
                                    response = sprintf("`%s`", gname),
                                    env = baseenv())
      model <- rpart::rpart(formula, data = data, method = "anova",
                            control = control)
      model$where <- NULL
      model$y <- NULL
      model$call <- NULL
      model
    },
    predict = function(model, X) {
      unname(stats::predict(model, newdata = X))
    }
  )
}
