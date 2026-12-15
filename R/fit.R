#' Fit a natural gradient boosting model
#'
#' Fits the parameters of a predictive distribution by boosting regression
#' trees along the natural gradient of a proper scoring rule (Duan et al.,
#' 2020). Instead of one number per observation the model learns, for every
#' row, all parameters of the chosen distribution.
#'
#' Each boosting iteration computes the natural gradient of the score for
#' every parameter, fits one regression tree per parameter to it, chooses a
#' common scale by a line search, and moves the parameters by
#' `learning_rate` times that scaled tree output. Trees are grown with
#' [rpart::rpart()]; missing predictor values are allowed and are sent to the
#' majority side of a split.
#'
#' The predictors are the variables of the terms that remain in the formula:
#' `y ~ . - z` leaves `z` out, and `y ~ a:b` uses `a` and `b`. The trees find
#' interactions themselves, so interaction terms add nothing beyond their
#' variables. Offsets are not supported.
#'
#' Character predictors are converted to factors, with a warning. When
#' `minibatch_frac` and `col_sample` are both 1 no random numbers are used.
#' Otherwise each iteration draws rows and columns without replacement, so
#' results depend on the random seed.
#'
#' @param x For the default method, a data frame or matrix of predictors. A
#'   matrix without column names gets the names `x1`, `x2`, and so on. The
#'   generic dispatches on this argument, which is a formula for the formula
#'   method.
#' @param formula A formula with the response on the left, for example
#'   `y ~ x1 + x2`.
#' @param data A data frame (or tibble) with the variables in `formula`.
#' @param y For the default method, the response vector, with one value per
#'   row of `x`.
#' @param dist Name of the predictive distribution: `"normal"` (any numeric
#'   response), `"lognormal"` (positive response), `"poisson"` (counts, with a
#'   positive mean) or `"bernoulli"` (a factor with two levels, a logical or a
#'   numeric 0/1 response; the second level is the class whose probability is
#'   modelled).
#' @param n_estimators Maximum number of boosting iterations, a whole number
#'   of at least 1.
#' @param learning_rate Shrinkage applied to every step, a number in (0, 1].
#' @param minibatch_frac Fraction of the rows used to fit the trees in each
#'   iteration, a number in (0, 1].
#' @param col_sample Fraction of the predictors offered to the trees in each
#'   iteration, a number in (0, 1].
#' @param natural_gradient If `TRUE` (the default) trees are fitted to the
#'   natural gradient; if `FALSE`, to the ordinary gradient.
#' @param max_depth Maximum depth of each tree, a whole number from 1 to 30.
#' @param validation_data Optional data used to monitor the out-of-sample
#'   score. For the formula method, a data frame with the response and the
#'   training predictors. For the default method, a list with elements `x`
#'   (data frame or matrix) and `y`. With `dist = "bernoulli"` the response
#'   must be of the same kind as in training (factor, logical or 0/1).
#' @param early_stopping_rounds `NULL` (no early stopping) or the number of
#'   iterations without improvement of the validation score after which
#'   boosting stops. It needs `validation_data`; without it a warning is
#'   given and the argument is ignored.
#' @param tol Boosting stops when the mean norm of the step proposed by the
#'   trees falls below this positive number.
#' @param verbose If `TRUE`, prints the training (and validation) score
#'   during fitting.
#' @param ... Not used; supplying arguments here is an error, which catches
#'   misspelled argument names.
#'
#' @return An object of class `ngboostr`, a list with
#'   * `init`: the initial parameters (the marginal fit), on the internal scale;
#'   * `models`: one element per iteration, with the columns used (`cols`)
#'     and one tree per parameter (`learners`);
#'   * `scalings`: the line-search scale of each iteration;
#'   * `learning_rate`: the learning rate used;
#'   * `train_loss`: mean training score after each iteration;
#'   * `val_loss`: mean validation score after each iteration, or `NULL`;
#'   * `best_iter`: the iteration with the lowest validation score, or the
#'     number of iterations when there is no validation data;
#'   * `dist_name`, `n_params`: the distribution and its number of parameters;
#'   * `terms`, `xlevels`, `predictors`, `call`: what is needed to rebuild the
#'     predictors from new data;
#'   * `y_levels`: for `dist = "bernoulli"`, the two class labels (the levels of
#'     a factor response, `c("FALSE", "TRUE")` for a logical one, `c("0", "1")`
#'     for a numeric one); otherwise `NULL`.
#'
#' @references
#' Duan, T., Anand, A., Ding, D. Y., Thai, K. K., Basu, S., Ng, A. and
#' Schuler, A. (2020). NGBoost: Natural Gradient Boosting for Probabilistic
#' Prediction. \doi{10.48550/arXiv.1910.03225}
#'
#' @examples
#' fit <- ngboost(mpg ~ wt + hp, data = mtcars, n_estimators = 20,
#'                learning_rate = 0.1)
#' fit$train_loss[c(1, length(fit$train_loss))]
#'
#' # Same model through the matrix interface
#' fit2 <- ngboost(mtcars[c("wt", "hp")], mtcars$mpg, n_estimators = 20,
#'                 learning_rate = 0.1)
#' all.equal(fit$train_loss, fit2$train_loss)
#' @export
ngboost <- function(x, ...) {
  UseMethod("ngboost")
}

#' @rdname ngboost
#' @export
ngboost.formula <- function(formula, data, dist = "normal", n_estimators = 500L,
                            learning_rate = 0.01, minibatch_frac = 1,
                            col_sample = 1, natural_gradient = TRUE,
                            max_depth = 3L, validation_data = NULL,
                            early_stopping_rounds = NULL, tol = 1e-4,
                            verbose = FALSE, ...) {
  cl <- match.call()
  call <- rlang::current_env()
  ngb_check_fit_args(dist, n_estimators, learning_rate, minibatch_frac,
                     col_sample, natural_gradient, max_depth,
                     early_stopping_rounds, tol, verbose, list(...), call)
  check_data_frame(data, "data", call = call)
  if (!is.null(validation_data)) {
    check_data_frame(validation_data, "validation_data", call = call)
  }
  early_stopping_rounds <- ngb_resolve_early_stopping(early_stopping_rounds,
                                                      validation_data)
  ngb_fit_frame(formula, data, validation_data, dist, n_estimators,
                learning_rate, minibatch_frac, col_sample, natural_gradient,
                max_depth, early_stopping_rounds, tol, verbose, cl, call)
}

#' @rdname ngboost
#' @export
ngboost.default <- function(x, y, dist = "normal", n_estimators = 500L,
                            learning_rate = 0.01, minibatch_frac = 1,
                            col_sample = 1, natural_gradient = TRUE,
                            max_depth = 3L, validation_data = NULL,
                            early_stopping_rounds = NULL, tol = 1e-4,
                            verbose = FALSE, ...) {
  cl <- match.call()
  call <- rlang::current_env()
  ngb_check_fit_args(dist, n_estimators, learning_rate, minibatch_frac,
                     col_sample, natural_gradient, max_depth,
                     early_stopping_rounds, tol, verbose, list(...), call)
  X <- ngb_as_predictors(x, "x", call)
  if (missing(y) || is.null(y)) {
    ngb_abort(c("`y` must be supplied.", x = "You supplied `NULL`."),
              reason = "bad_response", call = call)
  }
  ngb_check_response_shape(y, nrow(X), "y", call)

  resp <- make.unique(c(names(X), "y"))[[ncol(X) + 1L]]
  data <- X
  data[[resp]] <- y
  formula <- ngb_make_formula(resp, names(X))

  val_frame <- NULL
  if (!is.null(validation_data)) {
    v <- validation_data
    if (!(is.list(v) && !is.data.frame(v) && all(c("x", "y") %in% names(v)))) {
      ngb_abort(
        c("`validation_data` must be a list with elements `x` and `y`.",
          supplied_bullet(v),
          i = "For a formula, pass a data frame containing the response instead."),
        reason = "bad_validation_data", call = call
      )
    }
    val_frame <- ngb_as_predictors(v$x, "validation_data$x", call)
    ngb_check_response_shape(v$y, nrow(val_frame), "validation_data$y", call)
    val_frame[[resp]] <- v$y
  }
  early_stopping_rounds <- ngb_resolve_early_stopping(early_stopping_rounds,
                                                      validation_data)
  ngb_fit_frame(formula, data, val_frame, dist, n_estimators, learning_rate,
                minibatch_frac, col_sample, natural_gradient, max_depth,
                early_stopping_rounds, tol, verbose, cl, call)
}

# ---- argument checking -----------------------------------------------------
# Error reasons added here: `bad_formula`, `bad_response`, `bad_predictor`,
# `bad_validation_data`, `bad_dots`, `missing_columns`, `new_levels`
# (plus `bad_data`, `bad_count`, ... from the checkers).
# Warning reasons: `character_predictor`, `small_data`,
# `early_stopping_ignored`, `nonfinite_stop`, `no_iterations`.

ngb_check_fit_args <- function(dist, n_estimators, learning_rate, minibatch_frac,
                               col_sample, natural_gradient, max_depth,
                               early_stopping_rounds, tol, verbose, dots, call) {
  if (length(dots) > 0L) {
    nms <- names(dots)
    nms <- if (is.null(nms)) rep("", length(dots)) else nms
    shown <- ifelse(nzchar(nms), sprintf("`%s`", nms), "an unnamed argument")
    ngb_abort(c("Unused arguments were supplied.",
                x = paste0("You supplied ", paste(shown, collapse = ", "), "."),
                i = "Check the spelling of the argument names."),
              reason = "bad_dots", call = call)
  }
  check_choice(dist, names(ngb_dist_registry()), "dist", call = call)
  check_count(n_estimators, "n_estimators", call = call)
  check_proportion(learning_rate, "learning_rate", call = call)
  check_proportion(minibatch_frac, "minibatch_frac", call = call)
  check_proportion(col_sample, "col_sample", call = call)
  check_flag(natural_gradient, "natural_gradient", call = call)
  check_count(max_depth, "max_depth", call = call)
  check_number(max_depth, "max_depth", min = 1, max = 30, call = call)
  if (!is.null(early_stopping_rounds)) {
    check_count(early_stopping_rounds, "early_stopping_rounds", call = call)
  }
  check_number(tol, "tol", min = 0, include_min = FALSE, call = call)
  check_flag(verbose, "verbose", call = call)
  invisible(NULL)
}

ngb_resolve_early_stopping <- function(early_stopping_rounds, validation_data) {
  if (!is.null(early_stopping_rounds) && is.null(validation_data)) {
    ngb_warn(c("`early_stopping_rounds` needs `validation_data` and is ignored.",
               x = "You supplied `early_stopping_rounds` but no `validation_data`."),
             reason = "early_stopping_ignored")
    return(NULL)
  }
  early_stopping_rounds
}

# Predictors for the default method: a data frame or matrix with unique names.
ngb_as_predictors <- function(x, arg, call) {
  if (!(is.data.frame(x) || is.matrix(x))) {
    ngb_abort(c(sprintf("`%s` must be a data frame or a matrix.", arg),
                supplied_bullet(x)),
              reason = "bad_data", call = call)
  }
  if (is.matrix(x) && is.null(colnames(x))) {
    colnames(x) <- paste0("x", seq_len(ncol(x)))
  }
  x <- as.data.frame(x, stringsAsFactors = FALSE)
  if (ncol(x) == 0L) {
    ngb_abort(c(sprintf("`%s` must have at least one column.", arg),
                x = "You supplied no columns."),
              reason = "bad_data", call = call)
  }
  if (anyDuplicated(names(x)) > 0L) {
    ngb_abort(c(sprintf("`%s` must have unique column names.", arg),
                x = sprintf("Duplicated: %s.",
                            paste0("`", unique(names(x)[duplicated(names(x))]),
                                   "`", collapse = ", "))),
              reason = "bad_data", call = call)
  }
  x
}

ngb_check_response_shape <- function(y, n, arg, call) {
  if (!is.atomic(y) || !is.null(dim(y))) {
    ngb_abort(c(sprintf("`%s` must be a vector.", arg), supplied_bullet(y)),
              reason = "bad_response", call = call)
  }
  if (length(y) != n) {
    ngb_abort(c(sprintf("`%s` must have one value per row of the predictors.", arg),
                x = sprintf("The predictors have %d rows but `%s` has length %d.",
                            n, arg, length(y))),
              reason = "bad_response", call = call)
  }
  invisible(y)
}

ngb_make_formula <- function(response, predictors) {
  stats::reformulate(sprintf("`%s`", predictors),
                     response = sprintf("`%s`", response), env = baseenv())
}

ngb_check_no_na_response <- function(y, arg, call) {
  n_na <- sum(is.na(y))
  if (n_na > 0L) {
    ngb_abort(c(sprintf("`%s` must not contain missing values.", arg),
                x = sprintf("%d of %d rows have a missing response.",
                            n_na, length(y)),
                i = "Remove those rows before fitting."),
              reason = "bad_response", call = call)
  }
  invisible(y)
}

ngb_check_predictor_types <- function(X, call) {
  ok <- vapply(X, function(col) {
    is.null(dim(col)) && (is.numeric(col) || is.logical(col) ||
                            is.factor(col) || is.character(col))
  }, logical(1))
  if (!all(ok)) {
    ngb_abort(c("Predictors must be numeric, logical, factor or character columns.",
                x = sprintf("Unsupported: %s.",
                            paste0("`", names(X)[!ok], "`", collapse = ", ")),
                i = "Matrix-valued terms such as `poly()` are not supported; compute them as ordinary columns first."),
              reason = "bad_predictor", call = call)
  }
  invisible(X)
}

# ---- model frame -----------------------------------------------------------

# Builds the training predictors and response from a formula and data.
ngb_training_frame <- function(formula, data, dist, call) {
  if (nrow(data) == 0L) {
    ngb_abort(c("`data` must have at least one row.",
                x = "You supplied a data frame with 0 rows."),
              reason = "bad_data", call = call)
  }
  mf <- tryCatch(
    stats::model.frame(formula, data = data, na.action = stats::na.pass),
    error = function(e) {
      ngb_abort(c("`formula` could not be evaluated with `data`.",
                  x = conditionMessage(e),
                  i = "Check that every variable in the formula is a column of `data`."),
                reason = "bad_formula", call = call, parent = NA)
    }
  )
  mt <- stats::terms(mf)
  resp_idx <- attr(mt, "response")
  if (resp_idx == 0L) {
    ngb_abort(c("`formula` must have a response on the left-hand side.",
                x = sprintf("You supplied `%s`.", paste(deparse(formula), collapse = " ")),
                i = "Use a formula such as `y ~ x1 + x2`."),
              reason = "bad_formula", call = call)
  }
  if (!is.null(attr(mt, "offset"))) {
    ngb_abort(c("`formula` must not contain an offset.",
                x = sprintf("You supplied `%s`.", paste(deparse(formula), collapse = " ")),
                i = "NGBoost has no offset term. Remove `offset()`, or use the variable as an ordinary predictor."),
              reason = "bad_formula", call = call)
  }
  # Only the variables of the terms that remain are predictors: `y ~ . - z`
  # and `y ~ a:b` must not hand `z`, or nothing, to the trees. The model frame
  # is rebuilt from those variables, so new data need no other column.
  mf <- ngb_used_frame(mt, mf, data, call)
  ngb_check_outside_vars(stats::terms(mf), data, call)
  mt <- stats::terms(mf)
  resp_idx <- attr(mt, "response")
  X <- mf[, -resp_idx, drop = FALSE]
  if (ncol(X) == 0L) {
    ngb_abort(c("`formula` must have at least one predictor.",
                x = sprintf("You supplied `%s`.", paste(deparse(formula), collapse = " ")),
                i = "Use a formula such as `y ~ x1 + x2`."),
              reason = "bad_formula", call = call)
  }
  y <- stats::model.response(mf)
  if (!is.null(dim(y))) {
    ngb_abort(c("The response must be a single vector.", supplied_bullet(y)),
              reason = "bad_response", call = call)
  }
  ngb_check_predictor_types(X, call)
  xlevels <- stats::.getXlevels(mt, mf)

  is_chr <- vapply(X, is.character, logical(1))
  if (any(is_chr)) {
    ngb_warn(c("Character predictors were converted to factors.",
               x = sprintf("Converted: %s.",
                           paste0("`", names(X)[is_chr], "`", collapse = ", "))),
             reason = "character_predictor")
    X[is_chr] <- lapply(X[is_chr], factor)
  }

  ngb_check_no_na_response(y, "y", call)
  y <- dist$check_y(y, call = call)
  # A distribution with classes recodes the response and reports the labels.
  y_levels <- attr(y, "y_levels")
  attr(y, "y_levels") <- NULL
  if (nrow(X) < 10L) {
    ngb_warn(c("Very few rows to fit a boosting model.",
               x = sprintf("You supplied %d row%s; at least 10 are recommended.",
                           nrow(X), if (nrow(X) == 1L) "" else "s")),
             reason = "small_data")
  }
  # Variables that come from `data`: new data must supply these, and only
  # these. Other names, such as `pi`, come from the formula environment.
  attr(mt, "ngb_data_vars") <- intersect(all.vars(mt), names(data))
  list(X = X, y = y, y_levels = y_levels, terms = mt, xlevels = xlevels,
       predictors = names(X))
}

# Variables of the formula must be columns of `data`. Single values such as
# `pi`, and functions, may come from the formula environment; a longer vector
# from there could not be matched with new data at prediction time.
ngb_check_outside_vars <- function(mt, data, call) {
  env <- environment(mt)
  if (is.null(env)) return(invisible(NULL))
  outside <- setdiff(all.vars(stats::delete.response(mt)), names(data))
  bad <- outside[vapply(outside, function(v) {
    obj <- get0(v, envir = env, inherits = TRUE)
    !is.function(obj) && length(obj) > 1L
  }, logical(1))]
  if (length(bad) > 0L) {
    ngb_abort(c("Every variable of `formula` must be a column of `data`.",
                x = sprintf("Not in `data`: %s.",
                            paste0("`", bad, "`", collapse = ", ")),
                i = "Add these variables to `data`, so that new data can supply them too."),
              reason = "bad_formula", call = call)
  }
  invisible(NULL)
}

# Model frame with the response and the variables used by the remaining terms
# of `mt` only. A variable is used when its row of the `factors` attribute has
# a non-zero entry.
ngb_used_frame <- function(mt, mf, data, call) {
  fac <- attr(mt, "factors")
  vars <- as.list(attr(mt, "variables"))[-1L]
  used <- if (length(fac) == 0L) integer() else which(rowSums(fac != 0) > 0)
  if (length(used) == 0L || length(used) == length(vars) - 1L) return(mf)
  rhs <- Reduce(function(a, b) call("+", a, b), vars[used])
  formula <- stats::as.formula(call("~", vars[[attr(mt, "response")]], rhs),
                               env = environment(mt))
  tryCatch(
    stats::model.frame(formula, data = data, na.action = stats::na.pass),
    error = function(e) {
      ngb_abort(c("`formula` could not be evaluated with `data`.",
                  x = conditionMessage(e)),
                reason = "bad_formula", call = call, parent = NA)
    }
  )
}

# Rebuilds the predictor data frame (and optionally the response) from new
# data with the terms, factor levels and predictor names stored at fit time.
# Used for validation data now and by `predict()` later. Predictors may hold
# `NA`; a factor level not seen in training is an error naming the variable.
ngb_rebuild_frame <- function(terms, xlevels, predictors, newdata,
                              response = FALSE, arg = "newdata",
                              call = rlang::caller_env()) {
  check_data_frame(newdata, arg, call = call)
  tt <- if (response) terms else stats::delete.response(terms)
  needed <- all.vars(tt)
  data_vars <- attr(terms, "ngb_data_vars")
  if (!is.null(data_vars)) needed <- intersect(needed, data_vars)
  missing_cols <- setdiff(needed, names(newdata))
  if (length(missing_cols) > 0L) {
    ngb_abort(c(sprintf("`%s` is missing %d column%s used by the model.", arg,
                        length(missing_cols),
                        if (length(missing_cols) == 1L) "" else "s"),
                x = sprintf("Missing: %s.",
                            paste0("`", missing_cols, "`", collapse = ", ")),
                i = "Supply every column that was used for training."),
              reason = "missing_columns", call = call)
  }
  mf <- tryCatch(
    stats::model.frame(tt, data = newdata, na.action = stats::na.pass),
    error = function(e) {
      ngb_abort(c(sprintf("`%s` could not be turned into model predictors.",
                          arg),
                  x = conditionMessage(e)),
                reason = "bad_formula", call = call, parent = NA)
    }
  )
  mf <- ngb_match_classes(mf, predictors, attr(terms, "dataClasses"), arg, call)
  # Unseen levels are found by comparing each factor term (a plain column or
  # an expression such as `factor(k)`) with the stored levels, never by
  # reading R's error message, which is translated.
  for (v in intersect(names(xlevels), names(mf))) {
    seen <- unique(as.character(mf[[v]]))
    new_lv <- setdiff(seen[!is.na(seen)], xlevels[[v]])
    if (length(new_lv) > 0L) {
      ngb_new_levels_abort(v, new_lv, xlevels[[v]], arg, call)
    }
    if (!is.character(mf[[v]])) {
      mf[[v]] <- factor(as.character(mf[[v]]), levels = xlevels[[v]],
                        ordered = is.ordered(mf[[v]]))
    }
  }
  resp_idx <- attr(tt, "response")
  y <- NULL
  if (resp_idx > 0L) {
    y <- stats::model.response(mf)
    mf <- mf[, -resp_idx, drop = FALSE]
  }
  X <- mf[, predictors, drop = FALSE]
  ngb_check_predictor_types(X, call)
  is_chr <- vapply(X, is.character, logical(1))
  X[is_chr] <- Map(function(col, nm) factor(col, levels = xlevels[[nm]]),
                   X[is_chr], names(X)[is_chr])
  list(X = X, y = y)
}

# Gives each predictor of new data the class it had in training: a column of
# `NA` only takes the training class, a factor, ordered factor or character
# column takes the training kind of factor, and any other difference is an
# error.
ngb_match_classes <- function(mf, predictors, classes, arg, call) {
  if (is.null(classes)) return(mf)
  factorish <- c("factor", "ordered", "character")
  for (v in intersect(predictors, names(classes))) {
    want <- classes[[v]]
    col <- mf[[v]]
    have <- stats::.MFclass(col)
    if (identical(have, want)) next
    if (all(is.na(col))) {
      mf[[v]] <- switch(want,
        numeric = as.numeric(col),
        logical = as.logical(col),
        factor = factor(as.character(col)),
        ordered = factor(as.character(col), ordered = TRUE),
        character = as.character(col),
        col
      )
    } else if (want %in% factorish && have %in% factorish) {
      if (want == "ordered") mf[[v]] <- factor(as.character(col), ordered = TRUE)
      if (want == "factor" && have == "ordered") mf[[v]] <- factor(as.character(col))
    } else {
      ngb_abort(c(sprintf("`%s` has a column of the wrong type: `%s`.", arg, v),
                  x = sprintf("It is %s here, but it was %s in training.",
                              ngb_class_text(have), ngb_class_text(want)),
                  i = "Convert the column to the type used for training."),
                reason = "bad_predictor", call = call)
    }
  }
  mf
}

ngb_class_text <- function(cls) {
  texts <- c(numeric = "numeric", logical = "logical", factor = "a factor",
             ordered = "an ordered factor", character = "character")
  if (cls %in% names(texts)) texts[[cls]] else cls
}

ngb_new_levels_abort <- function(var, new_levels, known, arg, call) {
  shown <- utils::head(new_levels, 5L)
  more <- if (length(new_levels) > 5L) ", ..." else ""
  ngb_abort(c(sprintf("`%s` has levels of `%s` that were not seen in training.",
                      arg, var),
              x = sprintf("New levels: %s%s.",
                          paste0("\"", shown, "\"", collapse = ", "), more),
              i = sprintf("Training levels: %s.",
                          paste0("\"", utils::head(known, 10L), "\"",
                                 collapse = ", "))),
            reason = "new_levels", call = call)
}

# ---- fitting ---------------------------------------------------------------

ngb_fit_frame <- function(formula, data, validation_data, dist, n_estimators,
                          learning_rate, minibatch_frac, col_sample,
                          natural_gradient, max_depth, early_stopping_rounds,
                          tol, verbose, cl, call) {
  dist_obj <- ngb_get_dist(dist)
  tr <- ngb_training_frame(formula, data, dist_obj, call)

  X_val <- NULL
  y_val <- NULL
  if (!is.null(validation_data)) {
    if (nrow(validation_data) == 0L) {
      ngb_abort(c("`validation_data` must have at least one row.",
                  x = "You supplied a data frame with 0 rows."),
                reason = "bad_data", call = call)
    }
    vf <- ngb_rebuild_frame(tr$terms, tr$xlevels, tr$predictors, validation_data,
                            response = TRUE, arg = "validation_data", call = call)
    X_val <- vf$X
    y_val <- vf$y
    ngb_check_no_na_response(y_val, "validation response", call)
    if (is.null(tr$y_levels) && (!is.numeric(y_val) || is.object(y_val))) {
      ngb_abort(c("The validation response must be numeric, like the training response.",
                  supplied_bullet(y_val)),
                reason = "bad_response", call = call)
    }
    if (is.null(tr$y_levels)) {
      # Checking the pooled response validates the type without rejecting a
      # validation set that happens to be constant.
      dist_obj$check_y(c(tr$y, y_val), call = call)
    } else {
      # Classes: encode with the training labels.
      y_val <- dist_obj$check_y(y_val, call = call, levels = tr$y_levels)
      attr(y_val, "y_levels") <- NULL
    }
  }

  eng <- ngb_fit_engine(
    X = tr$X, y = tr$y, dist = dist_obj,
    learner = ngb_tree_learner(max_depth = max_depth),
    n_estimators = n_estimators, learning_rate = learning_rate,
    minibatch_frac = minibatch_frac, col_sample = col_sample,
    natural_gradient = natural_gradient, X_val = X_val, y_val = y_val,
    early_stopping_rounds = early_stopping_rounds, tol = tol, verbose = verbose
  )
  structure(
    c(eng, list(terms = tr$terms, xlevels = tr$xlevels,
                predictors = tr$predictors, y_levels = tr$y_levels, call = cl)),
    class = "ngboostr"
  )
}

# Boosting ends before iteration `m` because `what` is `NaN` or infinite.
ngb_warn_nonfinite <- function(m, what) {
  ngb_warn(c("Boosting stopped before `n_estimators` iterations.",
             x = sprintf("The %s of iteration %d is not finite.", what, m),
             i = sprintf("The model keeps the %d iteration%s before it.", m - 1L,
                         if (m == 2L) "" else "s"),
             i = "This can happen when the fit is nearly perfect. Try fewer iterations or a smaller `learning_rate`."),
           reason = "nonfinite_stop")
}

#' Boosting engine.
#'
#' `ngb_fit_engine()` runs the NGBoost loop on a predictor data frame `X` and
#' a response `y`. Per iteration: draw rows and columns (no random numbers
#' when all are used), compute the (natural) gradient at the current
#' parameters, fit one tree per parameter, stop if the mean norm of the step
#' is below `tol` (before the iteration is recorded), choose a scale by line
#' search on the drawn rows, and move all parameters by
#' `learning_rate * rho * tree output` (an iteration whose training score
#' would not be finite is discarded and ends boosting). `train_loss[m]` is the mean training
#' score after iteration m. With validation data `val_loss` is aligned with
#' `train_loss`, `best_iter = which.min(val_loss)`, and boosting stops after
#' `early_stopping_rounds` iterations without a lower validation score.
#'
#' @noRd
ngb_fit_engine <- function(X, y, dist, learner, n_estimators, learning_rate,
                           minibatch_frac, col_sample, natural_gradient,
                           X_val = NULL, y_val = NULL,
                           early_stopping_rounds = NULL, tol = 1e-4,
                           verbose = FALSE) {
  n <- nrow(X)
  p <- ncol(X)
  k <- length(dist$params)
  init <- dist$init(y)
  theta <- matrix(init, nrow = n, ncol = k, byrow = TRUE,
                  dimnames = list(NULL, dist$params))
  has_val <- !is.null(X_val)
  if (has_val) {
    theta_val <- matrix(init, nrow = nrow(X_val), ncol = k, byrow = TRUE,
                        dimnames = list(NULL, dist$params))
  }
  n_row <- max(1L, floor(minibatch_frac * n))
  n_col <- max(1L, floor(col_sample * p))
  every <- max(1L, n_estimators %/% 10L)
  sampled <- n_row < n || n_col < p

  models <- vector("list", n_estimators)
  scalings <- numeric(n_estimators)
  train_loss <- numeric(n_estimators)
  val_loss <- if (has_val) numeric(n_estimators) else NULL
  done <- 0L
  best_val <- Inf
  since_best <- 0L

  for (m in seq_len(n_estimators)) {
    idx <- if (n_row >= n) seq_len(n) else sort(sample.int(n, n_row))
    cols <- if (n_col >= p) names(X) else names(X)[sort(sample.int(p, n_col))]
    X_cols <- X[, cols, drop = FALSE]
    X_batch <- if (n_row >= n) X_cols else X_cols[idx, , drop = FALSE]

    g <- ngb_score(dist, theta[idx, , drop = FALSE], y[idx], natural_gradient)
    if (!all(is.finite(g))) {
      ngb_warn_nonfinite(m, "gradient")
      break
    }
    learners <- lapply(seq_len(k), function(j) learner$fit(X_batch, g[, j]))
    pred <- do.call(cbind, lapply(learners, function(mod) learner$predict(mod, X_cols)))
    step <- pred[idx, , drop = FALSE]
    if (!all(is.finite(step))) {
      ngb_warn_nonfinite(m, "tree output")
      break
    }
    if (mean(sqrt(rowSums(step^2))) < tol) {
      # With sampling, a small step may only mean that the drawn columns or
      # rows could not be split; try another draw. Otherwise it has converged.
      if (sampled) next
      break
    }

    rho <- ngb_line_search(dist, theta[idx, , drop = FALSE], step, y[idx], tol)
    theta_new <- theta - learning_rate * rho * pred
    loss_new <- mean(dist$score(theta_new, y))
    # A (near) perfect fit can push the scale to zero, where the score is no
    # longer finite; keep the last good state instead of recording NaN.
    if (!is.finite(loss_new)) {
      ngb_warn_nonfinite(m, "training loss")
      break
    }
    theta <- theta_new
    done <- done + 1L
    models[[done]] <- list(cols = cols, learners = learners)
    scalings[[done]] <- rho
    train_loss[[done]] <- loss_new

    if (has_val) {
      X_val_cols <- X_val[, cols, drop = FALSE]
      pred_val <- do.call(cbind, lapply(learners, function(mod) learner$predict(mod, X_val_cols)))
      theta_val <- theta_val - learning_rate * rho * pred_val
      val_loss[[done]] <- mean(dist$score(theta_val, y_val))
      if (is.finite(val_loss[[done]]) && val_loss[[done]] < best_val) {
        best_val <- val_loss[[done]]
        since_best <- 0L
      } else {
        since_best <- since_best + 1L
      }
    }

    if (verbose && (m %% every == 0L || m == 1L)) {
      cat(sprintf("[%d] train loss = %.5f%s\n", m, train_loss[[done]],
                  if (has_val) sprintf(", validation loss = %.5f", val_loss[[done]]) else ""))
    }
    if (has_val && !is.null(early_stopping_rounds) &&
        since_best >= early_stopping_rounds) {
      if (verbose) cat(sprintf("Early stopping at iteration %d.\n", m))
      break
    }
  }

  if (done == 0L) {
    ngb_warn(c("No boosting iteration was fitted.",
               x = "The trees found no step larger than `tol`, so every prediction is the initial (marginal) distribution.",
               i = "Check that the predictors vary, or lower `tol`."),
             reason = "no_iterations")
  }
  keep <- seq_len(done)
  if (has_val) val_loss <- val_loss[keep]
  # `which.min()` is empty when no validation loss is finite.
  best_iter <- if (has_val && any(is.finite(val_loss))) which.min(val_loss) else done
  list(
    init = init,
    models = models[keep],
    scalings = scalings[keep],
    learning_rate = learning_rate,
    train_loss = train_loss[keep],
    val_loss = val_loss,
    best_iter = as.integer(best_iter),
    dist_name = dist$name,
    n_params = k
  )
}
