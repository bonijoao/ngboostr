#' Print, summarise and plot a natural gradient boosting model
#'
#' `print()` shows the distribution, the number of iterations used
#' (`best_iter`) and fitted, the learning rate, the final training loss and,
#' when the model was fitted with validation data, the validation loss at
#' `best_iter`. For a Bernoulli model it also shows the two classes.
#' `summary()` adds the five most important variables for each parameter of
#' the distribution, from [ngboostr_importance()] (which includes surrogate
#' contributions, see there).
#' `plot()` draws the training loss against the iteration, adds the validation
#' loss when there is one, and marks `best_iter` with a vertical line.
#'
#' @param x,object A fitted model of class `ngboostr`, from [ngboost()]; for
#'   `print()` of a summary, the result of `summary()`.
#' @param ... For `plot()`, further arguments passed to [graphics::plot()]
#'   (for example `main`, `ylim` or `col`; `col` applies to the training
#'   curve). Not used by the other methods.
#'
#' @return `print()` and `plot()` return `x` invisibly. `summary()` returns an
#'   object of class `summary.ngboostr`, a list with the fitted model
#'   (`object`) and its importance (`importance`, a tibble from
#'   [ngboostr_importance()]).
#'   `plot()` signals an error of class `ngboostr_error_no_iterations` when the
#'   fit has no iterations, because there is no curve to draw.
#'
#' @examples
#' fit <- ngboost(mpg ~ wt + hp, data = mtcars, n_estimators = 30,
#'                learning_rate = 0.1)
#' fit
#' summary(fit)
#' plot(fit)
#' @name ngboostr-methods
#' @aliases print.ngboostr summary.ngboostr plot.ngboostr
NULL

#' @rdname ngboostr-methods
#' @export
print.ngboostr <- function(x, ...) {
  ngb_print_header(x)
  invisible(x)
}

#' @rdname ngboostr-methods
#' @export
summary.ngboostr <- function(object, ...) {
  structure(list(object = object, importance = ngboostr_importance(object)),
            class = "summary.ngboostr")
}

#' @rdname ngboostr-methods
#' @export
print.summary.ngboostr <- function(x, ...) {
  ngb_print_header(x$object)
  cat("\nTop variables by importance:\n")
  imp <- x$importance
  for (p in unique(imp$parameter)) {
    sub <- imp[imp$parameter == p, ]
    sub <- sub[order(-sub$importance), ][seq_len(min(5L, nrow(sub))), ]
    cat(sprintf("  %s\n", p))
    cat(sprintf("    %-*s %6.3f\n", max(nchar(sub$variable)), sub$variable,
                sub$importance), sep = "")
  }
  invisible(x)
}

#' @rdname ngboostr-methods
#' @export
plot.ngboostr <- function(x, ...) {
  call <- rlang::current_env()
  n <- length(x$train_loss)
  if (length(x$models) == 0L || n == 0L) {
    ngb_abort(c("There is no loss curve to plot.",
                x = "The fit has no boosting iterations.",
                i = "Lower `tol` or check the data and refit."),
              reason = "no_iterations", call = call)
  }
  has_val <- !is.null(x$val_loss)
  ylim <- range(c(x$train_loss, x$val_loss), finite = TRUE)
  args <- utils::modifyList(
    list(x = seq_len(n), y = x$train_loss, type = "l", xlab = "Iteration",
         ylab = "Loss", ylim = ylim, main = "Training loss"),
    list(...)
  )
  do.call(graphics::plot, args)
  if (has_val) {
    graphics::lines(seq_len(n), x$val_loss, col = "firebrick", lty = 2)
  }
  graphics::abline(v = x$best_iter, lty = 3, col = "gray40")
  if (has_val) {
    graphics::legend("topright", legend = c("train", "validation"),
                     col = c(if (is.null(args$col)) "black" else args$col[[1L]],
                             "firebrick"),
                     lty = c(1, 2), bty = "n")
  }
  invisible(x)
}

# Readable names of the distributions, keyed by `dist_name`.
ngb_dist_label <- function(name) {
  labels <- c(normal = "Normal", lognormal = "LogNormal", poisson = "Poisson",
              bernoulli = "Bernoulli")
  if (name %in% names(labels)) labels[[name]] else name
}

ngb_print_header <- function(x) {
  n_fit <- length(x$models)
  cat("<ngboostr> NGBoost model\n")
  cat(sprintf("  Distribution:   %s\n", ngb_dist_label(x$dist_name)))
  cat(sprintf("  Iterations:     %d used of %d fitted\n", x$best_iter, n_fit))
  cat(sprintf("  Learning rate:  %s\n", format(x$learning_rate)))
  if (n_fit > 0L) {
    cat(sprintf("  Train loss:     %.5f (final)\n", x$train_loss[[n_fit]]))
    if (!is.null(x$val_loss)) {
      cat(sprintf("  Val. loss:      %.5f (at iteration %d)\n",
                  x$val_loss[[x$best_iter]], x$best_iter))
    }
  } else {
    cat("  Train loss:     none (no iterations fitted)\n")
  }
  if (!is.null(x$y_levels)) {
    cat(sprintf("  Classes:        %s\n", paste(x$y_levels, collapse = ", ")))
  }
  invisible(x)
}
