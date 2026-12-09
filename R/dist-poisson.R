#' Poisson distribution, parameterised by `log_rate`, with rate =
#' exp(`log_rate`). Score is the negative log probability mass.
#'
#' Error reason: `bad_response` (invalid `y` in `check_y`).
#'
#' @noRd
NULL

ngb_dist_poisson <- function() {
  new_ngb_dist(
    name = "poisson",
    params = "log_rate",
    natural_names = "rate",
    init = function(y) log(mean(y)),
    link_inv = function(theta) data.frame(rate = exp(unname(theta[, 1]))),
    score = function(theta, y, ...) {
      lr <- theta[, 1]
      exp(lr) - y * lr + lgamma(y + 1)
    },
    d_score = function(theta, y, ...) {
      out <- cbind(exp(theta[, 1]) - y)
      colnames(out) <- colnames(theta)
      out
    },
    metric = function(theta, ...) {
      m <- array(exp(theta[, 1]), c(1L, 1L, nrow(theta)))
      dimnames(m) <- list("log_rate", "log_rate", NULL)
      attr(m, "diagonal") <- TRUE
      m
    },
    mean = function(theta) exp(unname(theta[, 1])),
    quantile = function(theta, p) stats::qpois(p, exp(unname(theta[, 1]))),
    check_y = poisson_check_y,
    to_distributional = function(theta) {
      rlang::check_installed("distributional",
                             reason = "to build a `distributional` vector.")
      distributional::dist_poisson(exp(unname(theta[, 1])))
    }
  )
}

poisson_check_y <- function(y, call = rlang::caller_env()) {
  ngb_check_numeric_y(y, call)
  bad <- y < 0 | y != round(y)
  if (any(bad)) {
    n_bad <- sum(bad)
    ngb_abort(c("`y` must be a non-negative integer vector (counts) for the poisson distribution.",
                x = sprintf("You supplied %d value%s that %s not a non-negative integer (first: %s).",
                            n_bad, if (n_bad == 1L) "" else "s",
                            if (n_bad == 1L) "is" else "are",
                            format(y[bad][[1L]], digits = 15))),
              reason = "bad_response", call = call)
  }
  if (!any(y > 0)) {
    ngb_abort(c("`y` must have a positive mean for the poisson distribution.",
                x = sprintf("All %d responses are zero, so the rate is not identifiable.",
                            length(y))),
              reason = "bad_response", call = call)
  }
  invisible(y)
}
