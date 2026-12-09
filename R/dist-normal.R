#' Normal distribution, parameterised by (`loc`, `log_scale`), with
#' sigma = exp(`log_scale`). Score is the negative log density.
#'
#' Error reason: `bad_response` (invalid `y` in `check_y`).
#'
#' @noRd
NULL

ngb_dist_normal <- function() {
  new_ngb_dist(
    name = "normal",
    params = c("loc", "log_scale"),
    natural_names = c("mean", "sd"),
    init = function(y) {
      m <- mean(y)
      c(m, log(sqrt(mean((y - m)^2))))
    },
    link_inv = function(theta) {
      data.frame(mean = unname(theta[, 1]), sd = exp(unname(theta[, 2])))
    },
    score = function(theta, y, ...) {
      mu <- theta[, 1]
      ls <- theta[, 2]
      0.5 * log(2 * pi) + ls + (y - mu)^2 / (2 * exp(2 * ls))
    },
    d_score = function(theta, y, ...) {
      mu <- theta[, 1]
      z2 <- (y - mu)^2 / exp(2 * theta[, 2])
      out <- cbind(-(y - mu) / exp(2 * theta[, 2]), 1 - z2)
      colnames(out) <- colnames(theta)
      out
    },
    metric = function(theta, ...) {
      n <- nrow(theta)
      m <- array(0, c(2L, 2L, n))
      m[1L, 1L, ] <- exp(-2 * theta[, 2])
      m[2L, 2L, ] <- 2
      dimnames(m) <- list(c("loc", "log_scale"), c("loc", "log_scale"), NULL)
      attr(m, "diagonal") <- TRUE
      m
    },
    mean = function(theta) unname(theta[, 1]),
    quantile = function(theta, p) {
      stats::qnorm(p, mean = unname(theta[, 1]), sd = exp(unname(theta[, 2])))
    },
    check_y = normal_check_y,
    to_distributional = function(theta) {
      rlang::check_installed("distributional",
                             reason = "to build a `distributional` vector.")
      distributional::dist_normal(unname(theta[, 1]), exp(unname(theta[, 2])))
    }
  )
}

# Shared by the numeric-response distributions: `y` must be a finite numeric
# vector without missing values. Returns `y` invisibly.
ngb_check_numeric_y <- function(y, call = rlang::caller_env()) {
  if (!is.numeric(y) || is.object(y)) {
    ngb_abort(c("`y` must be a numeric vector.", supplied_bullet(y)),
              reason = "bad_response", call = call)
  }
  if (length(y) == 0L) {
    ngb_abort(c("`y` must have at least one observation.",
                x = "You supplied an empty vector."),
              reason = "bad_response", call = call)
  }
  n_na <- sum(is.na(y))
  if (n_na > 0L) {
    ngb_abort(c("`y` must not contain missing values.",
                x = sprintf("You supplied %d missing value%s (`NA` or `NaN`).",
                            n_na, if (n_na == 1L) "" else "s")),
              reason = "bad_response", call = call)
  }
  n_inf <- sum(!is.finite(y))
  if (n_inf > 0L) {
    ngb_abort(c("`y` must be finite.",
                x = sprintf("You supplied %d infinite value%s.",
                            n_inf, if (n_inf == 1L) "" else "s")),
              reason = "bad_response", call = call)
  }
  invisible(y)
}

normal_check_y <- function(y, call = rlang::caller_env()) {
  ngb_check_numeric_y(y, call)
  if (length(unique(y)) == 1L) {
    ngb_abort(c("`y` must not be constant for the normal distribution.",
                x = sprintf("All %d responses equal %s, so the scale is not identifiable.",
                            length(y), format(y[[1L]], digits = 15))),
              reason = "bad_response", call = call)
  }
  invisible(y)
}
