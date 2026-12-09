#' Log-normal distribution. The parameters (`loc`, `log_scale`) are those of
#' the normal distribution of log(y), with sdlog = exp(`log_scale`). Score is
#' the negative log density, i.e. the normal score of log(y) plus log(y).
#'
#' Error reason: `bad_response` (invalid `y` in `check_y`).
#'
#' @noRd
NULL

ngb_dist_lognormal <- function() {
  new_ngb_dist(
    name = "lognormal",
    params = c("loc", "log_scale"),
    natural_names = c("meanlog", "sdlog"),
    init = function(y) {
      ly <- log(y)
      m <- mean(ly)
      c(m, log(sqrt(mean((ly - m)^2))))
    },
    link_inv = function(theta) {
      data.frame(meanlog = unname(theta[, 1]), sdlog = exp(unname(theta[, 2])))
    },
    score = function(theta, y, ...) {
      ly <- log(y)
      z <- (ly - theta[, 1]) * exp(-theta[, 2])
      0.5 * log(2 * pi) + theta[, 2] + z^2 / 2 + ly
    },
    d_score = function(theta, y, ...) {
      z <- (log(y) - theta[, 1]) * exp(-theta[, 2])
      out <- cbind(-z * exp(-theta[, 2]), 1 - z^2)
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
    mean = function(theta) exp(unname(theta[, 1]) + exp(2 * unname(theta[, 2])) / 2),
    quantile = function(theta, p) {
      stats::qlnorm(p, meanlog = unname(theta[, 1]), sdlog = exp(unname(theta[, 2])))
    },
    check_y = lognormal_check_y,
    to_distributional = function(theta) {
      rlang::check_installed("distributional",
                             reason = "to build a `distributional` vector.")
      distributional::dist_lognormal(unname(theta[, 1]), exp(unname(theta[, 2])))
    }
  )
}

lognormal_check_y <- function(y, call = rlang::caller_env()) {
  ngb_check_numeric_y(y, call)
  n_bad <- sum(y <= 0)
  if (n_bad > 0L) {
    ngb_abort(c("`y` must be positive for the lognormal distribution.",
                x = sprintf("You supplied %d value%s that %s not positive (smallest: %s).",
                            n_bad, if (n_bad == 1L) "" else "s",
                            if (n_bad == 1L) "is" else "are",
                            format(min(y), digits = 15))),
              reason = "bad_response", call = call)
  }
  if (length(unique(y)) == 1L) {
    ngb_abort(c("`y` must not be constant for the lognormal distribution.",
                x = sprintf("All %d responses equal %s, so the scale is not identifiable.",
                            length(y), format(y[[1L]], digits = 15))),
              reason = "bad_response", call = call)
  }
  invisible(y)
}
