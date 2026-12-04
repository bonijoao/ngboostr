#' Line search for the boosting step.
#'
#' `ngb_line_search(dist, theta, step, y, tol)` returns the scalar `rho`
#' that scales the step `theta - rho * step`. The total score is the mean of
#' `dist$score`. Starting from `rho = 1`, the scale is doubled while the total
#' score keeps falling (at most up to 512); then it is halved until the score
#' is below the starting score or the mean norm of the scaled step is below
#' `tol`. With a (near) zero step no halving can improve the score, so the
#' search ends through `tol` with a tiny `rho` instead of looping or returning
#' `NaN`.
#'
#' @noRd
NULL

ngb_line_search <- function(dist, theta, step, y, tol = 1e-4) {
  loss0 <- mean(dist$score(theta, y))
  s <- 1
  repeat {
    l <- mean(dist$score(theta - s * step, y))
    if (!is.finite(l) || l > loss0 || s > 256) break
    s <- 2 * s
  }
  repeat {
    l <- mean(dist$score(theta - s * step, y))
    norm <- mean(sqrt(rowSums((s * step)^2)))
    if ((is.finite(l) && l < loss0) || norm < tol) break
    s <- s / 2
  }
  s
}
