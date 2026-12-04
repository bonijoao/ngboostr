#' Ordinary and natural gradient of the score.
#'
#' `ngb_score()` returns the n x k gradient of the score with respect to
#' `theta`, or the natural gradient `metric[, , i]^{-1} g[i, ]` for each row.
#' Diagonal metrics (`attr(metric, "diagonal")`) use elementwise division;
#' otherwise each system is solved with `solve()`.
#'
#' Error reasons: `bad_dist`, `bad_theta`, `bad_response`, `bad_flag`.
#'
#' @noRd
NULL

ngb_score <- function(dist, theta, y, natural = TRUE) {
  check_dist(dist)
  k <- length(dist$params)
  if (!(is.matrix(theta) && is.numeric(theta))) {
    ngb_abort(c("`theta` must be a numeric matrix.", supplied_bullet(theta)),
              reason = "bad_theta")
  }
  if (ncol(theta) != k) {
    ngb_abort(c(sprintf("`theta` must have %d columns for the \"%s\" distribution.",
                        k, dist$name),
                x = sprintf("You supplied a matrix with %d column%s.",
                            ncol(theta), if (ncol(theta) == 1L) "" else "s")),
              reason = "bad_theta")
  }
  if (length(y) != nrow(theta)) {
    ngb_abort(c("`y` must have one value per row of `theta`.",
                x = sprintf("`theta` has %d rows but `y` has length %d.",
                            nrow(theta), length(y))),
              reason = "bad_response")
  }
  check_flag(natural, "natural")

  g <- dist$d_score(theta, y)
  if (!natural) {
    return(g)
  }
  m <- dist$metric(theta)
  if (isTRUE(attr(m, "diagonal"))) {
    diag_idx <- cbind(rep(seq_len(k), each = nrow(theta)),
                      rep(seq_len(k), each = nrow(theta)),
                      rep(seq_len(nrow(theta)), times = k))
    d <- matrix(m[diag_idx], nrow = nrow(theta), ncol = k)
    out <- g / d
  } else {
    out <- g
    for (i in seq_len(nrow(theta))) {
      out[i, ] <- solve(m[, , i], g[i, ])
    }
  }
  dimnames(out) <- dimnames(g)
  out
}
