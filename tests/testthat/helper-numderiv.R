# Central finite differences of a row-wise function f(th) -> length-n vector,
# with respect to each element of the n x k matrix `th`. Returns an n x k
# matrix of derivatives of f(th)[i] with respect to th[i, j].
numgrad <- function(f, th, h = 1e-6) {
  out <- matrix(0, nrow(th), ncol(th), dimnames = dimnames(th))
  for (j in seq_len(ncol(th))) {
    up <- th
    dn <- th
    up[, j] <- up[, j] + h
    dn[, j] <- dn[, j] - h
    out[, j] <- (f(up) - f(dn)) / (2 * h)
  }
  out
}
