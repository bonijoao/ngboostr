#' Distribution interface.
#'
#' A distribution (class `ngb_dist`) bundles everything the boosting engine
#' needs to know about a predictive family. Parameters live on an internal
#' (unconstrained) scale `theta`, an n x k numeric matrix whose columns are
#' named by `params`. Fields:
#'
#' * `name`, `params`, `natural_names` -- identifiers; `params` and
#'   `natural_names` are character vectors of the same length k
#' * `init(y)` -- length-k internal starting parameters (marginal MLE)
#' * `link_inv(theta)` -- data frame with the natural parameters
#' * `score(theta, y, ...)` -- length-n score (negative log density)
#' * `d_score(theta, y, ...)` -- n x k gradient of the score w.r.t. `theta`
#' * `metric(theta, ...)` -- k x k x n Fisher information in `theta`; may carry
#'   `attr(, "diagonal") = TRUE`
#' * `mean(theta)`, `quantile(theta, p)` -- length-n summaries
#' * `check_y(y)` -- validated response, or an error. A distribution with
#'   classes (Bernoulli) returns the numeric response used by the engine, with
#'   the class labels in `attr(, "y_levels")`, and takes `levels` for a
#'   validation response
#' * `to_distributional(theta)` -- `distributional` vector
#'
#' The `...` of `score`, `d_score` and `metric` is reserved for censoring and
#' ignored for now.
#'
#' Error reasons: `bad_dist` (malformed `ngb_dist` or non-`ngb_dist` argument),
#' plus `bad_choice` from `ngb_get_dist()`.
#'
#' @noRd
NULL

dist_fn_fields <- c("init", "link_inv", "score", "d_score", "metric", "mean",
                    "quantile", "check_y", "to_distributional")

new_ngb_dist <- function(name, params, natural_names, init, link_inv, score,
                         d_score, metric, mean, quantile, check_y,
                         to_distributional) {
  call <- rlang::current_env()
  if (!(is.character(name) && length(name) == 1L && !is.na(name))) {
    ngb_abort(c("`name` must be a single string.", supplied_bullet(name)),
              reason = "bad_dist", call = call)
  }
  for (arg in c("params", "natural_names")) {
    v <- get(arg)
    if (!(is.character(v) && length(v) >= 1L && !anyNA(v))) {
      ngb_abort(c(sprintf("`%s` must be a non-empty character vector.", arg),
                  supplied_bullet(v)),
                reason = "bad_dist", call = call)
    }
  }
  if (length(params) != length(natural_names)) {
    ngb_abort(
      c("`params` and `natural_names` must have the same length.",
        x = sprintf("`params` has length %d and `natural_names` has length %d.",
                    length(params), length(natural_names))),
      reason = "bad_dist", call = call
    )
  }
  fields <- list(init = init, link_inv = link_inv, score = score,
                 d_score = d_score, metric = metric, mean = mean,
                 quantile = quantile, check_y = check_y,
                 to_distributional = to_distributional)
  for (arg in dist_fn_fields) {
    if (!is.function(fields[[arg]])) {
      ngb_abort(c(sprintf("`%s` must be a function.", arg),
                  supplied_bullet(fields[[arg]])),
                reason = "bad_dist", call = call)
    }
  }
  structure(
    c(list(name = name, params = params, natural_names = natural_names), fields),
    class = "ngb_dist"
  )
}

check_dist <- function(x, arg = "dist", call = rlang::caller_env()) {
  if (!inherits(x, "ngb_dist")) {
    ngb_abort(c(sprintf("`%s` must be an `ngb_dist` object.", arg),
                supplied_bullet(x),
                i = "Create one with `ngb_get_dist()`."),
              reason = "bad_dist", call = call)
  }
  invisible(x)
}

# Registry: name -> constructor. Adding a distribution means adding its file
# and one entry here. A function (not a constant) so that file collation order
# does not matter.
ngb_dist_registry <- function() {
  list(normal = ngb_dist_normal, lognormal = ngb_dist_lognormal,
       poisson = ngb_dist_poisson, bernoulli = ngb_dist_bernoulli)
}

ngb_get_dist <- function(name) {
  registry <- ngb_dist_registry()
  check_choice(name, names(registry), "name")
  registry[[name]]()
}
