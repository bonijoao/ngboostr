#' Bernoulli distribution, parameterised by `logit`, with prob =
#' plogis(`logit`) the probability of the second class. Score is the negative
#' log probability mass.
#'
#' The response may be a factor with two levels, a logical vector or a numeric
#' 0/1 vector. `check_y()` returns the numeric 0/1 vector used by the engine
#' (1 = second class) with the class labels in `attr(, "y_levels")`: the levels
#' of a factor, `c("FALSE", "TRUE")` for a logical, `c("0", "1")` for a numeric
#' vector. With `levels` (a validation response) the response is encoded with
#' those labels instead, and need not contain both classes.
#'
#' Error reason: `bad_response` (invalid `y` in `check_y`).
#'
#' @noRd
NULL

ngb_dist_bernoulli <- function() {
  new_ngb_dist(
    name = "bernoulli",
    params = "logit",
    natural_names = "prob",
    init = function(y) stats::qlogis(mean(y)),
    link_inv = function(theta) data.frame(prob = stats::plogis(unname(theta[, 1]))),
    score = function(theta, y, ...) {
      l <- theta[, 1]
      # log(1 + exp(l)) without overflow
      pmax(l, 0) + log1p(exp(-abs(l))) - y * l
    },
    d_score = function(theta, y, ...) {
      l <- theta[, 1]
      # p - y, computed as -(1 - p) for y = 1 so that it does not round to 0
      # when p rounds to 1
      g <- stats::plogis(l) - y
      one <- y == 1
      g[one] <- -stats::plogis(-l[one])
      out <- cbind(g)
      colnames(out) <- colnames(theta)
      out
    },
    metric = function(theta, ...) {
      # p (1 - p) = e^-|l| / (1 + e^-|l|)^2 stays positive far into the tails;
      # the floor only matters past |logit| ~ 745 and keeps the natural
      # gradient finite there
      e <- exp(-abs(theta[, 1]))
      m <- array(pmax(e / (1 + e)^2, .Machine$double.xmin), c(1L, 1L, nrow(theta)))
      dimnames(m) <- list("logit", "logit", NULL)
      attr(m, "diagonal") <- TRUE
      m
    },
    mean = function(theta) stats::plogis(unname(theta[, 1])),
    quantile = function(theta, p) {
      stats::qbinom(p, 1, stats::plogis(unname(theta[, 1])))
    },
    check_y = bernoulli_check_y,
    to_distributional = function(theta) {
      rlang::check_installed("distributional",
                             reason = "to build a `distributional` vector.")
      distributional::dist_bernoulli(stats::plogis(unname(theta[, 1])))
    }
  )
}

quote_labels <- function(x) paste0("\"", x, "\"", collapse = ", ")

bernoulli_check_y <- function(y, call = rlang::caller_env(), levels = NULL) {
  validation <- !is.null(levels)
  ok_type <- is.factor(y) || is.logical(y) ||
    (is.numeric(y) && !is.object(y)) || (validation && is.character(y))
  if (!ok_type) {
    ngb_abort(c("`y` must be a factor, a logical vector or a numeric 0/1 vector.",
                supplied_bullet(y)),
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
  if (is.numeric(y)) {
    if (any(is.infinite(y))) {
      ngb_abort(c("`y` must be finite.",
                  x = sprintf("You supplied %d infinite value%s.",
                              sum(is.infinite(y)),
                              if (sum(is.infinite(y)) == 1L) "" else "s")),
                reason = "bad_response", call = call)
    }
    off <- !(y %in% c(0, 1))
    if (any(off)) {
      ngb_abort(c("A numeric `y` must contain only 0 and 1 for the bernoulli distribution.",
                  x = sprintf("You supplied %d other value%s (first: %s).",
                              sum(off), if (sum(off) == 1L) "" else "s",
                              format(y[off][[1L]], digits = 15)),
                  i = "Use a factor with two levels to name the classes."),
                reason = "bad_response", call = call)
    }
  }
  labels <- if (is.numeric(y)) as.character(as.integer(y)) else as.character(y)
  if (!validation) {
    levels <- if (is.factor(y)) base::levels(y)
              else if (is.logical(y)) c("FALSE", "TRUE")
              else c("0", "1")
    present <- unique(labels)
    if (length(levels) > 2L) {
      unused <- setdiff(levels, present)
      ngb_abort(c("`y` must have exactly two classes for the bernoulli distribution.",
                  x = sprintf("You supplied a factor with %d levels: %s.",
                              length(levels), quote_labels(levels)),
                  if (length(unused) > 0L) {
                    c(i = sprintf("Unused level%s: %s. Drop %s with `droplevels()`.",
                                  if (length(unused) == 1L) "" else "s",
                                  quote_labels(unused),
                                  if (length(unused) == 1L) "it" else "them"))
                  }),
                reason = "bad_response", call = call)
    }
    if (length(present) < 2L) {
      ngb_abort(c("`y` must have exactly two classes for the bernoulli distribution.",
                  x = sprintf("Only one class is present: %s.", quote_labels(present))),
                reason = "bad_response", call = call)
    }
  } else {
    unseen <- setdiff(unique(labels), levels)
    if (length(unseen) > 0L) {
      ngb_abort(c("The validation response has classes that were not seen in training.",
                  x = sprintf("Unseen: %s.", quote_labels(unseen)),
                  i = sprintf("Training classes: %s.", quote_labels(levels))),
                reason = "bad_response", call = call)
    }
  }
  out <- as.numeric(match(labels, levels) - 1L)
  attr(out, "y_levels") <- levels
  out
}
