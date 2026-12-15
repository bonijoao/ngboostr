#' Internal argument checkers.
#'
#' Every checker returns its input invisibly on success and otherwise signals
#' an error built by `ngb_abort()`. Errors carry two classes:
#' `ngboostr_error_<reason>` and the parent `ngboostr_error`. Reasons in use:
#'
#' * `bad_number`     -- not a single number, or outside the allowed range
#' * `bad_count`      -- not a single whole number >= `min`
#' * `bad_proportion` -- not a single number in (0, 1]
#' * `bad_flag`       -- not a single `TRUE` or `FALSE`
#' * `bad_choice`     -- not one of the allowed strings
#' * `bad_data`       -- not a data frame
#'
#' Messages say which argument failed (headline), what was expected (headline)
#' and what was supplied (`x` bullet). All checkers take
#' `call = rlang::caller_env()` so the error points at the user-facing function.
#'
#' @noRd
NULL

ngb_abort <- function(message, reason, ..., call = rlang::caller_env()) {
  rlang::abort(
    message,
    class = c(paste0("ngboostr_error_", reason), "ngboostr_error"),
    ...,
    call = call
  )
}

ngb_warn <- function(message, reason, ...) {
  rlang::warn(
    message,
    class = c(paste0("ngboostr_warning_", reason), "ngboostr_warning"),
    ...
  )
}

# Short description of a supplied value, for `x` bullets.
describe_supplied <- function(x) {
  if (is.null(x)) {
    return("`NULL`")
  }
  if (is.data.frame(x)) {
    return(sprintf("a data frame with %d rows and %d columns", nrow(x), ncol(x)))
  }
  if (is.matrix(x)) {
    return(sprintf("a matrix with %d rows and %d columns",
                   nrow(x), ncol(x)))
  }
  if (is.factor(x)) {
    lv <- utils::head(levels(x), 5L)
    return(sprintf("a factor of length %d with levels %s%s", length(x),
                   paste0("\"", lv, "\"", collapse = ", "),
                   if (nlevels(x) > 5L) ", ..." else ""))
  }
  if (is.atomic(x) && length(x) == 1L) {
    if (is.na(x)) {
      return(sprintf("`%s`", format(x, digits = 15)))
    }
    if (is.character(x)) {
      s <- encodeString(x)
      if (nchar(s) > 40) s <- paste0(substr(s, 1, 37), "...")
      return(sprintf("\"%s\"", s))
    }
    return(sprintf("`%s`", format(x, digits = 15)))
  }
  if (is.atomic(x)) {
    return(sprintf("%s vector of length %d", with_article(typeof(x)), length(x)))
  }
  sprintf("%s of length %d", with_article(typeof(x)), length(x))
}

# "an integer", "a double": the article follows the first letter of the word.
with_article <- function(word) {
  paste(if (grepl("^[aeiou]", word)) "an" else "a", word)
}

supplied_bullet <- function(x) {
  c(x = paste0("You supplied ", describe_supplied(x), "."))
}

is_single_number <- function(x) {
  # `is.object()` excludes classed doubles, e.g. structure(1, class = "foo")
  is.numeric(x) && length(x) == 1L && !is.na(x) && !is.object(x)
}

fmt_limit <- function(v) format(v, scientific = FALSE, trim = TRUE)

range_text <- function(min, max, include_min, include_max) {
  lo <- if (is.finite(min)) {
    paste0(if (include_min) "[" else "(", fmt_limit(min))
  } else {
    "(-Inf"
  }
  hi <- if (is.finite(max)) {
    paste0(fmt_limit(max), if (include_max) "]" else ")")
  } else {
    "Inf)"
  }
  paste0(lo, ", ", hi)
}

check_number <- function(x, arg, min = -Inf, max = Inf,
                         include_min = TRUE, include_max = TRUE,
                         call = rlang::caller_env()) {
  ok <- is_single_number(x)
  if (ok) {
    above <- if (include_min) x >= min else x > min
    below <- if (include_max) x <= max else x < max
    ok <- above && below
  }
  if (!ok) {
    bounded <- is.finite(min) || is.finite(max)
    expected <- if (bounded) {
      sprintf("`%s` must be a single number in %s.", arg,
              range_text(min, max, include_min, include_max))
    } else {
      sprintf("`%s` must be a single number.", arg)
    }
    ngb_abort(c(expected, supplied_bullet(x)), reason = "bad_number", call = call)
  }
  invisible(x)
}

check_count <- function(x, arg, min = 1L, call = rlang::caller_env()) {
  ok <- is_single_number(x) && is.finite(x) && x == round(x) && x >= min
  if (!ok) {
    ngb_abort(
      c(sprintf("`%s` must be a single whole number >= %s.", arg, fmt_limit(min)),
        supplied_bullet(x)),
      reason = "bad_count", call = call
    )
  }
  invisible(x)
}

check_proportion <- function(x, arg, call = rlang::caller_env()) {
  ok <- is_single_number(x) && x > 0 && x <= 1
  if (!ok) {
    ngb_abort(
      c(sprintf("`%s` must be a single number in (0, 1].", arg),
        supplied_bullet(x)),
      reason = "bad_proportion", call = call
    )
  }
  invisible(x)
}

check_flag <- function(x, arg, call = rlang::caller_env()) {
  if (!(is.logical(x) && length(x) == 1L && !is.na(x))) {
    ngb_abort(
      c(sprintf("`%s` must be a single `TRUE` or `FALSE`.", arg),
        supplied_bullet(x)),
      reason = "bad_flag", call = call
    )
  }
  invisible(x)
}

check_choice <- function(x, choices, arg, call = rlang::caller_env()) {
  if (!(is.character(x) && length(x) == 1L && !is.na(x) && x %in% choices)) {
    msg <- c(
      sprintf("`%s` must be one of %s.", arg,
              paste0("\"", choices, "\"", collapse = ", ")),
      supplied_bullet(x)
    )
    if (is.character(x) && length(x) == 1L && !is.na(x)) {
      dist <- drop(utils::adist(x, choices, ignore.case = TRUE))
      best <- which.min(dist)
      if (dist[[best]] <= max(1, floor(nchar(x) / 3)) && dist[[best]] < nchar(x)) {
        msg <- c(msg, i = sprintf("Did you mean \"%s\"?", choices[[best]]))
      }
    }
    ngb_abort(msg, reason = "bad_choice", call = call)
  }
  invisible(x)
}

check_data_frame <- function(x, arg, call = rlang::caller_env()) {
  if (!is.data.frame(x)) {
    ngb_abort(
      c(sprintf("`%s` must be a data frame or tibble.", arg),
        supplied_bullet(x)),
      reason = "bad_data", call = call
    )
  }
  invisible(x)
}

# `n_iter` must be a whole number from 0 to the number of iterations fitted.
# Shared by `predict.ngboostr()` and `ngboostr_importance()`.
ngb_check_n_iter <- function(n_iter, object, call = rlang::caller_env()) {
  n_max <- length(object$models)
  check_count(n_iter, "n_iter", min = 0L, call = call)
  if (n_iter > n_max) {
    ngb_abort(c("`n_iter` must not exceed the number of iterations in the fit.",
                x = sprintf("You supplied %s, but `object` has %d iteration%s.",
                            format(n_iter), n_max, if (n_max == 1L) "" else "s"),
                i = sprintf("Use a value of at most %d.", n_max)),
              reason = "bad_n_iter", call = call)
  }
  invisible(n_iter)
}
