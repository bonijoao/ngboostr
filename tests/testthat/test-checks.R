test_that("ngb_abort() builds classed errors", {
  e <- rlang::catch_cnd(ngb_abort("boom", reason = "custom"), classes = "error")
  expect_s3_class(e, "ngboostr_error_custom")
  expect_s3_class(e, "ngboostr_error")
  expect_identical(conditionMessage(e), "boom")
})

test_that("ngb_warn() builds classed warnings", {
  expect_warning(ngb_warn("careful", reason = "custom"),
                 class = "ngboostr_warning_custom")
  expect_warning(ngb_warn("careful", reason = "custom"),
                 class = "ngboostr_warning")
})

test_that("check_number() accepts valid values invisibly", {
  expect_invisible(check_number(0.5, "x"))
  expect_identical(check_number(0.5, "x"), 0.5)
  expect_identical(check_number(3L, "x"), 3L)
  expect_no_error(check_number(-Inf, "x"))
  expect_no_error(check_number(5, "x", min = 0, max = 10))
})

test_that("check_number() rejects bad input", {
  expect_error(check_number(NA_real_, "x"), class = "ngboostr_error_bad_number")
  expect_error(check_number(NA, "x"), class = "ngboostr_error_bad_number")
  expect_error(check_number(NaN, "x"), class = "ngboostr_error_bad_number")
  expect_error(check_number(NULL, "x"), class = "ngboostr_error_bad_number")
  expect_error(check_number(c(1, 2), "x"), class = "ngboostr_error_bad_number")
  expect_error(check_number(numeric(0), "x"), class = "ngboostr_error_bad_number")
  expect_error(check_number("a", "x"), class = "ngboostr_error_bad_number")
  expect_error(check_number(TRUE, "x"), class = "ngboostr_error_bad_number")
  expect_error(check_number(list(1), "x"), class = "ngboostr_error_bad_number")
  expect_error(check_number(-1, "x", min = 0), class = "ngboostr_error_bad_number")
  expect_error(check_number(11, "x", max = 10), class = "ngboostr_error_bad_number")
})

test_that("check_number() honours inclusive/exclusive limits", {
  expect_no_error(check_number(0, "x", min = 0))
  expect_error(check_number(0, "x", min = 0, include_min = FALSE),
               class = "ngboostr_error_bad_number")
  expect_no_error(check_number(1, "x", max = 1))
  expect_error(check_number(1, "x", max = 1, include_max = FALSE),
               class = "ngboostr_error_bad_number")
  expect_no_error(check_number(1e-8, "x", min = 0, include_min = FALSE))
})

test_that("check_count() accepts whole numbers invisibly", {
  expect_invisible(check_count(5L, "n"))
  expect_identical(check_count(5, "n"), 5)
  expect_no_error(check_count(1, "n"))
  expect_no_error(check_count(0, "n", min = 0))
  expect_no_error(check_count(1e6, "n"))
})

test_that("check_count() rejects bad input", {
  expect_error(check_count(0, "n"), class = "ngboostr_error_bad_count")
  expect_error(check_count(-3, "n", min = 0), class = "ngboostr_error_bad_count")
  expect_error(check_count(2.5, "n"), class = "ngboostr_error_bad_count")
  expect_error(check_count(Inf, "n"), class = "ngboostr_error_bad_count")
  expect_error(check_count(NA_integer_, "n"), class = "ngboostr_error_bad_count")
  expect_error(check_count(NA, "n"), class = "ngboostr_error_bad_count")
  expect_error(check_count(NULL, "n"), class = "ngboostr_error_bad_count")
  expect_error(check_count(c(1L, 2L), "n"), class = "ngboostr_error_bad_count")
  expect_error(check_count("3", "n"), class = "ngboostr_error_bad_count")
  expect_error(check_count(TRUE, "n"), class = "ngboostr_error_bad_count")
})

test_that("check_proportion() accepts (0, 1] invisibly", {
  expect_invisible(check_proportion(0.5, "p"))
  expect_identical(check_proportion(1, "p"), 1)
  expect_no_error(check_proportion(1e-6, "p"))
})

test_that("check_proportion() rejects bad input", {
  expect_error(check_proportion(0, "p"), class = "ngboostr_error_bad_proportion")
  expect_error(check_proportion(1.0001, "p"), class = "ngboostr_error_bad_proportion")
  expect_error(check_proportion(-0.1, "p"), class = "ngboostr_error_bad_proportion")
  expect_error(check_proportion(NA_real_, "p"), class = "ngboostr_error_bad_proportion")
  expect_error(check_proportion(NULL, "p"), class = "ngboostr_error_bad_proportion")
  expect_error(check_proportion(c(0.1, 0.2), "p"), class = "ngboostr_error_bad_proportion")
  expect_error(check_proportion("0.5", "p"), class = "ngboostr_error_bad_proportion")
})

test_that("check_flag() accepts TRUE/FALSE invisibly", {
  expect_invisible(check_flag(TRUE, "f"))
  expect_identical(check_flag(FALSE, "f"), FALSE)
})

test_that("check_flag() rejects bad input", {
  expect_error(check_flag(NA, "f"), class = "ngboostr_error_bad_flag")
  expect_error(check_flag(NULL, "f"), class = "ngboostr_error_bad_flag")
  expect_error(check_flag(c(TRUE, FALSE), "f"), class = "ngboostr_error_bad_flag")
  expect_error(check_flag("TRUE", "f"), class = "ngboostr_error_bad_flag")
  expect_error(check_flag(1, "f"), class = "ngboostr_error_bad_flag")
})

test_that("check_choice() returns the matched choice invisibly", {
  ch <- c("normal", "poisson")
  expect_invisible(check_choice("normal", ch, "dist"))
  expect_identical(check_choice("poisson", ch, "dist"), "poisson")
})

test_that("check_choice() rejects bad input and suggests close matches", {
  ch <- c("normal", "poisson")
  expect_error(check_choice("gamma", ch, "dist"), class = "ngboostr_error_bad_choice")
  expect_error(check_choice(NA_character_, ch, "dist"), class = "ngboostr_error_bad_choice")
  expect_error(check_choice(NULL, ch, "dist"), class = "ngboostr_error_bad_choice")
  expect_error(check_choice(c("normal", "poisson"), ch, "dist"),
               class = "ngboostr_error_bad_choice")
  expect_error(check_choice(1, ch, "dist"), class = "ngboostr_error_bad_choice")

  e <- rlang::catch_cnd(check_choice("nromal", ch, "dist"), classes = "error")
  expect_s3_class(e, "ngboostr_error_bad_choice")
  expect_match(paste(conditionMessage(e), collapse = "\n"),
               "Did you mean \"normal\"?", fixed = TRUE)

  e2 <- rlang::catch_cnd(check_choice("zzzzzzzz", ch, "dist"), classes = "error")
  expect_no_match(paste(conditionMessage(e2), collapse = "\n"), "Did you mean")
})

test_that("check_data_frame() accepts data frames invisibly", {
  df <- data.frame(a = 1:3, b = c("x", "y", "z"))
  expect_invisible(check_data_frame(df, "data"))
  expect_identical(check_data_frame(df, "data"), df)
  expect_no_error(check_data_frame(df[1, , drop = FALSE], "data"))
  expect_no_error(check_data_frame(df[, 1, drop = FALSE], "data"))
})

test_that("check_data_frame() accepts tibble-like objects", {
  tbl <- structure(list(a = 1:3), class = c("tbl_df", "tbl", "data.frame"),
                   row.names = c(NA, -3L))
  expect_no_error(check_data_frame(tbl, "data"))
})

test_that("check_data_frame() rejects non data frames", {
  expect_error(check_data_frame(matrix(1:4, 2), "data"), class = "ngboostr_error_bad_data")
  expect_error(check_data_frame(1:3, "data"), class = "ngboostr_error_bad_data")
  expect_error(check_data_frame(NULL, "data"), class = "ngboostr_error_bad_data")
  expect_error(check_data_frame(list(a = 1), "data"), class = "ngboostr_error_bad_data")
  expect_error(check_data_frame("df", "data"), class = "ngboostr_error_bad_data")
})

test_that("errors point at the user-facing function", {
  f <- function(x) check_flag(x, "x")
  expect_identical(rlang::catch_cnd(f(NA), classes = "error")$call, quote(f(NA)))
  g <- function(x) check_number(x, "x")
  expect_identical(rlang::catch_cnd(g("a"), classes = "error")$call, quote(g("a")))
  h <- function(x) check_choice(x, c("a", "b"), "x")
  expect_identical(rlang::catch_cnd(h("z"), classes = "error")$call, quote(h("z")))
})

test_that("error messages are informative", {
  expect_snapshot(check_number(-0.1, "learning_rate", min = 0, include_min = FALSE,
                               max = 1), error = TRUE)
  expect_snapshot(check_choice("nromal", c("normal", "poisson"), "dist"), error = TRUE)
  expect_snapshot(check_data_frame(matrix(1:4, 2), "data"), error = TRUE)
})

test_that("supplied near-miss numbers are not rounded onto the boundary", {
  e <- rlang::catch_cnd(check_proportion(1 + 1e-9, "p"), classes = "error")
  expect_no_match(conditionMessage(e), "supplied `1`", fixed = TRUE)
  e <- rlang::catch_cnd(check_count(2 + 1e-7, "n"), classes = "error")
  expect_no_match(conditionMessage(e), "supplied `2`", fixed = TRUE)
  expect_equal(describe_supplied(-0.1), "`-0.1`")
  expect_equal(describe_supplied(0.5), "`0.5`")
})

test_that("check_number() rejects infinite values against finite limits", {
  expect_error(check_number(Inf, "x", max = 10), class = "ngboostr_error_bad_number")
  expect_error(check_number(-Inf, "x", min = 0), class = "ngboostr_error_bad_number")
})

test_that("check_number() rejects classed doubles", {
  expect_error(check_number(structure(1, class = "foo"), "x"),
               class = "ngboostr_error_bad_number")
  expect_error(check_number(Sys.Date(), "x"), class = "ngboostr_error_bad_number")
})

test_that("ngb_abort() passes extra fields to the condition", {
  e <- rlang::catch_cnd(ngb_abort("m", "x", foo = 1), classes = "error")
  expect_identical(e$foo, 1)
})

test_that("short unrelated strings get no suggestion", {
  e <- rlang::catch_cnd(check_choice("ab", c("normal", "poisson"), "dist"),
                        classes = "error")
  expect_no_match(conditionMessage(e), "Did you mean")
})

test_that("long and multi-line strings are echoed safely", {
  long <- strrep("a", 100)
  expect_equal(describe_supplied(long), paste0("\"", strrep("a", 37), "...\""))
  expect_equal(describe_supplied("a\nb"), "\"a\\nb\"")
})

test_that("error messages name the argument, expectation and supplied value", {
  e <- rlang::catch_cnd(check_flag(NA, "verbose"), classes = "error")
  expect_match(conditionMessage(e), "`verbose` must be a single `TRUE` or `FALSE`.", fixed = TRUE)
  expect_match(conditionMessage(e), "You supplied `NA`.", fixed = TRUE)
  e <- rlang::catch_cnd(check_count(2.5, "n_estimators"), classes = "error")
  expect_match(conditionMessage(e), "`n_estimators` must be a single whole number >= 1.", fixed = TRUE)
  expect_match(conditionMessage(e), "You supplied `2.5`.", fixed = TRUE)
  e <- rlang::catch_cnd(check_proportion(1.5, "minibatch_frac"), classes = "error")
  expect_match(conditionMessage(e), "`minibatch_frac` must be a single number in (0, 1].", fixed = TRUE)
  expect_match(conditionMessage(e), "You supplied `1.5`.", fixed = TRUE)
})

test_that("describe_supplied() uses the right article", {
  expect_equal(describe_supplied(1:3), "an integer vector of length 3")
  expect_equal(describe_supplied(c(1, 2)), "a double vector of length 2")
  expect_equal(describe_supplied(c(TRUE, NA)), "a logical vector of length 2")
  expect_equal(describe_supplied(list(1, 2)), "a list of length 2")
  expect_equal(describe_supplied(new.env()), "an environment of length 0")
})

test_that("factors are described as factors", {
  expect_equal(describe_supplied(factor(c("a", "b", "a"))),
               "a factor of length 3 with levels \"a\", \"b\"")
})
