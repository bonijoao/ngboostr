valid_dist_args <- function() {
  list(
    name = "toy", params = c("a", "b"), natural_names = c("m", "s"),
    init = function(y) c(0, 0), link_inv = function(theta) as.data.frame(theta),
    score = function(theta, y, ...) y, d_score = function(theta, y, ...) theta,
    metric = function(theta, ...) array(1, c(2, 2, nrow(theta))),
    mean = function(theta) theta[, 1], quantile = function(theta, p) theta[, 1],
    check_y = function(y) y, to_distributional = function(theta) NULL
  )
}

test_that("new_ngb_dist builds an ngb_dist with all fields", {
  d <- do.call(new_ngb_dist, valid_dist_args())
  expect_s3_class(d, "ngb_dist")
  expect_true(all(c("name", "params", "natural_names", "init", "link_inv", "score",
                    "d_score", "metric", "mean", "quantile", "check_y",
                    "to_distributional") %in% names(d)))
})

test_that("new_ngb_dist rejects bad inputs with classed errors", {
  bad <- function(...) {
    args <- utils::modifyList(valid_dist_args(), list(...))
    do.call(new_ngb_dist, args)
  }
  expect_error(bad(name = 1), class = "ngboostr_error_bad_dist")
  expect_error(bad(name = c("a", "b")), class = "ngboostr_error_bad_dist")
  expect_error(bad(name = NA_character_), class = "ngboostr_error_bad_dist")
  expect_error(bad(params = 1:2), class = "ngboostr_error_bad_dist")
  expect_error(bad(natural_names = 1:2), class = "ngboostr_error_bad_dist")
  expect_error(bad(params = character(0), natural_names = character(0)),
               class = "ngboostr_error_bad_dist")
  expect_error(bad(params = c("a", "b", "c")), "same length",
               class = "ngboostr_error_bad_dist")
  expect_error(bad(init = 1), "init", class = "ngboostr_error_bad_dist")
  expect_error(bad(link_inv = "x"), "link_inv", class = "ngboostr_error_bad_dist")
  expect_error(bad(score = "x"), "score", class = "ngboostr_error_bad_dist")
  expect_error(bad(d_score = 1), "d_score", class = "ngboostr_error_bad_dist")
  expect_error(bad(metric = 1), "metric", class = "ngboostr_error_bad_dist")
  expect_error(bad(mean = 1), "mean", class = "ngboostr_error_bad_dist")
  expect_error(bad(quantile = 1), "quantile", class = "ngboostr_error_bad_dist")
  expect_error(bad(check_y = 1), "check_y", class = "ngboostr_error_bad_dist")
  expect_error(bad(to_distributional = 1), "to_distributional",
               class = "ngboostr_error_bad_dist")
})

test_that("ngb_get_dist returns registered distributions", {
  d <- ngb_get_dist("normal")
  expect_s3_class(d, "ngb_dist")
  expect_equal(d$name, "normal")
  expect_equal(d$params, c("loc", "log_scale"))
  expect_equal(d$natural_names, c("mean", "sd"))
})

test_that("ngb_get_dist rejects unknown and malformed names", {
  expect_error(ngb_get_dist("gumbel"), "normal", class = "ngboostr_error_bad_choice")
  expect_error(ngb_get_dist("nromal"), "Did you mean \"normal\"", class = "ngboostr_error_bad_choice")
  expect_error(ngb_get_dist(NULL), class = "ngboostr_error_bad_choice")
  expect_error(ngb_get_dist(NA_character_), class = "ngboostr_error_bad_choice")
  expect_error(ngb_get_dist(c("normal", "normal")), class = "ngboostr_error_bad_choice")
  expect_error(ngb_get_dist(2), class = "ngboostr_error_bad_choice")
})

test_that("ngb_get_dist error message is stable", {
  expect_snapshot(ngb_get_dist("nromal"), error = TRUE)
})
