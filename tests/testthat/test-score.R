normal_theta <- function() cbind(loc = c(0, 1, -2), log_scale = c(0, log(2), -0.5))

test_that("ngb_score natural = FALSE returns the ordinary gradient", {
  d <- ngb_get_dist("normal"); th <- normal_theta(); y <- c(0.3, 2, -1)
  expect_equal(ngb_score(d, th, y, natural = FALSE), d$d_score(th, y))
})

test_that("diagonal shortcut and general solve() agree", {
  d <- ngb_get_dist("normal"); th <- normal_theta(); y <- c(0.3, 2, -1)
  fast <- ngb_score(d, th, y)
  d2 <- d
  base_metric <- d$metric
  d2$metric <- function(theta, ...) {
    m <- base_metric(theta, ...)
    attr(m, "diagonal") <- NULL
    m
  }
  expect_null(attr(d2$metric(th), "diagonal"))
  expect_equal(ngb_score(d2, th, y), fast)
})

test_that("ngb_score handles a non-diagonal metric via solve()", {
  d <- ngb_get_dist("normal")
  d$metric <- function(theta, ...) {
    array(rep(c(2, 1, 1, 3), nrow(theta)), c(2, 2, nrow(theta)))
  }
  th <- normal_theta(); y <- c(0.3, 2, -1)
  g <- d$d_score(th, y)
  res <- ngb_score(d, th, y)
  for (i in 1:3) {
    expect_equal(unname(drop(matrix(c(2, 1, 1, 3), 2) %*% res[i, ])), unname(g[i, ]))
  }
})

test_that("ngb_score works for one row and for k = 1", {
  d <- ngb_get_dist("normal")
  one <- ngb_score(d, cbind(loc = 0, log_scale = 0), 1)
  expect_equal(dim(one), c(1, 2))
  d1 <- d
  d1$params <- "a"; d1$natural_names <- "a"
  d1$d_score <- function(theta, y, ...) matrix(y - theta[, 1], ncol = 1)
  d1$metric <- function(theta, ...) array(2, c(1, 1, nrow(theta)))
  res <- ngb_score(d1, cbind(a = c(0, 1)), c(2, 5))
  expect_equal(unname(res[, 1]), c(1, 2))
})

test_that("ngb_score validates its inputs with classed errors", {
  d <- ngb_get_dist("normal"); th <- normal_theta(); y <- c(0.3, 2, -1)
  expect_error(ngb_score("normal", th, y), class = "ngboostr_error_bad_dist")
  expect_error(ngb_score(list(), th, y), class = "ngboostr_error_bad_dist")
  expect_error(ngb_score(d, as.data.frame(th), y), class = "ngboostr_error_bad_theta")
  expect_error(ngb_score(d, c(0, 1), y), class = "ngboostr_error_bad_theta")
  expect_error(ngb_score(d, matrix("a", 3, 2), y), class = "ngboostr_error_bad_theta")
  expect_error(ngb_score(d, th[, 1, drop = FALSE], y), "2 columns",
               class = "ngboostr_error_bad_theta")
  expect_error(ngb_score(d, th, y[1:2]), class = "ngboostr_error_bad_response")
  expect_error(ngb_score(d, th, NULL), class = "ngboostr_error_bad_response")
  expect_error(ngb_score(d, th, y, natural = NA), class = "ngboostr_error_bad_flag")
  expect_error(ngb_score(d, th, y, natural = "yes"), class = "ngboostr_error_bad_flag")
  expect_error(ngb_score(d, th, y, natural = c(TRUE, FALSE)),
               class = "ngboostr_error_bad_flag")
})

test_that("ngb_score error message is stable", {
  d <- ngb_get_dist("normal")
  expect_snapshot(ngb_score(d, cbind(loc = 1), 1), error = TRUE)
})
