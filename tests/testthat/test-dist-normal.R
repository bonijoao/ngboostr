test_that("normal d_score matches finite differences", {
  d <- ngb_get_dist("normal"); th <- cbind(loc = c(0, 1.5), log_scale = c(0, -0.3)); y <- c(0.4, 2)
  expect_equal(d$d_score(th, y), numgrad(function(t) d$score(t, y), th), tolerance = 1e-6)
})

test_that("normal metric equals E[grad grad^T] (Monte Carlo)", {
  d <- ngb_get_dist("normal"); th <- cbind(loc = 1, log_scale = log(2))
  set.seed(1); ys <- rnorm(2e5, 1, 2); g <- d$d_score(th[rep(1, 2e5), , drop = FALSE], ys)
  expect_equal(crossprod(g) / 2e5, d$metric(th)[, , 1], tolerance = 0.02)
})

test_that("natural gradient for normal is ( -(y-mu), (1-z^2)/2 )", {
  d <- ngb_get_dist("normal"); th <- cbind(loc = 0, log_scale = log(2)); y <- 3
  expect_equal(unname(ngb_score(d, th, y)[1, ]), c(-3, (1 - 9/4) / 2))
})

test_that("normal init is marginal MLE", {
  expect_equal(ngb_get_dist("normal")$init(c(1, 2, 3)), c(2, log(sqrt(2/3))))
})

test_that("normal score, link_inv, mean and quantile are correct", {
  d <- ngb_get_dist("normal")
  th <- cbind(loc = c(0, 1.5), log_scale = c(0, -0.3)); y <- c(0.4, 2)
  expect_equal(d$score(th, y), -dnorm(y, th[, 1], exp(th[, 2]), log = TRUE))
  nat <- d$link_inv(th)
  expect_s3_class(nat, "data.frame")
  expect_named(nat, c("mean", "sd"))
  expect_equal(nat$sd, exp(th[, 2]))
  expect_equal(d$mean(th), th[, 1])
  expect_equal(d$quantile(th, 0.5), d$mean(th))
  for (p in c(0.05, 0.3, 0.9)) {
    expect_equal(d$quantile(th, p), qnorm(p, th[, 1], exp(th[, 2])))
  }
})

test_that("normal metric is flagged diagonal and has the right shape", {
  d <- ngb_get_dist("normal")
  th <- cbind(loc = c(0, 1), log_scale = c(0, log(2)))
  m <- d$metric(th)
  expect_equal(dim(m), c(2, 2, 2))
  expect_true(isTRUE(attr(m, "diagonal")))
  expect_equal(unname(m[, , 2]), diag(c(1 / 4, 2)))
})

test_that("normal score functions accept and ignore `...`", {
  d <- ngb_get_dist("normal"); th <- cbind(loc = 0, log_scale = 0)
  expect_equal(d$score(th, 1, censored = TRUE), d$score(th, 1))
  expect_equal(d$d_score(th, 1, censored = TRUE), d$d_score(th, 1))
  expect_equal(d$metric(th, censored = TRUE), d$metric(th))
})

test_that("normal check_y accepts valid responses and returns them", {
  d <- ngb_get_dist("normal")
  expect_equal(d$check_y(c(1, 2, 3)), c(1, 2, 3))
  expect_equal(d$check_y(1:5), 1:5)
})

test_that("normal check_y rejects bad responses with classed errors", {
  d <- ngb_get_dist("normal")
  expect_error(d$check_y(c("a", "b")), class = "ngboostr_error_bad_response")
  expect_error(d$check_y(NULL), class = "ngboostr_error_bad_response")
  expect_error(d$check_y(c(TRUE, FALSE)), class = "ngboostr_error_bad_response")
  expect_error(d$check_y(numeric(0)), class = "ngboostr_error_bad_response")
  expect_error(d$check_y(c(1, NA, NA, 2)), "2 missing", class = "ngboostr_error_bad_response")
  expect_error(d$check_y(c(1, Inf, 2)), "finite", class = "ngboostr_error_bad_response")
  expect_error(d$check_y(c(1, -Inf, 2)), class = "ngboostr_error_bad_response")
  expect_error(d$check_y(c(1, NaN, 2)), class = "ngboostr_error_bad_response")
  expect_error(d$check_y(c(3, 3, 3)), "constant", class = "ngboostr_error_bad_response")
  expect_error(d$check_y(5), "constant", class = "ngboostr_error_bad_response")
})

test_that("normal init is finite for any response that passes check_y", {
  d <- ngb_get_dist("normal")
  expect_true(all(is.finite(d$init(d$check_y(c(1e-10, 2e-10, 5e-10))))))
  expect_error(d$check_y(rep(2, 10)), "constant")
})

test_that("normal to_distributional builds a distributional vector", {
  skip_if_not_installed("distributional")
  d <- ngb_get_dist("normal")
  th <- cbind(loc = c(0, 1.5), log_scale = c(0, -0.3))
  dv <- d$to_distributional(th)
  expect_s3_class(dv, "distribution")
  expect_equal(length(dv), 2)
  expect_equal(mean(dv), th[, 1])
})
