test_that("lognormal is registered", {
  d <- ngb_get_dist("lognormal")
  expect_s3_class(d, "ngb_dist")
  expect_equal(d$params, c("loc", "log_scale"))
  expect_equal(d$natural_names, c("meanlog", "sdlog"))
})

test_that("lognormal d_score matches finite differences", {
  d <- ngb_get_dist("lognormal")
  th <- cbind(loc = c(0, 1.5), log_scale = c(0, -0.3)); y <- c(0.4, 7)
  expect_equal(d$d_score(th, y), numgrad(function(t) d$score(t, y), th),
               tolerance = 1e-6)
})

test_that("lognormal metric equals E[grad grad^T] (Monte Carlo)", {
  d <- ngb_get_dist("lognormal"); th <- cbind(loc = 1, log_scale = log(2))
  set.seed(1); ys <- rlnorm(2e5, 1, 2)
  g <- d$d_score(th[rep(1, 2e5), , drop = FALSE], ys)
  expect_equal(crossprod(g) / 2e5, d$metric(th)[, , 1], tolerance = 0.03)
})

test_that("lognormal score, link_inv, mean and quantile are correct", {
  d <- ngb_get_dist("lognormal")
  th <- cbind(loc = c(0, 1.5), log_scale = c(0, -0.3)); y <- c(0.4, 7)
  expect_equal(d$score(th, y), -dlnorm(y, th[, 1], exp(th[, 2]), log = TRUE))
  nat <- d$link_inv(th)
  expect_named(nat, c("meanlog", "sdlog"))
  expect_equal(nat$sdlog, exp(th[, 2]))
  expect_equal(d$mean(th), exp(th[, 1] + exp(2 * th[, 2]) / 2))
  for (p in c(0.05, 0.5, 0.9)) {
    expect_equal(d$quantile(th, p), qlnorm(p, th[, 1], exp(th[, 2])))
  }
})

test_that("lognormal metric is diagonal with dimnames like normal", {
  d <- ngb_get_dist("lognormal")
  th <- cbind(loc = c(0, 1), log_scale = c(0, log(2)))
  m <- d$metric(th)
  expect_equal(dim(m), c(2, 2, 2))
  expect_true(isTRUE(attr(m, "diagonal")))
  expect_equal(dimnames(m), dimnames(ngb_get_dist("normal")$metric(th)))
  expect_equal(unname(m[, , 2]), diag(c(1 / 4, 2)))
})

test_that("lognormal init is the normal MLE of log y", {
  d <- ngb_get_dist("lognormal")
  expect_equal(d$init(exp(c(1, 2, 3))), c(2, log(sqrt(2 / 3))))
})

test_that("lognormal check_y accepts positive responses and returns them", {
  d <- ngb_get_dist("lognormal")
  expect_equal(d$check_y(c(0.5, 2, 3)), c(0.5, 2, 3))
  expect_equal(d$check_y(1:5), 1:5)
})

test_that("lognormal check_y rejects bad responses with classed errors", {
  d <- ngb_get_dist("lognormal")
  bad <- "ngboostr_error_bad_response"
  expect_error(d$check_y(c(1, 0, 2)), "positive", class = bad)
  expect_error(d$check_y(c(1, -2, 2)), "positive", class = bad)
  expect_error(d$check_y(c("a", "b")), class = bad)
  expect_error(d$check_y(NULL), class = bad)
  expect_error(d$check_y(c(TRUE, FALSE)), class = bad)
  expect_error(d$check_y(numeric(0)), class = bad)
  expect_error(d$check_y(c(1, NA, 2)), "missing", class = bad)
  expect_error(d$check_y(c(1, Inf, 2)), "finite", class = bad)
  expect_error(d$check_y(c(1, NaN, 2)), class = bad)
  expect_error(d$check_y(c(3, 3, 3)), "constant", class = bad)
})

test_that("lognormal error messages are stable", {
  d <- ngb_get_dist("lognormal")
  expect_snapshot(d$check_y(c(1, 0, -2, 3)), error = TRUE)
  expect_snapshot(d$check_y(c(2, 2, 2)), error = TRUE)
})

test_that("lognormal to_distributional builds a distributional vector", {
  skip_if_not_installed("distributional")
  d <- ngb_get_dist("lognormal")
  th <- cbind(loc = c(0, 1.5), log_scale = c(0, -0.3))
  dv <- d$to_distributional(th)
  expect_s3_class(dv, "distribution")
  expect_equal(length(dv), 2)
  expect_equal(mean(dv), d$mean(th))
})

test_that("lognormal end-to-end fit reduces the training loss", {
  set.seed(2)
  df <- data.frame(x = runif(150))
  df$y <- exp(1 + 2 * df$x + rnorm(150, sd = 0.3))
  fit <- ngboost(y ~ x, data = df, dist = "lognormal", n_estimators = 40,
                 learning_rate = 0.1)
  expect_lt(fit$train_loss[length(fit$train_loss)], fit$train_loss[1])
  p <- predict(fit, df[1:5, ])
  expect_true(all(is.finite(p)) && all(p > 0))
})
