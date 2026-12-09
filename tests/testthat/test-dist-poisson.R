test_that("poisson is registered", {
  d <- ngb_get_dist("poisson")
  expect_s3_class(d, "ngb_dist")
  expect_equal(d$params, "log_rate")
  expect_equal(d$natural_names, "rate")
})

test_that("poisson d_score matches finite differences", {
  d <- ngb_get_dist("poisson")
  th <- cbind(log_rate = c(0, 1.5, -0.7)); y <- c(0, 3, 2)
  expect_equal(d$d_score(th, y), numgrad(function(t) d$score(t, y), th),
               tolerance = 1e-6)
})

test_that("poisson metric equals E[grad^2] (Monte Carlo)", {
  d <- ngb_get_dist("poisson"); th <- cbind(log_rate = log(3))
  set.seed(1); ys <- rpois(2e5, 3)
  g <- d$d_score(th[rep(1, 2e5), , drop = FALSE], ys)
  expect_equal(crossprod(g) / 2e5, d$metric(th)[, , 1], tolerance = 0.03,
               ignore_attr = TRUE)
})

test_that("poisson score, link_inv, mean and quantile are correct", {
  d <- ngb_get_dist("poisson")
  th <- cbind(log_rate = c(0, 1.5, -0.7)); y <- c(0, 3, 2)
  expect_equal(d$score(th, y), -dpois(y, exp(th[, 1]), log = TRUE))
  nat <- d$link_inv(th)
  expect_named(nat, "rate")
  expect_equal(nat$rate, exp(th[, 1]))
  expect_equal(d$mean(th), exp(th[, 1]))
  for (p in c(0.05, 0.5, 0.9)) {
    expect_equal(d$quantile(th, p), qpois(p, exp(th[, 1])))
  }
})

test_that("poisson metric is diagonal with dimnames like normal", {
  d <- ngb_get_dist("poisson")
  m <- d$metric(cbind(log_rate = c(0, log(2))))
  expect_equal(dim(m), c(1, 1, 2))
  expect_true(isTRUE(attr(m, "diagonal")))
  expect_equal(dimnames(m), list("log_rate", "log_rate", NULL))
  expect_equal(c(m), c(1, 2))
})

test_that("poisson natural gradient is 1 - y / rate", {
  d <- ngb_get_dist("poisson")
  expect_equal(unname(ngb_score(d, cbind(log_rate = log(2)), 5)[1, 1]), 1 - 5 / 2)
})

test_that("poisson init is the marginal MLE", {
  expect_equal(ngb_get_dist("poisson")$init(c(1, 2, 6)), log(3))
})

test_that("poisson check_y accepts counts and returns them", {
  d <- ngb_get_dist("poisson")
  expect_equal(d$check_y(c(0, 1, 5)), c(0, 1, 5))
  expect_equal(d$check_y(0:4), 0:4)
})

test_that("poisson check_y rejects bad responses with classed errors", {
  d <- ngb_get_dist("poisson")
  bad <- "ngboostr_error_bad_response"
  expect_error(d$check_y(c(1, 1.5, 2)), "non-negative integer", class = bad)
  expect_error(d$check_y(c(1, -1, 2)), "non-negative integer", class = bad)
  expect_error(d$check_y(c(0, 0, 0)), "positive mean", class = bad)
  expect_error(d$check_y(c("a", "b")), class = bad)
  expect_error(d$check_y(NULL), class = bad)
  expect_error(d$check_y(c(TRUE, FALSE)), class = bad)
  expect_error(d$check_y(numeric(0)), class = bad)
  expect_error(d$check_y(c(1, NA, 2)), "missing", class = bad)
  expect_error(d$check_y(c(1, Inf, 2)), "finite", class = bad)
  expect_error(d$check_y(c(1, NaN, 2)), class = bad)
})

test_that("poisson error messages are stable", {
  d <- ngb_get_dist("poisson")
  expect_snapshot(d$check_y(c(1, 1.5, -1, 2)), error = TRUE)
  expect_snapshot(d$check_y(c(0, 0, 0)), error = TRUE)
})

test_that("poisson to_distributional builds a distributional vector", {
  skip_if_not_installed("distributional")
  d <- ngb_get_dist("poisson")
  th <- cbind(log_rate = c(0, 1.5))
  dv <- d$to_distributional(th)
  expect_s3_class(dv, "distribution")
  expect_equal(mean(dv), exp(th[, 1]))
})

test_that("poisson end-to-end fit reduces the training loss", {
  set.seed(3)
  df <- data.frame(x = runif(150))
  df$y <- rpois(150, exp(0.5 + 1.5 * df$x))
  fit <- ngboost(y ~ x, data = df, dist = "poisson", n_estimators = 40,
                 learning_rate = 0.1)
  expect_lt(fit$train_loss[length(fit$train_loss)], fit$train_loss[1])
  expect_true(all(predict(fit, df[1:5, ]) > 0))
  q <- predict(fit, df[1:5, ], type = "quantile", probs = 0.5)
  expect_equal(q$.pred_q50, round(q$.pred_q50))
})

test_that("poisson validation data that is all zero is accepted", {
  set.seed(4)
  df <- data.frame(x = runif(60)); df$y <- rpois(60, 2)
  val <- data.frame(x = runif(5), y = 0)
  expect_no_error(ngboost(y ~ x, data = df, dist = "poisson", n_estimators = 5,
                          validation_data = val))
})
