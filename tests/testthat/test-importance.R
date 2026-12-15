# ---- helpers ------------------------------------------------------------------
itoy <- function(n = 150, seed = 4) {
  set.seed(seed)
  d <- data.frame(x = runif(n), noise = rnorm(n), g = factor(sample(c("a", "b"), n, TRUE)))
  d$y <- rnorm(n, 3 * d$x + (d$g == "b"), 0.3)
  d
}
ifit <- function(n_estimators = 15, ...) {
  ngboost(y ~ x + noise + g, itoy(), n_estimators = n_estimators,
          learning_rate = 0.1, ...)
}

test_that("importance is a tibble that sums to 1 within each parameter", {
  imp <- ngboostr_importance(ifit())
  expect_s3_class(imp, "tbl_df")
  expect_named(imp, c("parameter", "variable", "importance"))
  expect_equal(imp$parameter, rep(c("loc", "log_scale"), each = 3))
  expect_equal(imp$variable, rep(c("x", "noise", "g"), 2))
  expect_equal(tapply(imp$importance, imp$parameter, sum)[["loc"]], 1)
  expect_equal(tapply(imp$importance, imp$parameter, sum)[["log_scale"]], 1)
  expect_true(all(imp$importance >= 0))
})

test_that("the real predictor outweighs pure noise for the mean", {
  imp <- ngboostr_importance(ifit())
  loc <- imp[imp$parameter == "loc", ]
  expect_gt(loc$importance[loc$variable == "x"], loc$importance[loc$variable == "noise"])
})

test_that("a variable that is never split on gets importance 0", {
  d <- itoy()
  d$const <- 1
  fit <- ngboost(y ~ x + const, d, n_estimators = 5, learning_rate = 0.1)
  imp <- ngboostr_importance(fit)
  expect_equal(imp$importance[imp$variable == "const"], c(0, 0))
  expect_equal(imp$importance[imp$variable == "x"], c(1, 1))
})

test_that("n_iter limits the iterations summed", {
  fit <- ifit()
  a <- ngboostr_importance(fit, n_iter = 1)
  b <- ngboostr_importance(fit, n_iter = 15L)
  expect_false(isTRUE(all.equal(a$importance, b$importance)))
  expect_equal(ngboostr_importance(fit), ngboostr_importance(fit, n_iter = fit$best_iter))
})

test_that("n_iter = 0 and a fit with no iterations give all-zero importance", {
  fit <- ifit()
  imp0 <- ngboostr_importance(fit, n_iter = 0)
  expect_equal(imp0$importance, rep(0, 6))
  expect_warning(empty <- ngboost(y ~ x, itoy(), n_estimators = 20, tol = 1e6),
                 class = "ngboostr_warning_no_iterations")
  expect_length(empty$models, 0)
  imp <- ngboostr_importance(empty)
  expect_equal(imp$importance, rep(0, 2))
  expect_false(anyNA(imp$importance))
})

test_that("importance works for all four distributions", {
  set.seed(8)
  n <- 80
  d <- data.frame(x = runif(n), z = rnorm(n))
  y_pos <- exp(rnorm(n, d$x, 0.3))
  y_cnt <- rpois(n, exp(d$x))
  y_bin <- factor(ifelse(d$x + rnorm(n, 0, 0.3) > 0.5, "yes", "no"))
  ys <- list(normal = d$x + rnorm(n), lognormal = y_pos, poisson = y_cnt,
             bernoulli = y_bin)
  for (nm in names(ys)) {
    dd <- cbind(d, y = ys[[nm]])
    fit <- ngboost(y ~ x + z, dd, dist = nm, n_estimators = 6, learning_rate = 0.1)
    imp <- ngboostr_importance(fit)
    k <- ngb_get_dist(nm)$params
    expect_equal(imp$parameter, rep(k, each = 2), info = nm)
    sums <- tapply(imp$importance, imp$parameter, sum)
    expect_equal(as.numeric(sums[k]), rep(1, length(k)), info = nm)
  }
})

test_that("minibatch_frac and col_sample fit and reduce the training loss", {
  set.seed(1)
  fit <- ifit(minibatch_frac = 0.5, col_sample = 0.5)
  expect_lt(fit$train_loss[length(fit$train_loss)], fit$train_loss[1])
  imp <- ngboostr_importance(fit)
  expect_equal(nrow(imp), 6)
})

test_that("importance rejects wrong input", {
  fit <- ifit()
  expect_error(ngboostr_importance(list(1)), class = "ngboostr_error_bad_object")
  expect_error(ngboostr_importance(NULL), class = "ngboostr_error_bad_object")
  expect_error(ngboostr_importance(fit, n_iter = 16), class = "ngboostr_error_bad_n_iter")
  expect_error(ngboostr_importance(fit, n_iter = -1), class = "ngboostr_error_bad_count")
  expect_error(ngboostr_importance(fit, n_iter = 1.5), class = "ngboostr_error_bad_count")
  expect_error(ngboostr_importance(fit, n_iter = "3"), class = "ngboostr_error_bad_count")
  expect_error(ngboostr_importance(fit, n_iter = NA), class = "ngboostr_error_bad_count")
  expect_error(ngboostr_importance(fit, n_iter = c(1, 2)), class = "ngboostr_error_bad_count")
})

test_that("importance error messages", {
  fit <- ifit()
  expect_snapshot(ngboostr_importance(list(1)), error = TRUE)
  expect_snapshot(ngboostr_importance(fit, n_iter = 16), error = TRUE)
})

test_that("expression terms and factors appear for every parameter with col_sample", {
  set.seed(31)
  n <- 120
  d <- data.frame(x = runif(n), k = sample(1:3, n, TRUE),
                  g = factor(sample(c("a", "b", "c"), n, TRUE)))
  d$y <- rnorm(n, d$x + (d$g == "b") + 0.8 * (d$k == 3), 0.3)
  fit <- ngboost(y ~ x + factor(k) + g, d, n_estimators = 10,
                 learning_rate = 0.1, col_sample = 0.5)
  expect_true("factor(k)" %in% fit$predictors)
  imp <- ngboostr_importance(fit)
  params <- ngb_get_dist("normal")$params
  for (p in params) {
    sub <- imp[imp$parameter == p, ]
    expect_setequal(sub$variable, fit$predictors)
    total <- sum(sub$importance)
    expect_true(isTRUE(all.equal(total, 1)) || total == 0)
  }
  loc <- imp[imp$parameter == params[[1L]], ]
  for (v in c("x", "factor(k)", "g")) {
    expect_gt(loc$importance[loc$variable == v], 0)
  }
  expect_false(anyNA(imp$importance))
  expect_true(all(is.finite(imp$importance)))
})
