# ---- helpers ------------------------------------------------------------------
ptoy <- function(n = 60, seed = 21) {
  set.seed(seed)
  d <- data.frame(x = runif(n), z = rnorm(n), g = factor(sample(c("a", "b"), n, TRUE)))
  d$y <- rnorm(n, d$x + (d$g == "b"), 0.3)
  d
}
pfit <- function(n_estimators = 8, ...) {
  ngboost(y ~ x + z + g, ptoy(), n_estimators = n_estimators,
          learning_rate = 0.1, ...)
}

# ---- valid outputs --------------------------------------------------------------
test_that("params has mean and positive sd; response equals the mean", {
  fit <- pfit(); nd <- ptoy(15, 5)
  p <- predict(fit, nd, type = "params")
  expect_s3_class(p, "tbl_df")
  expect_named(p, c("mean", "sd"))
  expect_equal(nrow(p), 15)
  expect_true(all(p$sd > 0))
  r <- predict(fit, nd)
  expect_type(r, "double")
  expect_equal(r, p$mean)
})

test_that("predictions reproduce the training fit and use best_iter by default", {
  d <- ptoy()
  fit <- pfit()
  theta <- matrix(fit$init, nrow(d), 2, byrow = TRUE)
  tl <- ngb_tree_learner()
  for (m in seq_along(fit$models)) {
    mod <- fit$models[[m]]
    pr <- sapply(mod$learners, function(l) tl$predict(l, d[, mod$cols, drop = FALSE]))
    theta <- theta - fit$learning_rate * fit$scalings[[m]] * pr
  }
  expect_equal(predict(fit, d), theta[, 1])
  expect_equal(predict(fit, d, type = "params")$sd, exp(theta[, 2]))
  expect_equal(predict(fit, d, n_iter = 3), predict(fit, d, n_iter = 3L))
  expect_false(isTRUE(all.equal(predict(fit, d, n_iter = 3), predict(fit, d))))
})

test_that("n_iter = 0 returns the initial parameters for every row", {
  fit <- pfit(); nd <- ptoy(7, 6)
  p <- predict(fit, nd, type = "params", n_iter = 0)
  expect_equal(p$mean, rep(fit$init[1], 7))
  expect_equal(p$sd, rep(exp(fit$init[2]), 7))
})

test_that("a fit with no iterations predicts the initial parameters", {
  d <- ptoy()
  expect_warning(fit <- ngboost(y ~ x, d, n_estimators = 20, tol = 1e6),
                 class = "ngboostr_warning_no_iterations")
  expect_length(fit$models, 0)
  expect_equal(fit$best_iter, 0L)
  expect_equal(predict(fit, d[1:4, ]), rep(fit$init[1], 4))
  expect_error(predict(fit, d, n_iter = 1), class = "ngboostr_error_bad_n_iter")
})

test_that("quantile columns are named from probs; 0.5 equals the mean", {
  fit <- pfit(); nd <- ptoy(10, 7)
  q <- predict(fit, nd, type = "quantile")
  expect_s3_class(q, "tbl_df")
  expect_named(q, c(".pred_q10", ".pred_q50", ".pred_q90"))
  expect_equal(q$.pred_q50, predict(fit, nd))
  expect_true(all(q$.pred_q10 < q$.pred_q50 & q$.pred_q50 < q$.pred_q90))
  q2 <- predict(fit, nd, type = "quantile", probs = c(0.025, 0.07, 0.999))
  expect_named(q2, c(".pred_q2.5", ".pred_q7", ".pred_q99.9"))
})

test_that("interval returns lower < upper and honours level", {
  fit <- pfit(); nd <- ptoy(10, 8)
  i <- predict(fit, nd, type = "interval")
  expect_named(i, c(".pred_lower", ".pred_upper"))
  expect_true(all(i$.pred_lower < i$.pred_upper))
  p <- predict(fit, nd, type = "params")
  expect_equal(i$.pred_lower, stats::qnorm(0.025, p$mean, p$sd))
  i50 <- predict(fit, nd, type = "interval", level = 0.5)
  expect_true(all(i50$.pred_upper - i50$.pred_lower < i$.pred_upper - i$.pred_lower))
})

test_that("empirical coverage of the 90% interval is close to nominal", {
  set.seed(11); n <- 2000
  x <- runif(n); y <- rnorm(n, 3 * x, 0.2 + x)
  d <- data.frame(x, y)
  fit <- ngboost(y ~ x, d[1:1500, ], n_estimators = 300, learning_rate = 0.1,
                 validation_data = d[1501:2000, ], early_stopping_rounds = 10)
  set.seed(12); xt <- runif(n); yt <- rnorm(n, 3 * xt, 0.2 + xt)
  i <- predict(fit, data.frame(x = xt), type = "interval", level = 0.9)
  cover <- mean(yt >= i$.pred_lower & yt <= i$.pred_upper)
  expect_gt(cover, 0.85)
  expect_lt(cover, 0.95)
})

test_that("type = 'dist' returns a distributional vector", {
  skip_if_not_installed("distributional")
  fit <- pfit(); nd <- ptoy(6, 9)
  d <- predict(fit, nd, type = "dist")
  expect_s3_class(d, "distribution")
  expect_length(d, 6)
  expect_equal(unname(mean(d)), predict(fit, nd))
})

# ---- newdata shapes -------------------------------------------------------------
test_that("zero-row and one-row newdata give outputs of the right type", {
  fit <- pfit(); nd <- ptoy(5, 3)
  expect_equal(predict(fit, nd[0, ]), numeric(0))
  p0 <- predict(fit, nd[0, ], type = "params")
  expect_equal(dim(p0), c(0L, 2L)); expect_named(p0, c("mean", "sd"))
  expect_equal(dim(predict(fit, nd[0, ], type = "quantile")), c(0L, 3L))
  expect_equal(dim(predict(fit, nd[0, ], type = "interval")), c(0L, 2L))
  expect_equal(predict(fit, nd[1, ]), predict(fit, nd)[1])
  expect_length(predict(fit, tibble::as_tibble(nd[1, ])), 1)
  expect_equal(predict(fit, tibble::as_tibble(nd)), predict(fit, nd))
})

test_that("a matrix is accepted for a fit made through the matrix interface", {
  d <- ptoy(); X <- as.matrix(d[c("x", "z")])
  fit <- ngboost(X, d$y, n_estimators = 6, learning_rate = 0.1)
  expect_equal(predict(fit, X), predict(fit, d[c("x", "z")]))
  fit2 <- ngboost(unname(X), d$y, n_estimators = 6, learning_rate = 0.1)
  expect_length(predict(fit2, unname(X[1:3, ])), 3)
})

test_that("NA in a numeric predictor predicts without error and without NA", {
  fit <- pfit(); nd <- ptoy(12, 4)
  nd$x[c(2, 5)] <- NA; nd$z[7] <- NA
  p <- expect_no_error(predict(fit, nd, type = "params"))
  expect_false(anyNA(p))
  expect_false(anyNA(predict(fit, nd, type = "interval")))
})

test_that("a new factor level errors, naming the variable", {
  fit <- pfit(); nd <- ptoy(6, 4)
  nd$g <- factor(rep("c", 6))
  expect_error(predict(fit, nd), class = "ngboostr_error_new_levels")
  expect_error(predict(fit, nd), "`g`")
})

# ---- wrong inputs ---------------------------------------------------------------
test_that("type is validated, with a suggestion", {
  fit <- pfit(); nd <- ptoy(4, 4)
  expect_error(predict(fit, nd, type = "paramz"), class = "ngboostr_error_bad_choice")
  expect_error(predict(fit, nd, type = "paramz"), "params")
  expect_error(predict(fit, nd, type = 3), class = "ngboostr_error_bad_choice")
})

test_that("probs is validated", {
  fit <- pfit(); nd <- ptoy(4, 4)
  for (bad in list(0, 1, -0.2, 1.5, NA_real_, c(0.1, NA), numeric(0), "a",
                   c(0.5, 0.5), NULL)) {
    expect_error(predict(fit, nd, type = "quantile", probs = bad),
                 class = "ngboostr_error_bad_probs")
  }
})

test_that("level is validated", {
  fit <- pfit(); nd <- ptoy(4, 4)
  for (bad in list(0, 1, -0.5, 2, NA_real_, c(0.9, 0.95), "x", NULL)) {
    expect_error(predict(fit, nd, type = "interval", level = bad),
                 class = "ngboostr_error_bad_number")
  }
})

test_that("n_iter is validated and the error names the maximum", {
  fit <- pfit(); nd <- ptoy(4, 4)
  expect_error(predict(fit, nd, n_iter = -1), class = "ngboostr_error_bad_count")
  expect_error(predict(fit, nd, n_iter = 1.5), class = "ngboostr_error_bad_count")
  expect_error(predict(fit, nd, n_iter = NA), class = "ngboostr_error_bad_count")
  expect_error(predict(fit, nd, n_iter = 9), class = "ngboostr_error_bad_n_iter")
  expect_error(predict(fit, nd, n_iter = 9), "at most 8")
})

test_that("newdata problems are reported", {
  fit <- pfit()
  expect_error(predict(fit), class = "ngboostr_error_missing_newdata")
  expect_error(predict(fit), "is required")
  expect_error(predict(fit, 1:3), class = "ngboostr_error_bad_data")
  expect_error(predict(fit, list(x = 1)), class = "ngboostr_error_bad_data")
  expect_error(predict(fit, NULL), class = "ngboostr_error_bad_data")
  expect_error(predict(fit, ptoy(4, 4)[c("x", "g")]),
               class = "ngboostr_error_missing_columns")
  expect_error(predict(fit, ptoy(4, 4)[c("x", "g")]), "`z`")
  X <- ngboost(as.matrix(ptoy()[c("x", "z")]), ptoy()$y, n_estimators = 3)
  expect_error(predict(X, matrix(1:4, 2)), class = "ngboostr_error_missing_columns")
})

test_that("prob and class need a Bernoulli fit", {
  fit <- pfit(); nd <- ptoy(4, 4)
  expect_error(predict(fit, nd, type = "prob"), class = "ngboostr_error_bad_type")
  expect_error(predict(fit, nd, type = "class"), class = "ngboostr_error_bad_type")
})

test_that("object and dots are validated", {
  fit <- pfit(); nd <- ptoy(4, 4)
  expect_error(predict.ngboostr(list(), nd), class = "ngboostr_error_bad_object")
  expect_error(predict(fit, nd, foo = 1), class = "ngboostr_error_bad_dots")
})

# ---- messages -------------------------------------------------------------------
test_that("main predict error messages are stable", {
  fit <- pfit(); nd <- ptoy(4, 4)
  expect_snapshot(error = TRUE, predict(fit, nd, type = "paramz"))
  expect_snapshot(error = TRUE, predict(fit, nd, type = "quantile", probs = c(0.5, 1.2)))
  expect_snapshot(error = TRUE, predict(fit, nd, type = "interval", level = 1))
  expect_snapshot(error = TRUE, predict(fit, nd, n_iter = 20))
  expect_snapshot(error = TRUE, predict(fit))
  expect_snapshot(error = TRUE, predict(fit, 1:3))
  expect_snapshot(error = TRUE, predict(fit, nd[c("x", "g")]))
  expect_snapshot(error = TRUE, predict(fit, nd, type = "prob"))
})
