btoy <- function(n = 120, seed = 31, labels = c("no", "yes")) {
  set.seed(seed)
  d <- data.frame(x = runif(n), z = rnorm(n))
  d$y <- factor(labels[rbinom(n, 1, plogis(-1 + 3 * d$x)) + 1], levels = labels)
  d
}

test_that("bernoulli is registered", {
  d <- ngb_get_dist("bernoulli")
  expect_s3_class(d, "ngb_dist")
  expect_equal(d$params, "logit")
  expect_equal(d$natural_names, "prob")
})

test_that("bernoulli d_score matches finite differences", {
  d <- ngb_get_dist("bernoulli")
  th <- cbind(logit = c(0, 1.5, -2)); y <- c(1, 0, 1)
  expect_equal(d$d_score(th, y), numgrad(function(t) d$score(t, y), th),
               tolerance = 1e-6)
})

test_that("bernoulli metric equals E[grad^2] (Monte Carlo)", {
  d <- ngb_get_dist("bernoulli"); th <- cbind(logit = 0.7)
  set.seed(1); ys <- rbinom(2e5, 1, plogis(0.7))
  g <- d$d_score(th[rep(1, 2e5), , drop = FALSE], ys)
  expect_equal(crossprod(g) / 2e5, d$metric(th)[, , 1], tolerance = 0.03,
               ignore_attr = TRUE)
})

test_that("bernoulli score, link_inv, mean and quantile are correct", {
  d <- ngb_get_dist("bernoulli")
  th <- cbind(logit = c(0, 1.5, -2)); y <- c(1, 0, 1)
  expect_equal(d$score(th, y), -dbinom(y, 1, plogis(th[, 1]), log = TRUE))
  expect_true(all(is.finite(d$score(cbind(logit = c(800, -800)), c(0, 1)))))
  nat <- d$link_inv(th)
  expect_named(nat, "prob")
  expect_equal(nat$prob, plogis(th[, 1]))
  expect_equal(d$mean(th), plogis(th[, 1]))
  for (p in c(0.1, 0.5, 0.9)) {
    expect_equal(d$quantile(th, p), qbinom(p, 1, plogis(th[, 1])))
  }
})

test_that("bernoulli metric is diagonal with dimnames like normal", {
  d <- ngb_get_dist("bernoulli")
  m <- d$metric(cbind(logit = c(0, log(3))))
  expect_equal(dim(m), c(1, 1, 2))
  expect_true(isTRUE(attr(m, "diagonal")))
  expect_equal(dimnames(m), list("logit", "logit", NULL))
  expect_equal(c(m), c(0.25, 0.75 * 0.25))
})

test_that("bernoulli init is the marginal MLE", {
  expect_equal(ngb_get_dist("bernoulli")$init(c(0, 1, 1, 1)), qlogis(0.75))
})

test_that("bernoulli check_y encodes factor, logical and numeric responses", {
  d <- ngb_get_dist("bernoulli")
  f <- factor(c("no", "yes", "yes", "no"))
  r <- d$check_y(f)
  expect_equal(c(r), c(0, 1, 1, 0))
  expect_equal(attr(r, "y_levels"), c("no", "yes"))
  f2 <- factor(c("b", "a", "a"), levels = c("b", "a"))
  expect_equal(c(d$check_y(f2)), c(0, 1, 1))
  r <- d$check_y(c(TRUE, FALSE, TRUE))
  expect_equal(c(r), c(1, 0, 1))
  expect_equal(attr(r, "y_levels"), c("FALSE", "TRUE"))
  r <- d$check_y(c(1, 0, 0))
  expect_equal(c(r), c(1, 0, 0))
  expect_equal(attr(r, "y_levels"), c("0", "1"))
  expect_equal(c(d$check_y(c(1L, 0L))), c(1, 0))
})

test_that("bernoulli check_y encodes a validation response with training levels", {
  d <- ngb_get_dist("bernoulli"); bad <- "ngboostr_error_bad_response"
  lv <- c("no", "yes")
  expect_equal(c(d$check_y(factor("yes", levels = c("yes", "no")), levels = lv)), 1)
  expect_equal(c(d$check_y(factor(c("no", "no")), levels = lv)), c(0, 0))
  expect_equal(c(d$check_y(c("yes", "no"), levels = lv)), c(1, 0))
  expect_error(d$check_y(factor(c("no", "maybe")), levels = lv), "maybe",
               class = bad)
  expect_error(d$check_y(c(1, 0), levels = lv), class = bad)
  expect_error(d$check_y(c(TRUE, FALSE), levels = lv), class = bad)
})

test_that("bernoulli check_y rejects bad responses with classed errors", {
  d <- ngb_get_dist("bernoulli"); bad <- "ngboostr_error_bad_response"
  expect_error(d$check_y(factor(c("a", "b", "c"))), "two classes", class = bad)
  expect_error(d$check_y(factor(c("a", "b", "a"), levels = c("a", "b", "c"))),
               "unused", ignore.case = TRUE, class = bad)
  expect_error(d$check_y(factor(c("a", "a"), levels = c("a", "b"))),
               "two classes", class = bad)
  expect_error(d$check_y(factor(c("a", "a"))), "two classes", class = bad)
  expect_error(d$check_y(c(TRUE, TRUE)), "two classes", class = bad)
  expect_error(d$check_y(c(1, 1, 1)), "two classes", class = bad)
  expect_error(d$check_y(c(0, 1, 2)), "0 and 1", class = bad)
  expect_error(d$check_y(c(0, 0.5, 1)), "0 and 1", class = bad)
  expect_error(d$check_y(c(1, 2)), "0 and 1", class = bad)
  expect_error(d$check_y(c("a", "b")), class = bad)
  expect_error(d$check_y(NULL), class = bad)
  expect_error(d$check_y(logical(0)), class = bad)
  expect_error(d$check_y(c(0, NA, 1)), "missing", class = bad)
  expect_error(d$check_y(c(TRUE, NA, FALSE)), "missing", class = bad)
  expect_error(d$check_y(factor(c("a", NA, "b"))), "missing", class = bad)
  expect_error(d$check_y(c(0, Inf, 1)), class = bad)
  expect_error(d$check_y(c(0, NaN, 1)), class = bad)
  expect_error(d$check_y(list(1, 0)), class = bad)
})

test_that("bernoulli error messages are stable", {
  d <- ngb_get_dist("bernoulli")
  expect_snapshot(d$check_y(factor(c("a", "b", "c"))), error = TRUE)
  expect_snapshot(d$check_y(factor(c("a", "b", "a"), levels = c("a", "b", "c"))),
                  error = TRUE)
  expect_snapshot(d$check_y(c(1, 1, 1)), error = TRUE)
  expect_snapshot(d$check_y(c(0, 1, 2)), error = TRUE)
  expect_snapshot(d$check_y(factor(c("no", "maybe")), levels = c("no", "yes")),
                  error = TRUE)
})

test_that("bernoulli to_distributional builds a distributional vector", {
  skip_if_not_installed("distributional")
  d <- ngb_get_dist("bernoulli")
  th <- cbind(logit = c(0, 1.5))
  dv <- d$to_distributional(th)
  expect_s3_class(dv, "distribution")
  expect_equal(mean(dv), plogis(th[, 1]))
})

test_that("bernoulli end-to-end fit reduces loss and stores y_levels", {
  df <- btoy()
  fit <- ngboost(y ~ x + z, data = df, dist = "bernoulli", n_estimators = 40,
                 learning_rate = 0.1)
  expect_lt(fit$train_loss[length(fit$train_loss)], fit$train_loss[1])
  expect_equal(fit$y_levels, c("no", "yes"))
  p <- predict(fit, df[1:10, ])
  expect_true(all(p > 0 & p < 1))
})

test_that("bernoulli fits with logical and 0/1 responses and records y_levels", {
  df <- btoy(); df$yl <- df$y == "yes"; df$yn <- as.numeric(df$yl)
  f1 <- ngboost(yl ~ x + z, df, dist = "bernoulli", n_estimators = 5)
  f2 <- ngboost(yn ~ x + z, df, dist = "bernoulli", n_estimators = 5)
  f3 <- ngboost(df[c("x", "z")], df$y, dist = "bernoulli", n_estimators = 5)
  expect_equal(f1$y_levels, c("FALSE", "TRUE"))
  expect_equal(f2$y_levels, c("0", "1"))
  expect_equal(f3$y_levels, c("no", "yes"))
  expect_equal(predict(f1, df), predict(f2, df))
  expect_equal(predict(f1, df), predict(f3, df))
})

test_that("bernoulli validation response is encoded with the training levels", {
  df <- btoy(); val <- btoy(30, seed = 5)
  fit <- ngboost(y ~ x + z, df, dist = "bernoulli", n_estimators = 10,
                 validation_data = val)
  expect_length(fit$val_loss, length(fit$train_loss))
  val_one <- val[val$y == "yes", ]
  expect_no_error(ngboost(y ~ x + z, df, dist = "bernoulli", n_estimators = 5,
                          validation_data = val_one))
  val_bad <- val; val_bad$y <- factor(ifelse(val$y == "yes", "yes", "maybe"))
  expect_error(ngboost(y ~ x + z, df, dist = "bernoulli", n_estimators = 5,
                       validation_data = val_bad),
               "maybe", class = "ngboostr_error_bad_response")
  expect_error(ngboost(y ~ x + z, df, dist = "bernoulli",
                       validation_data = transform(val, y = as.numeric(y) - 1)),
               class = "ngboostr_error_bad_response")
})

test_that("bernoulli fit rejects bad training responses", {
  df <- btoy()
  df3 <- df; df3$y <- factor(sample(c("a", "b", "c"), nrow(df), TRUE))
  expect_error(ngboost(y ~ x, df3, dist = "bernoulli"), "two classes",
               class = "ngboostr_error_bad_response")
  df1 <- df; df1$y <- 1
  expect_error(ngboost(y ~ x, df1, dist = "bernoulli"), "two classes",
               class = "ngboostr_error_bad_response")
})

test_that("bernoulli predict type = prob and class", {
  df <- btoy()
  fit <- ngboost(y ~ x + z, data = df, dist = "bernoulli", n_estimators = 30,
                 learning_rate = 0.1)
  nd <- df[1:12, ]
  pr <- predict(fit, nd, type = "prob")
  expect_s3_class(pr, "tbl_df")
  expect_named(pr, c(".pred_no", ".pred_yes"))
  expect_equal(pr$.pred_no + pr$.pred_yes, rep(1, 12))
  expect_equal(pr$.pred_yes, predict(fit, nd))
  cl <- predict(fit, nd, type = "class")
  expect_s3_class(cl, "factor")
  expect_equal(levels(cl), c("no", "yes"))
  expect_equal(as.character(cl), ifelse(pr$.pred_yes > 0.5, "yes", "no"))
  # p == 0.5 goes to the first level
  fit0 <- ngboost(y ~ x + z, data = df, dist = "bernoulli", n_estimators = 5)
  cl0 <- predict(fit0, nd, type = "class", n_iter = 0)
  expect_equal(levels(cl0), c("no", "yes"))
  # quantile / interval work through qbinom
  q <- predict(fit, nd, type = "quantile", probs = 0.5)
  expect_true(all(q$.pred_q50 %in% c(0, 1)))
  iv <- predict(fit, nd, type = "interval")
  expect_true(all(iv$.pred_lower <= iv$.pred_upper))
})

test_that("class goes to the first level when the probability is exactly 0.5", {
  df <- btoy()
  df$y <- factor(rep(c("no", "yes"), length.out = nrow(df)))
  fit <- ngboost(y ~ x, df, dist = "bernoulli", n_estimators = 3)
  expect_equal(unname(predict(fit, df[1:3, ], type = "response", n_iter = 0)), rep(0.5, 3))
  expect_equal(as.character(predict(fit, df[1:3, ], type = "class", n_iter = 0)),
               rep("no", 3))
})

test_that("prob/class are still errors for non-classification distributions", {
  fit <- ngboost(mpg ~ wt, mtcars, n_estimators = 3)
  expect_error(predict(fit, mtcars, type = "prob"),
               class = "ngboostr_error_bad_type")
  expect_error(predict(fit, mtcars, type = "class"),
               class = "ngboostr_error_bad_type")
})

test_that("bernoulli natural gradient stays finite at extreme logits", {
  d <- ngb_get_dist("bernoulli")
  grid <- expand.grid(l = c(-800, -40, 40, 800), y = c(0, 1))
  th <- cbind(logit = grid$l)
  ng <- ngb_score(d, th, grid$y)
  expect_true(all(is.finite(ng)))
  # sign: moves the logit toward y
  expect_true(all(sign(ng[, 1]) * (grid$y - 0.5) <= 0))
  # closed form: -(1 + e^-l) for y = 1, 1 + e^l for y = 0 (where it is finite
  # and p(1 - p) has not underflowed)
  closed <- ifelse(grid$y == 1, -(1 + exp(-grid$l)), 1 + exp(grid$l))
  ok <- abs(grid$l) <= 40
  expect_equal(unname(ng[ok, 1]), closed[ok], tolerance = 1e-12)
  # unchanged where p(1 - p) is an ordinary number
  th2 <- cbind(logit = c(-2, 0.3, 3)); y2 <- c(1, 0, 1); p2 <- plogis(th2[, 1])
  expect_equal(unname(ngb_score(d, th2, y2)[, 1]), (p2 - y2) / (p2 * (1 - p2)))
})

test_that("bernoulli fits perfectly separable data without NaN", {
  set.seed(7)
  df <- data.frame(x = runif(200)); df$y <- as.numeric(df$x > 0.5)
  fit <- ngboost(y ~ x, df, dist = "bernoulli", n_estimators = 500,
                 learning_rate = 0.5)
  expect_gt(length(fit$train_loss), 1)
  expect_true(all(is.finite(fit$train_loss)))
  p <- predict(fit, df)
  expect_true(all(is.finite(p)) && all(p >= 0 & p <= 1))
  expect_equal(as.character(predict(fit, df, type = "class")), as.character(df$y))
})
