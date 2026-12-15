# ---- brief tests (verbatim) -------------------------------------------------
test_that("training loss decreases and fit beats the marginal", {
  set.seed(1); n <- 300; x <- runif(n); y <- rnorm(n, 3*x, 0.2 + x)
  fit <- ngboost(y ~ x, data.frame(x, y), n_estimators = 200, learning_rate = 0.05)
  expect_s3_class(fit, "ngboostr")
  expect_lt(tail(fit$train_loss, 1), fit$train_loss[1])
  expect_true(all(diff(fit$train_loss) <= 1e-8))
})
test_that("early stopping sets best_iter and stops", {
  set.seed(2); d <- data.frame(x = runif(400)); d$y <- rnorm(400, d$x)
  fit <- ngboost(y ~ x, d[1:300, ], n_estimators = 2000, learning_rate = 0.1,
                 validation_data = d[301:400, ], early_stopping_rounds = 20)
  expect_lt(length(fit$models), 2000); expect_equal(fit$best_iter, which.min(fit$val_loss))
})
test_that("constant response errors clearly", {
  expect_error(ngboost(y ~ x, data.frame(x = 1:10, y = 5)), "constant")
})
test_that("zero gradient stops via tol without NaN", {
  set.seed(3); d <- data.frame(x = runif(50), y = rnorm(50))
  expect_warning(fit <- ngboost(y ~ x, d, n_estimators = 50, tol = 1e6),
                 class = "ngboostr_warning_no_iterations")
  expect_lte(length(fit$models), 1); expect_false(anyNA(fit$train_loss))
})
test_that("matrix interface equals formula interface", {
  set.seed(4); d <- data.frame(a = runif(100), b = runif(100)); d$y <- d$a + rnorm(100)
  f1 <- ngboost(y ~ ., d, n_estimators = 30); f2 <- ngboost(d[c("a","b")], d$y, n_estimators = 30)
  expect_equal(f1$train_loss, f2$train_loss)
})

# ---- helpers ------------------------------------------------------------------
toy <- function(n = 40, seed = 10) {
  set.seed(seed)
  d <- data.frame(x = runif(n), z = rnorm(n))
  d$y <- rnorm(n, d$x, 0.3)
  d
}
quick <- function(n_estimators = 5, ...) ngboost(y ~ x + z, toy(), n_estimators = n_estimators, ...)

# ---- return value -------------------------------------------------------------
test_that("the fitted object has every engine field", {
  fit <- quick()
  expect_named(fit, c("init", "models", "scalings", "learning_rate", "train_loss",
                      "val_loss", "best_iter", "dist_name", "n_params", "terms",
                      "xlevels", "predictors", "y_levels", "call"),
               ignore.order = TRUE)
  expect_length(fit$init, 2)
  expect_length(fit$models, 5)
  expect_length(fit$scalings, 5)
  expect_length(fit$train_loss, 5)
  expect_null(fit$val_loss)
  expect_equal(fit$best_iter, 5L)
  expect_equal(fit$dist_name, "normal")
  expect_equal(fit$n_params, 2)
  expect_equal(fit$learning_rate, 0.01)
  expect_equal(fit$predictors, c("x", "z"))
  expect_length(fit$models[[1]]$learners, 2)
  expect_setequal(fit$models[[1]]$cols, c("x", "z"))
  expect_true(is.null(fit$y_levels))
  expect_s3_class(fit$terms, "terms")
  expect_equal(fit$init, ngb_get_dist("normal")$init(toy()$y))
})

test_that("train_loss is the mean training score and val_loss is aligned", {
  d <- toy(80)
  fit <- ngboost(y ~ x + z, d[1:60, ], n_estimators = 8, learning_rate = 0.1,
                 validation_data = d[61:80, ])
  expect_length(fit$val_loss, length(fit$train_loss))
  expect_equal(fit$best_iter, which.min(fit$val_loss))
  expect_false(is.unsorted(rev(fit$train_loss)))
})

test_that("verbose prints progress", {
  expect_output(quick(verbose = TRUE), "train loss")
  expect_silent(quick())
})

test_that("early stopping stops after the requested patience", {
  set.seed(5); d <- data.frame(x = runif(120)); d$y <- rnorm(120)
  fit <- ngboost(y ~ x, d[1:60, ], n_estimators = 500, learning_rate = 0.5,
                 validation_data = d[61:120, ], early_stopping_rounds = 3)
  expect_lt(length(fit$models), 500)
  expect_equal(length(fit$models) - fit$best_iter, 3)
})

test_that("minibatch and column sampling work and follow the seed", {
  set.seed(6); d <- data.frame(a = runif(60), b = runif(60), c = runif(60)); d$y <- d$a + rnorm(60)
  run <- function() {
    set.seed(99)
    ngboost(y ~ ., d, n_estimators = 6, minibatch_frac = 0.5, col_sample = 0.5)
  }
  f1 <- run(); f2 <- run()
  expect_equal(f1$train_loss, f2$train_loss)
  expect_true(all(lengths(lapply(f1$models, `[[`, "cols")) == 1L))
})

test_that("full batch and full columns do not touch the RNG", {
  d <- toy()
  set.seed(7); s0 <- .Random.seed
  ngboost(y ~ x + z, d, n_estimators = 5)
  expect_identical(.Random.seed, s0)
})

test_that("the ordinary gradient can be used", {
  fit <- quick(natural_gradient = FALSE)
  expect_length(fit$models, 5)
})

# ---- valid inputs -------------------------------------------------------------
test_that("valid predictor types and shapes are accepted", {
  set.seed(8); n <- 40
  d <- data.frame(num = runif(n), int = sample(1:5, n, TRUE),
                  lg = sample(c(TRUE, FALSE), n, TRUE),
                  fc = factor(sample(c("a", "b", "c"), n, TRUE)))
  d$y <- rnorm(n, d$num)
  fit <- ngboost(y ~ ., d, n_estimators = 5)
  expect_equal(fit$predictors, c("num", "int", "lg", "fc"))
  expect_named(fit$xlevels, "fc")
  one <- ngboost(y ~ num, d, n_estimators = 5)
  expect_equal(one$predictors, "num")
  expect_s3_class(ngboost(d["num"], d$y, n_estimators = 3), "ngboostr")
})

test_that("a matrix works, with and without column names", {
  set.seed(9); m <- matrix(runif(80), 40, 2); y <- rnorm(40)
  fit <- ngboost(m, y, n_estimators = 5)
  expect_equal(fit$predictors, c("x1", "x2"))
  colnames(m) <- c("p", "q")
  expect_equal(ngboost(m, y, n_estimators = 5)$predictors, c("p", "q"))
  expect_s3_class(ngboost(m[, 1, drop = FALSE], y, n_estimators = 3), "ngboostr")
})

test_that("a tibble behaves like a data frame", {
  d <- toy()
  tb <- structure(d, class = c("tbl_df", "tbl", "data.frame"))
  f1 <- ngboost(y ~ x + z, d, n_estimators = 5)
  f2 <- ngboost(y ~ x + z, tb, n_estimators = 5)
  expect_equal(f1$train_loss, f2$train_loss)
  f3 <- ngboost(tb[c("x", "z")], tb$y, n_estimators = 5)
  expect_equal(f1$train_loss, f3$train_loss)
})

test_that("a formula with transformed terms is accepted", {
  d <- toy()
  fit <- ngboost(y ~ log1p(x) + I(z^2), d, n_estimators = 5)
  expect_equal(fit$predictors, c("log1p(x)", "I(z^2)"))
})

test_that("predictors with NA are accepted without a warning", {
  d <- toy(60); d$x[c(3, 9, 20)] <- NA; d$z[5] <- NA
  expect_no_warning(fit <- ngboost(y ~ x + z, d, n_estimators = 8))
  expect_false(anyNA(fit$train_loss))
  m <- as.matrix(d[c("x", "z")])
  expect_no_warning(ngboost(m, d$y, n_estimators = 8))
})

test_that("character predictors become factors with a warning", {
  d <- toy(); d$g <- rep(c("a", "b"), 20)
  expect_warning(fit <- ngboost(y ~ x + g, d, n_estimators = 5),
                 class = "ngboostr_warning_character_predictor")
  expect_equal(fit$xlevels$g, c("a", "b"))
  cnd <- tryCatch(ngboost(y ~ x + g, d, n_estimators = 2), warning = identity)
  expect_match(conditionMessage(cnd), "`g`", fixed = TRUE)
  expect_warning(ngboost(d[c("x", "g")], d$y, n_estimators = 2),
                 class = "ngboostr_warning_character_predictor")
})

test_that("fewer than 10 rows warn and still fit; zero rows error", {
  d <- toy(6)
  expect_warning(fit <- ngboost(y ~ x, d, n_estimators = 3),
                 class = "ngboostr_warning_small_data")
  expect_s3_class(fit, "ngboostr")
  expect_no_warning(ngboost(y ~ x, toy(10), n_estimators = 2))
  expect_error(ngboost(y ~ x, toy()[0, ]), class = "ngboostr_error_bad_data")
})

test_that("early_stopping_rounds without validation data warns and is ignored", {
  expect_warning(fit <- quick(early_stopping_rounds = 3),
                 class = "ngboostr_warning_early_stopping_ignored")
  expect_length(fit$models, 5)
  expect_null(fit$val_loss)
})

# ---- wrong hyperparameters ------------------------------------------------------
test_that("wrong n_estimators is rejected", {
  for (bad in list(0, -5, 2.5, NA, "100", c(10, 20), NULL, Inf)) {
    expect_error(quick(n_estimators = bad), class = "ngboostr_error_bad_count")
  }
})

test_that("wrong learning_rate, minibatch_frac and col_sample are rejected", {
  for (arg in c("learning_rate", "minibatch_frac", "col_sample")) {
    for (bad in list(0, -0.1, 1.2, NA, c(0.1, 0.2), "0.1", NULL)) {
      args <- list(formula = y ~ x + z, data = toy(), n_estimators = 2)
      args[arg] <- list(bad)
      expect_error(do.call(ngboost, args), class = "ngboostr_error_bad_proportion")
    }
  }
})

test_that("wrong max_depth is rejected", {
  expect_error(quick(max_depth = 0), class = "ngboostr_error_bad_count")
  expect_error(quick(max_depth = 2.5), class = "ngboostr_error_bad_count")
  expect_error(quick(max_depth = NA), class = "ngboostr_error_bad_count")
  expect_error(quick(max_depth = 31), class = "ngboostr_error_bad_number")
  expect_s3_class(ngboost(y ~ x, toy(), n_estimators = 2, max_depth = 30), "ngboostr")
})

test_that("wrong dist is rejected with a suggestion", {
  expect_error(quick(dist = "norml"), class = "ngboostr_error_bad_choice")
  expect_error(quick(dist = "norml"), "Did you mean \"normal\"")
  expect_error(quick(dist = "weibull"), class = "ngboostr_error_bad_choice")
  expect_error(quick(dist = 1), class = "ngboostr_error_bad_choice")
  expect_error(quick(dist = c("normal", "normal")), class = "ngboostr_error_bad_choice")
})

test_that("wrong tol, flags and early_stopping_rounds are rejected", {
  expect_error(quick(tol = 0), class = "ngboostr_error_bad_number")
  expect_error(quick(tol = -1), class = "ngboostr_error_bad_number")
  expect_error(quick(tol = NA), class = "ngboostr_error_bad_number")
  expect_error(quick(tol = "a"), class = "ngboostr_error_bad_number")
  expect_error(quick(natural_gradient = "yes"), class = "ngboostr_error_bad_flag")
  expect_error(quick(natural_gradient = NA), class = "ngboostr_error_bad_flag")
  expect_error(quick(verbose = NA), class = "ngboostr_error_bad_flag")
  expect_error(quick(verbose = c(TRUE, FALSE)), class = "ngboostr_error_bad_flag")
  d <- toy(50)
  for (bad in list(0, 2.5, NA, "3", c(1, 2))) {
    expect_error(ngboost(y ~ x, d[1:30, ], n_estimators = 3, validation_data = d[31:50, ],
                         early_stopping_rounds = bad),
                 class = "ngboostr_error_bad_count")
  }
})

test_that("unused arguments in ... are rejected", {
  expect_error(quick(learning_rte = 0.1), class = "ngboostr_error_bad_dots")
  expect_error(quick(learning_rte = 0.1), "learning_rte")
  expect_error(ngboost(toy()[c("x", "z")], toy()$y, 0.1, foo = 1),
               class = "ngboostr_error_bad_dots")
})

# ---- wrong data ---------------------------------------------------------------
test_that("data must be a data frame", {
  expect_error(ngboost(y ~ x, list(x = 1:10, y = 1:10)), class = "ngboostr_error_bad_data")
  expect_error(ngboost(y ~ x, as.matrix(toy())), class = "ngboostr_error_bad_data")
  expect_error(ngboost(y ~ x, NULL), class = "ngboostr_error_bad_data")
})

test_that("x must be a data frame or matrix with usable columns", {
  expect_error(ngboost(1:10, rnorm(10)), class = "ngboostr_error_bad_data")
  expect_error(ngboost("a", 1), class = "ngboostr_error_bad_data")
  expect_error(ngboost(NULL, 1), class = "ngboostr_error_bad_data")
  expect_error(ngboost(data.frame(), numeric(0)), class = "ngboostr_error_bad_data")
  dup <- data.frame(a = 1:10, a = 10:1, check.names = FALSE)
  expect_error(ngboost(dup, rnorm(10)), class = "ngboostr_error_bad_data")
  expect_error(ngboost(toy()[0, c("x", "z")], numeric(0)), class = "ngboostr_error_bad_data")
})

test_that("formula problems are rejected", {
  d <- toy()
  expect_error(ngboost(y ~ nope, d), class = "ngboostr_error_bad_formula")
  expect_error(ngboost(y ~ nope, d), "nope")
  expect_error(ngboost(nope ~ x, d), class = "ngboostr_error_bad_formula")
  expect_error(ngboost(~ x, d), class = "ngboostr_error_bad_formula")
  expect_error(ngboost(y ~ 1, d), class = "ngboostr_error_bad_formula")
  expect_error(ngboost(cbind(y, x) ~ z, d), class = "ngboostr_error_bad_response")
})

test_that("matrix-valued and unsupported predictors are rejected", {
  d <- toy()
  expect_error(ngboost(y ~ poly(x, 2), d), class = "ngboostr_error_bad_predictor")
  d$when <- Sys.Date() + seq_len(nrow(d))
  expect_error(ngboost(y ~ x + when, d), class = "ngboostr_error_bad_predictor")
  expect_error(ngboost(y ~ x + when, d), "`when`")
  d$lst <- as.list(seq_len(nrow(d)))
  expect_error(ngboost(y ~ x + lst, d), class = "ngboostr_error_bad_formula")
})

test_that("a missing response is rejected and the message counts rows", {
  d <- toy(); d$y[c(2, 7)] <- NA
  expect_error(ngboost(y ~ x, d), class = "ngboostr_error_bad_response")
  expect_error(ngboost(y ~ x, d), "2 of 40 rows")
  expect_error(ngboost(d["x"], d$y), class = "ngboostr_error_bad_response")
  expect_error(ngboost(d["x"], d$y), "2 of 40 rows")
})

test_that("a response unsuitable for the normal distribution is rejected", {
  d <- toy()
  d$ys <- rep(c("a", "b"), 20)
  expect_error(ngboost(ys ~ x, d), class = "ngboostr_error_bad_response")
  d$yi <- replace(d$y, 4, Inf)
  expect_error(ngboost(yi ~ x, d), class = "ngboostr_error_bad_response")
  expect_error(ngboost(d["x"], d$ys), class = "ngboostr_error_bad_response")
})

test_that("a constant response is rejected, and the error does not mention -Inf", {
  err <- tryCatch(ngboost(y ~ x, data.frame(x = 1:10, y = 5)), error = identity)
  expect_s3_class(err, "ngboostr_error_bad_response")
  expect_match(conditionMessage(err), "constant")
  expect_error(ngboost(data.frame(x = 1:10), rep(2, 10)), class = "ngboostr_error_bad_response")
})

test_that("a default-method response must be a vector of the right length", {
  x <- toy()[c("x", "z")]
  expect_error(ngboost(x, rnorm(39)), class = "ngboostr_error_bad_response")
  expect_error(ngboost(x, rnorm(39)), "39")
  expect_error(ngboost(x), class = "ngboostr_error_bad_response")
  expect_error(ngboost(x, NULL), class = "ngboostr_error_bad_response")
  expect_error(ngboost(x, matrix(rnorm(80), 40)), class = "ngboostr_error_bad_response")
  expect_error(ngboost(x, list(1)), class = "ngboostr_error_bad_response")
})

test_that("the response name does not clash with a predictor called y", {
  d <- toy(); names(d)[1] <- "y"; d$resp <- d$z
  fit <- ngboost(d[c("y", "z")], d$resp * 2 + rnorm(40), n_estimators = 3)
  expect_equal(fit$predictors, c("y", "z"))
})

# ---- wrong validation data ------------------------------------------------------
test_that("validation data for a formula must be a data frame with every column", {
  d <- toy(60)
  tr <- d[1:40, ]; va <- d[41:60, ]
  fit <- ngboost(y ~ x + z, tr, n_estimators = 3, validation_data = va)
  expect_length(fit$val_loss, 3)

  expect_error(ngboost(y ~ x + z, tr, validation_data = as.matrix(va)),
               class = "ngboostr_error_bad_data")
  expect_error(ngboost(y ~ x + z, tr, validation_data = va["y"]),
               class = "ngboostr_error_missing_columns")
  expect_error(ngboost(y ~ x + z, tr, validation_data = va["y"]), "`x`, `z`")
  expect_error(ngboost(y ~ x + z, tr, validation_data = va[c("x", "z")]),
               class = "ngboostr_error_missing_columns")
  expect_error(ngboost(y ~ x + z, tr, validation_data = va[c("x", "z")]), "`y`")
  expect_error(ngboost(y ~ x + z, tr, validation_data = va[0, ]),
               class = "ngboostr_error_bad_data")
  va$y[1] <- NA
  expect_error(ngboost(y ~ x + z, tr, validation_data = va),
               class = "ngboostr_error_bad_response")
})

test_that("a constant validation response is fine", {
  d <- toy(50)
  va <- d[41:50, ]; va$y <- 0.5
  fit <- ngboost(y ~ x + z, d[1:40, ], n_estimators = 3, validation_data = va)
  expect_false(anyNA(fit$val_loss))
})

test_that("validation data for the default method is a list(x, y)", {
  d <- toy(60)
  X <- d[c("x", "z")]
  fit <- ngboost(X[1:40, ], d$y[1:40], n_estimators = 3,
                 validation_data = list(x = X[41:60, ], y = d$y[41:60]))
  expect_length(fit$val_loss, 3)
  fit_m <- ngboost(as.matrix(X[1:40, ]), d$y[1:40], n_estimators = 3,
                   validation_data = list(x = as.matrix(X[41:60, ]), y = d$y[41:60]))
  expect_equal(fit_m$val_loss, fit$val_loss)

  tr <- X[1:40, ]; ytr <- d$y[1:40]
  expect_error(ngboost(tr, ytr, validation_data = X[41:60, ]),
               class = "ngboostr_error_bad_validation_data")
  expect_error(ngboost(tr, ytr, validation_data = list(x = X[41:60, ])),
               class = "ngboostr_error_bad_validation_data")
  expect_error(ngboost(tr, ytr, validation_data = "a"),
               class = "ngboostr_error_bad_validation_data")
  expect_error(ngboost(tr, ytr, validation_data = list(x = X[41:60, "x", drop = FALSE],
                                                       y = d$y[41:60])),
               class = "ngboostr_error_missing_columns")
  expect_error(ngboost(tr, ytr, validation_data = list(x = X[41:60, ], y = d$y[1:5])),
               class = "ngboostr_error_bad_response")
  expect_error(ngboost(tr, ytr, validation_data = list(x = 1:20, y = d$y[41:60])),
               class = "ngboostr_error_bad_data")
})

# ---- rebuilding predictors from new data (reused by predict) --------------------
test_that("ngb_rebuild_frame rebuilds predictors with stored levels", {
  d <- toy(); d$g <- factor(rep(c("a", "b"), 20)); d$s <- rep(c("u", "v"), 20)
  fit <- suppressWarnings(ngboost(y ~ x + g + s, d, n_estimators = 3))
  nd <- data.frame(x = c(0.1, NA), g = c("b", "a"), s = c("v", NA))
  r <- ngb_rebuild_frame(fit$terms, fit$xlevels, fit$predictors, nd)
  expect_named(r$X, c("x", "g", "s"))
  expect_equal(levels(r$X$g), c("a", "b"))
  expect_equal(levels(r$X$s), c("u", "v"))
  expect_true(is.na(r$X$x[2]) && is.na(r$X$s[2]))
  expect_null(r$y)
  expect_equal(nrow(ngb_rebuild_frame(fit$terms, fit$xlevels, fit$predictors,
                                      nd[1, ])$X), 1L)
})

test_that("ngb_rebuild_frame errors on unseen levels, naming the variable", {
  d <- toy(); d$g <- factor(rep(c("a", "b"), 20))
  fit <- ngboost(y ~ x + g, d, n_estimators = 3)
  nd <- data.frame(x = 0.2, g = "zzz")
  expect_error(ngb_rebuild_frame(fit$terms, fit$xlevels, fit$predictors, nd),
               class = "ngboostr_error_new_levels")
  expect_error(ngb_rebuild_frame(fit$terms, fit$xlevels, fit$predictors, nd), "`g`")
  expect_error(ngb_rebuild_frame(fit$terms, fit$xlevels, fit$predictors, nd), "zzz")
  # also through validation_data
  expect_error(ngboost(y ~ x + g, d, n_estimators = 3,
                       validation_data = transform(d, g = "q")),
               class = "ngboostr_error_new_levels")
  # and for a factor() term
  d$k <- rep(1:2, 20)
  fit2 <- ngboost(y ~ x + factor(k), d, n_estimators = 3)
  expect_error(ngb_rebuild_frame(fit2$terms, fit2$xlevels, fit2$predictors,
                                 data.frame(x = 1, k = 7L)),
               class = "ngboostr_error_new_levels")
})

test_that("unseen levels of a factor() term are detected in any language", {
  skip_if_not(exists("Sys.setLanguage", baseenv()))
  d <- toy(); d$k <- rep(1:2, 20)
  fit <- ngboost(y ~ x + factor(k), d, n_estimators = 3)
  old <- Sys.setLanguage("pt_BR")
  on.exit(Sys.setLanguage(old), add = TRUE)
  nd <- data.frame(x = c(1, 2), k = c(1L, 7L))
  expect_error(ngb_rebuild_frame(fit$terms, fit$xlevels, fit$predictors, nd),
               class = "ngboostr_error_new_levels")
  expect_error(ngb_rebuild_frame(fit$terms, fit$xlevels, fit$predictors, nd),
               "factor(k)", fixed = TRUE)
  expect_error(ngb_rebuild_frame(fit$terms, fit$xlevels, fit$predictors, nd),
               "\"7\"", fixed = TRUE)
  # NA in such a term is still allowed
  r <- ngb_rebuild_frame(fit$terms, fit$xlevels, fit$predictors,
                         data.frame(x = 1, k = NA_integer_))
  expect_true(is.na(r$X[["factor(k)"]]))
  expect_equal(levels(r$X[["factor(k)"]]), c("1", "2"))
})

test_that("ngb_rebuild_frame errors on missing columns and non-data-frames", {
  fit <- quick()
  expect_error(ngb_rebuild_frame(fit$terms, fit$xlevels, fit$predictors,
                                 data.frame(x = 1)),
               class = "ngboostr_error_missing_columns")
  expect_error(ngb_rebuild_frame(fit$terms, fit$xlevels, fit$predictors, 1:3),
               class = "ngboostr_error_bad_data")
  expect_error(ngb_rebuild_frame(fit$terms, fit$xlevels, fit$predictors,
                                 data.frame(x = 1, z = 1), response = TRUE),
               class = "ngboostr_error_missing_columns")
})

# ---- engine directly ------------------------------------------------------------
test_that("the engine stops without models when the step is below tol", {
  d <- toy()
  expect_warning(
    eng <- ngb_fit_engine(d["x"], d$y, ngb_get_dist("normal"), ngb_tree_learner(),
                          n_estimators = 10, learning_rate = 0.1, minibatch_frac = 1,
                          col_sample = 1, natural_gradient = TRUE, tol = 1e9),
    class = "ngboostr_warning_no_iterations")
  expect_length(eng$models, 0)
  expect_length(eng$train_loss, 0)
  expect_equal(eng$best_iter, 0L)
  expect_false(anyNA(eng$init))
})

test_that("a noise-free fit ends without NaN even when the scale collapses", {
  # y is a deterministic function of x, so sigma shrinks without bound
  d <- data.frame(x = rep(c(0, 1), 10), y = rep(c(-1, 1), 10))
  # The iteration where it ends, and so the warning, depends on the platform.
  fit <- suppressWarnings(
    ngboost(y ~ x, d, n_estimators = 100, learning_rate = 0.5),
    classes = "ngboostr_warning_nonfinite_stop"
  )
  expect_false(anyNA(fit$train_loss))
  expect_true(all(is.finite(fit$scalings)))
})

# ---- messages -------------------------------------------------------------------
test_that("main error messages are stable", {
  expect_snapshot(error = TRUE, ngboost(y ~ x, toy(), learning_rate = -0.1))
  expect_snapshot(error = TRUE, ngboost(y ~ nope, toy()))
  expect_snapshot(error = TRUE, ngboost(y ~ x, data.frame(x = 1:10, y = 5)))
  expect_snapshot(error = TRUE, ngboost(y ~ x, toy(), dist = "norml"))
})

# ---- stopping on values that are not finite -----------------------------------
fake_engine <- function(bad, X_val = NULL, y_val = NULL) {
  X <- data.frame(x = 1:20)
  y <- as.numeric(1:20)
  dist <- ngb_dist_normal()
  calls <- 0L
  if (bad == "gradient") {
    d_score <- dist$d_score
    dist$d_score <- function(theta, y, ...) {
      calls <<- calls + 1L
      out <- d_score(theta, y)
      if (calls > 3L) out[1, 1] <- NaN
      out
    }
  }
  if (bad == "validation") {
    score <- dist$score
    n_val <- length(y_val)
    dist$score <- function(theta, y, ...) {
      if (length(y) == n_val) rep(NaN, n_val) else score(theta, y)
    }
  }
  ngb_fit_engine(X, y, dist, ngb_tree_learner(), n_estimators = 10,
                 learning_rate = 0.1, minibatch_frac = 1, col_sample = 1,
                 natural_gradient = TRUE, X_val = X_val, y_val = y_val)
}

test_that("stopping on a gradient that is not finite gives a warning", {
  expect_warning(eng <- fake_engine("gradient"),
                 class = "ngboostr_warning_nonfinite_stop")
  expect_length(eng$models, 3L)
  expect_equal(eng$best_iter, 3L)
  expect_true(all(is.finite(eng$train_loss)))
  expect_snapshot(invisible(fake_engine("gradient")))
})

test_that("best_iter is always one number, even without a finite validation loss", {
  eng <- fake_engine("validation", X_val = data.frame(x = 1:5), y_val = 1:5)
  expect_length(eng$best_iter, 1L)
  expect_equal(eng$best_iter, length(eng$models))
})

# ---- formula terms, column sampling and predictor types (final review) ---------
test_that("terms removed from the formula are not predictors", {
  set.seed(31)
  d <- data.frame(a = runif(80), b = runif(80), z = runif(80))
  d$y <- d$a + 5 * d$z + rnorm(80, sd = 0.1)
  fit <- ngboost(y ~ . - z, d, n_estimators = 30, learning_rate = 0.1)
  expect_equal(fit$predictors, c("a", "b"))
  expect_equal(predict(fit, transform(d, z = 0)), predict(fit, d))
  expect_equal(predict(fit, d[c("a", "b")]), predict(fit, d))
  expect_setequal(ngboostr_importance(fit)$variable, c("a", "b"))
  fit2 <- ngboost(y ~ a + b, d, n_estimators = 30, learning_rate = 0.1)
  expect_equal(fit$train_loss, fit2$train_loss)
})

test_that("interactions use the variables they contain", {
  set.seed(32)
  d <- data.frame(a = runif(60), b = runif(60), z = runif(60))
  d$y <- d$a * d$b + rnorm(60, sd = 0.1)
  fit <- ngboost(y ~ a:b, d, n_estimators = 10, learning_rate = 0.1)
  expect_equal(fit$predictors, c("a", "b"))
  expect_length(predict(fit, d[c("a", "b")]), 60L)
})

test_that("an offset is an error", {
  d <- data.frame(a = runif(30), e = 1:30, y = rpois(30, 2))
  expect_error(ngboost(y ~ a + offset(log(e)), d, dist = "poisson"),
               class = "ngboostr_error_bad_formula")
  expect_snapshot(error = TRUE,
                  ngboost(y ~ a + offset(log(e)), d, dist = "poisson"))
})

test_that("constants of the formula environment are not required in new data", {
  set.seed(33)
  d <- data.frame(x = runif(60))
  d$y <- sin(2 * pi * d$x) + rnorm(60, sd = 0.1)
  fit <- ngboost(y ~ sin(2 * pi * x), d, n_estimators = 10, learning_rate = 0.1,
                 validation_data = d[1:10, ])
  expect_length(predict(fit, d["x"]), 60L)
  expect_error(predict(fit, data.frame(w = 1)),
               class = "ngboostr_error_missing_columns")
})

test_that("column sampling skips iterations that cannot split", {
  X <- data.frame(a = runif(300), unused = 0)
  y <- 3 * X$a + rnorm(300, sd = 0.3)
  for (seed in 1:8) {
    set.seed(seed)
    fit <- ngboost(X, y, n_estimators = 40, learning_rate = 0.1,
                   col_sample = 0.5)
    expect_gt(length(fit$models), 0L)
    expect_true(all(vapply(fit$models, function(m) identical(m$cols, "a") ||
                             identical(m$cols, "unused"), logical(1))))
    expect_true(all(diff(fit$train_loss) <= 1e-8))
  }
})

test_that("a fit without iterations gives a warning", {
  set.seed(3)
  d <- data.frame(x = runif(50), y = rnorm(50))
  expect_warning(fit <- ngboost(y ~ x, d, n_estimators = 5, tol = 1e6),
                 class = "ngboostr_warning_no_iterations")
  expect_length(fit$models, 0L)
})

test_that("an all-NA column in new data is accepted", {
  set.seed(34)
  d <- data.frame(a = runif(60), f = factor(sample(c("p", "q"), 60, TRUE)),
                  l = sample(c(TRUE, FALSE), 60, TRUE))
  d$y <- d$a + (d$f == "q") + rnorm(60, sd = 0.1)
  fit <- ngboost(y ~ ., d, n_estimators = 10, learning_rate = 0.1)
  new <- d[1:3, ]
  new$a <- NA
  new$f <- NA
  new$l <- NA
  expect_length(predict(fit, new), 3L)
  expect_false(anyNA(predict(fit, new)))
})

test_that("a column of another type in new data is a clear error", {
  set.seed(35)
  d <- data.frame(a = runif(60), f = factor(sample(c("p", "q"), 60, TRUE)),
                  l = sample(c(TRUE, FALSE), 60, TRUE))
  d$y <- d$a + rnorm(60, sd = 0.1)
  fit <- ngboost(y ~ ., d, n_estimators = 10, learning_rate = 0.1)
  bad <- d[1:3, ]
  bad$l <- c(0, 1, 0)
  expect_error(predict(fit, bad), class = "ngboostr_error_bad_predictor")
  bad <- d[1:3, ]
  bad$a <- c("1", "2", "3")
  expect_error(predict(fit, bad), class = "ngboostr_error_bad_predictor")
  bad <- d[1:3, ]
  bad$f <- c(1, 2, 1)
  expect_error(predict(fit, bad), class = "ngboostr_error_bad_predictor")
  expect_snapshot(error = TRUE, predict(fit, bad))
  # A character column for a factor is fine.
  ok <- d[1:3, ]
  ok$f <- as.character(ok$f)
  expect_equal(predict(fit, ok), predict(fit, d[1:3, ]))
})

test_that("an ordered factor in training accepts characters in new data", {
  set.seed(36)
  d <- data.frame(o = factor(sample(c("lo", "mid", "hi"), 60, TRUE),
                             levels = c("lo", "mid", "hi"), ordered = TRUE))
  d$y <- as.integer(d$o) + rnorm(60, sd = 0.1)
  fit <- ngboost(y ~ o, d, n_estimators = 10, learning_rate = 0.1)
  new <- data.frame(o = c("hi", "lo"))
  expect_equal(predict(fit, new), predict(fit, d[match(c("hi", "lo"), d$o), , drop = FALSE]))
})

test_that("a validation response of the wrong type is an error", {
  set.seed(37)
  d <- data.frame(x = runif(60), y = rnorm(60))
  v <- data.frame(x = runif(10), y = factor(sample(c("a", "b"), 10, TRUE)))
  expect_error(ngboost(y ~ x, d, validation_data = v, n_estimators = 5),
               class = "ngboostr_error_bad_response")
})

test_that("a predictor from outside `data` is an error", {
  d <- data.frame(a = runif(30), y = rnorm(30))
  x_outside <- runif(30)
  expect_error(ngboost(y ~ a + x_outside, d, n_estimators = 5),
               class = "ngboostr_error_bad_formula")
  expect_snapshot(error = TRUE, ngboost(y ~ a + x_outside, d, n_estimators = 5))
  # Constants are fine.
  k <- 2
  expect_s3_class(ngboost(y ~ I(a^k), d, n_estimators = 5), "ngboostr")
})
