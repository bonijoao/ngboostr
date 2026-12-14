reg_spec <- function(..., trees = 20) {
  parsnip::boost_tree(trees = trees, learn_rate = 0.1) |>
    parsnip::set_engine("ngboostr", ...) |>
    parsnip::set_mode("regression")
}
cls_spec <- function(..., trees = 20) {
  parsnip::boost_tree(trees = trees, learn_rate = 0.1) |>
    parsnip::set_engine("ngboostr", ...) |>
    parsnip::set_mode("classification")
}
two_class <- function(n = 60) {
  set.seed(21)
  d <- data.frame(a = runif(n), g = factor(sample(c("u", "v"), n, TRUE)))
  d$y <- factor(ifelse(d$a + rnorm(n, sd = 0.3) > 0.5, "yes", "no"))
  d
}

# ---- registration -----------------------------------------------------------
test_that("the engine is registered for both modes", {
  eng <- parsnip::get_from_env("boost_tree")
  modes <- eng$mode[eng$engine == "ngboostr"]
  expect_setequal(modes, c("regression", "classification"))
  expect_length(modes, 2L)
})

test_that("registering twice changes nothing", {
  before <- parsnip::get_from_env("boost_tree")
  args_before <- parsnip::get_from_env("boost_tree_args")
  expect_no_error(ngb_register_parsnip())
  expect_identical(parsnip::get_from_env("boost_tree"), before)
  expect_identical(parsnip::get_from_env("boost_tree_args"), args_before)
})

test_that("the engine needs the ngboostr package", {
  expect_true("ngboostr" %in% parsnip::required_pkgs(reg_spec()))
})

# ---- regression -------------------------------------------------------------
test_that("regression returns .pred and equals ngboost()", {
  spec <- parsnip::boost_tree(trees = 50) |>
    parsnip::set_engine("ngboostr") |>
    parsnip::set_mode("regression")
  fit <- parsnip::fit(spec, mpg ~ ., mtcars)
  p <- predict(fit, mtcars)
  expect_s3_class(p, "tbl_df")
  expect_named(p, ".pred")
  expect_equal(nrow(p), 32L)
  direct <- ngboost(mpg ~ ., mtcars, n_estimators = 50)
  expect_equal(p$.pred, predict(direct, mtcars))
})

test_that("main arguments reach the matching ngboost() arguments", {
  spec <- parsnip::boost_tree(trees = 7, learn_rate = 0.2, tree_depth = 1,
                              sample_size = 0.5) |>
    parsnip::set_engine("ngboostr", col_sample = 0.5) |>
    parsnip::set_mode("regression")
  set.seed(5)
  fit <- parsnip::fit(spec, mpg ~ ., mtcars)
  set.seed(5)
  direct <- ngboost(mpg ~ ., mtcars, n_estimators = 7, learning_rate = 0.2,
                    max_depth = 1, minibatch_frac = 0.5, col_sample = 0.5)
  expect_length(fit$fit$models, 7L)
  expect_equal(fit$fit$train_loss, direct$train_loss)
  expect_equal(fit$fit$scalings, direct$scalings)
})

test_that("arguments left out keep the ngboost() defaults", {
  spec <- parsnip::boost_tree(mode = "regression", engine = "ngboostr")
  args <- names(parsnip::translate(spec)$method$fit$args)
  expect_false(any(c("n_estimators", "learning_rate", "max_depth",
                     "minibatch_frac") %in% args))
})

test_that("dist is an engine argument", {
  set.seed(22)
  d <- data.frame(x = runif(80))
  d$y <- rpois(80, exp(1 + d$x))
  fit <- parsnip::fit(reg_spec(dist = "poisson"), y ~ x, d)
  expect_equal(fit$fit$dist_name, "poisson")
  expect_true(all(predict(fit, d)$.pred > 0))
  expect_equal(parsnip::fit(reg_spec(), y ~ x, d)$fit$dist_name, "normal")
})

test_that("early stopping works through engine arguments", {
  set.seed(24)
  d <- data.frame(x = runif(200))
  d$y <- rnorm(200, d$x)
  val <- list(x = d[151:200, "x", drop = FALSE], y = d$y[151:200])
  spec <- reg_spec(trees = 500, validation_data = val, early_stopping_rounds = 5)
  fit <- parsnip::fit(spec, y ~ x, d[1:150, ])
  expect_lt(length(fit$fit$models), 500L)
  expect_equal(fit$fit$best_iter, which.min(fit$fit$val_loss))
})

test_that("fit_xy() accepts data frames, tibbles and matrices", {
  x <- mtcars[c("wt", "hp")]
  ref <- predict(parsnip::fit_xy(reg_spec(), x, mtcars$mpg), x)
  tbl <- tibble::as_tibble(x)
  expect_equal(predict(parsnip::fit_xy(reg_spec(), tbl, mtcars$mpg), tbl), ref)
  mat <- as.matrix(x)
  expect_equal(predict(parsnip::fit_xy(reg_spec(), mat, mtcars$mpg), mat), ref)
})

test_that("factor, logical and missing predictors are kept as they are", {
  set.seed(23)
  d <- data.frame(f = factor(sample(c("a", "b", "c"), 60, TRUE)),
                  l = sample(c(TRUE, FALSE), 60, TRUE), x = runif(60))
  d$y <- as.integer(d$f) + d$x + rnorm(60, sd = 0.1)
  d$x[3] <- NA
  fit <- parsnip::fit(reg_spec(), y ~ ., d)
  expect_equal(fit$fit$predictors, c("f", "l", "x"))
  expect_false(anyNA(predict(fit, d)$.pred))
})

test_that("one predictor and one new row work", {
  fit <- parsnip::fit(reg_spec(), mpg ~ wt, mtcars)
  expect_equal(dim(predict(fit, mtcars[1, ])), c(1L, 1L))
})

test_that("the full distribution is available from the engine fit", {
  fit <- parsnip::fit(reg_spec(), mpg ~ wt + hp, mtcars)
  eng <- parsnip::extract_fit_engine(fit)
  expect_s3_class(eng, "ngboostr")
  int <- predict(eng, mtcars, type = "interval", level = 0.9)
  expect_named(int, c(".pred_lower", ".pred_upper"))
  expect_true(all(int$.pred_lower < int$.pred_upper))
  skip_if_not_installed("distributional")
  expect_s3_class(predict(eng, mtcars, type = "dist"), "distribution")
})

# ---- classification ---------------------------------------------------------
test_that("classification returns classes and probabilities", {
  skip_if_not_installed("MASS")
  fit <- parsnip::fit(cls_spec(), type ~ ., MASS::Pima.tr)
  expect_equal(fit$fit$dist_name, "bernoulli")
  cl <- predict(fit, MASS::Pima.te)
  pr <- predict(fit, MASS::Pima.te, type = "prob")
  expect_named(cl, ".pred_class")
  expect_equal(levels(cl$.pred_class), c("No", "Yes"))
  expect_named(pr, c(".pred_No", ".pred_Yes"))
  expect_equal(pr$.pred_No + pr$.pred_Yes, rep(1, nrow(pr)))
  expect_equal(cl$.pred_class == "Yes", pr$.pred_Yes > 0.5)
  direct <- ngboost(type ~ ., MASS::Pima.tr, dist = "bernoulli",
                    n_estimators = 20, learning_rate = 0.1)
  expect_equal(pr$.pred_Yes, predict(direct, MASS::Pima.te))
})

test_that("class labels that are not syntactic names are kept", {
  d <- two_class()
  levels(d$y) <- c("not ill", "ill (1)")
  fit <- parsnip::fit(cls_spec(), y ~ ., d)
  expect_named(predict(fit, d[1, ], type = "prob"),
               c(".pred_not ill", ".pred_ill (1)"))
})

# ---- workflows --------------------------------------------------------------
test_that("the engine works inside a workflow with a recipe", {
  skip_if_not_installed("workflows")
  skip_if_not_installed("recipes")
  d <- two_class()
  rec <- recipes::recipe(y ~ ., data = d) |>
    recipes::step_normalize(recipes::all_numeric_predictors())
  wf <- workflows::workflow() |>
    workflows::add_recipe(rec) |>
    workflows::add_model(cls_spec())
  fit <- parsnip::fit(wf, d)
  expect_named(predict(fit, d, type = "prob"), c(".pred_no", ".pred_yes"))

  rec_r <- recipes::recipe(mpg ~ wt + hp, data = mtcars) |>
    recipes::step_log(hp)
  wf_r <- workflows::workflow() |>
    workflows::add_recipe(rec_r) |>
    workflows::add_model(reg_spec())
  fit_r <- parsnip::fit(wf_r, mtcars)
  expect_equal(dim(predict(fit_r, mtcars)), c(32L, 1L))
  expect_s3_class(parsnip::extract_fit_engine(fit_r), "ngboostr")
})

# ---- errors -----------------------------------------------------------------
test_that("wrong values are reported by ngboost()", {
  expect_error(parsnip::fit(reg_spec(trees = 0), mpg ~ ., mtcars),
               class = "ngboostr_error_bad_count")
  spec <- parsnip::boost_tree(sample_size = 0, mode = "regression",
                              engine = "ngboostr")
  expect_error(parsnip::fit(spec, mpg ~ ., mtcars),
               class = "ngboostr_error_bad_proportion")
  # A number of rows is stopped by 'parsnip' itself.
  spec <- parsnip::boost_tree(sample_size = 20, mode = "regression",
                              engine = "ngboostr")
  expect_error(parsnip::fit(spec, mpg ~ ., mtcars), "sample_size")
  expect_error(parsnip::fit(reg_spec(dist = "gamma"), mpg ~ ., mtcars),
               class = "ngboostr_error_bad_choice")
  expect_error(parsnip::fit(reg_spec(n_trees = 5), mpg ~ ., mtcars),
               class = "ngboostr_error_bad_dots")
  expect_error(parsnip::fit(reg_spec(dist = "lognormal"), am ~ ., mtcars),
               class = "ngboostr_error")
})

test_that("more than two classes and a numeric distribution are errors", {
  expect_error(parsnip::fit(cls_spec(), Species ~ ., iris),
               class = "ngboostr_error")
  expect_error(parsnip::fit(cls_spec(dist = "normal"), y ~ ., two_class()),
               class = "ngboostr_error")
})

test_that("new data with problems is an error", {
  d <- two_class()
  fit <- parsnip::fit(cls_spec(), y ~ ., d)
  fit_xy <- parsnip::fit_xy(cls_spec(), d[c("a", "g")], d$y)
  # A missing column is found by 'parsnip', so the error has no class of ours.
  expect_error(predict(fit, d["a"]))
  expect_error(predict(fit_xy, d["a"]))
  expect_error(predict(parsnip::extract_fit_engine(fit), d["a"]),
               class = "ngboostr_error_missing_columns")
  bad <- d
  bad$g <- factor("w")
  # 'parsnip' looks at the new data first. Up to 1.6.0 a new level is an error;
  # from 1.7.0 it becomes `NA`, with a warning. It must never pass unnoticed.
  outcome <- function(model) {
    tryCatch({
      predict(model, bad, type = "prob")
      "silent"
    }, warning = function(w) "signalled", error = function(e) "signalled")
  }
  expect_equal(outcome(fit), "signalled")
  expect_equal(outcome(fit_xy), "signalled")
  expect_error(predict(parsnip::extract_fit_engine(fit), bad, type = "prob"),
               class = "ngboostr_error_new_levels")
})

test_that("ngboost_fit_xy() checks its input", {
  x <- mtcars[c("wt", "hp")]
  fit <- ngboost_fit_xy(x, mtcars$mpg, n_estimators = 5)
  expect_s3_class(fit, "ngboostr")
  expect_equal(fit$train_loss, ngboost(x, mtcars$mpg, n_estimators = 5)$train_loss)
  expect_error(ngboost_fit_xy(1:3, 1:3), class = "ngboostr_error_bad_data")
  expect_error(ngboost_fit_xy(x), class = "ngboostr_error_bad_response")
  expect_error(ngboost_fit_xy(x, mtcars$mpg[-1]), class = "ngboostr_error_bad_response")
  expect_error(ngboost_fit_xy(x, replace(mtcars$mpg, 2, NA)),
               class = "ngboostr_error_bad_response")
  expect_snapshot(error = TRUE, {
    ngboost_fit_xy(x, mtcars$mpg, trees = 5)
    ngboost_fit_xy(x, mtcars$mpg, minibatch_frac = 20)
  })
})

test_that("registration from scratch gives the same tables", {
  env <- parsnip::get_model_env()
  tables <- grep("^boost_tree", ls(env), value = TRUE)
  before <- mget(tables, envir = env)
  on.exit(for (nm in tables) assign(nm, before[[nm]], envir = env))

  without <- before
  for (nm in tables) {
    tab <- before[[nm]]
    if (is.data.frame(tab) && "engine" %in% names(tab)) {
      without[[nm]] <- tab[tab$engine != "ngboostr", ]
      assign(nm, without[[nm]], envir = env)
    }
  }
  expect_false("ngboostr" %in% parsnip::get_from_env("boost_tree")$engine)

  expect_true(ngb_register_parsnip())
  for (nm in tables) {
    tab <- get(nm, envir = env)
    if (is.data.frame(tab) && "engine" %in% names(tab)) {
      own <- function(x) x[x$engine == "ngboostr", ]
      expect_equal(nrow(tab), nrow(before[[nm]]), info = nm)
      expect_equal(own(tab), own(before[[nm]]), ignore_attr = TRUE, info = nm)
    }
  }
})
