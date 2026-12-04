test_that("tree learner fits and predicts a numeric vector", {
  set.seed(1)
  X <- data.frame(a = runif(60), b = factor(sample(c("u", "v"), 60, TRUE)))
  g <- ifelse(X$a > 0.5, 1, -1)
  tree <- ngb_tree_learner(max_depth = 2L)
  m <- tree$fit(X, g)
  p <- tree$predict(m, X)
  expect_type(p, "double")
  expect_length(p, 60)
  expect_null(names(p))
  expect_equal(p, g)
  expect_null(m$where)
  expect_null(m$y)
  expect_null(m$call)
})

test_that("tree learner copes with a predictor called .g and odd names", {
  set.seed(2)
  X <- data.frame(.g = runif(40), `log(x)` = runif(40), check.names = FALSE)
  g <- as.numeric(X$.g > 0.5)
  tree <- ngb_tree_learner()
  m <- tree$fit(X, g)
  expect_equal(tree$predict(m, X), g)
})

test_that("tree learner does not keep the training data alive", {
  tree <- ngb_tree_learner()
  X <- data.frame(a = runif(20))
  m <- tree$fit(X, runif(20))
  expect_identical(environment(stats::terms(m)), baseenv())
})

test_that("tree learner predicts with NA predictors and fits with them", {
  set.seed(3)
  X <- data.frame(a = c(runif(50), NA, NA), b = runif(52))
  g <- as.numeric(X$b > 0.5)
  tree <- ngb_tree_learner()
  m <- tree$fit(X, g)
  p <- tree$predict(m, data.frame(a = c(NA, 0.3), b = c(0.9, NA)))
  expect_length(p, 2)
  expect_false(anyNA(p))
})

test_that("tree learner respects max_depth", {
  set.seed(4)
  X <- data.frame(a = runif(100)); g <- rnorm(100)
  m <- ngb_tree_learner(max_depth = 1L)$fit(X, g)
  expect_lte(nrow(m$frame), 3)
})
