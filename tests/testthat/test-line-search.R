test_that("line search returns a scale that lowers the score", {
  d <- ngb_get_dist("normal")
  set.seed(1); y <- rnorm(50, 2)
  theta <- matrix(c(0, 0), 50, 2, byrow = TRUE, dimnames = list(NULL, d$params))
  step <- ngb_score(d, theta, y)
  rho <- ngb_line_search(d, theta, step, y)
  expect_gt(rho, 0)
  expect_lt(mean(d$score(theta - rho * step, y)), mean(d$score(theta, y)))
})

test_that("line search with a zero step stops through tol and is finite", {
  d <- ngb_get_dist("normal")
  set.seed(2); y <- rnorm(20)
  theta <- matrix(c(0, 0), 20, 2, byrow = TRUE, dimnames = list(NULL, d$params))
  step <- matrix(0, 20, 2)
  rho <- ngb_line_search(d, theta, step, y)
  expect_true(is.finite(rho))
  expect_gt(rho, 0)
})

test_that("line search halves a step that overshoots", {
  d <- ngb_get_dist("normal")
  y <- c(0.9, 1.1, 1)
  theta <- matrix(c(0, 0), 3, 2, byrow = TRUE, dimnames = list(NULL, d$params))
  step <- cbind(rep(-50, 3), rep(0, 3))
  rho <- ngb_line_search(d, theta, step, y)
  expect_lt(rho, 1)
  expect_lt(mean(d$score(theta - rho * step, y)), mean(d$score(theta, y)))
})
