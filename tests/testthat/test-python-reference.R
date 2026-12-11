# Reference tests: the mean test-set negative log-likelihood of ngboostr must be
# close to the one of the Python 'ngboost' package, fitted with the same
# default hyperparameters (500 trees, learning rate 0.01) on the same split.
# The fixture holds only the Python numbers; the data are regenerated here.

ref <- readRDS(test_path("fixtures", "python-reference.rds"))

boston_split <- function() {
  d <- MASS::Boston
  set.seed(2026)
  tr <- sample.int(nrow(d), round(0.8 * nrow(d)))
  # Row order matters: rpart breaks tied splits by order, and Python sees the original order.
  list(train = d[sort(tr), ], test = d[-tr, ])
}

poisson_split <- function() {
  set.seed(11)
  n <- 1000
  x1 <- stats::runif(n)
  x2 <- stats::runif(n)
  y <- stats::rpois(n, exp(0.5 + x1 - x2))
  d <- data.frame(x1 = x1, x2 = x2, y = y)
  list(train = d[1:800, ], test = d[801:1000, ])
}

pima_split <- function() {
  list(train = MASS::Pima.tr, test = MASS::Pima.te)
}

# Mean test negative log-likelihood of a fit, from the predicted parameters.
nll_test <- function(fit, test, y, density) {
  p <- predict(fit, test, type = "params")
  mean(-density(y, p))
}

check_reference <- function(case, nll_r) {
  nll_py <- ref$nll_py[ref$case == case]
  limit <- nll_py * 1.10 + 0.05
  expect_true(
    nll_r <= limit,
    info = sprintf("case = %s: nll_R = %.4f, nll_py = %.4f, limit = %.4f",
                   case, nll_r, nll_py, limit)
  )
}

test_that("the fixture describes the four reference cases", {
  expect_setequal(ref$case, c("normal", "lognormal", "poisson", "bernoulli"))
  expect_true(all(c("case", "nll_py", "n_train", "n_test", "seed") %in% names(ref)))
  expect_true(all(is.finite(ref$nll_py)))
})

test_that("normal matches Python NGBoost on Boston", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  s <- boston_split()
  fit <- ngboost(medv ~ ., data = s$train, dist = "normal")
  nll_r <- nll_test(fit, s$test, s$test$medv,
                    function(y, p) stats::dnorm(y, p$mean, p$sd, log = TRUE))
  check_reference("normal", nll_r)
})

test_that("lognormal matches Python NGBoost on Boston", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  s <- boston_split()
  fit <- ngboost(medv ~ ., data = s$train, dist = "lognormal")
  nll_r <- nll_test(fit, s$test, s$test$medv,
                    function(y, p) stats::dlnorm(y, p$meanlog, p$sdlog, log = TRUE))
  check_reference("lognormal", nll_r)
})

test_that("poisson matches Python NGBoost on simulated counts", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  s <- poisson_split()
  fit <- ngboost(y ~ x1 + x2, data = s$train, dist = "poisson")
  nll_r <- nll_test(fit, s$test, s$test$y,
                    function(y, p) stats::dpois(y, p$rate, log = TRUE))
  check_reference("poisson", nll_r)
})

test_that("bernoulli matches Python NGBoost on Pima", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  s <- pima_split()
  fit <- ngboost(type ~ ., data = s$train, dist = "bernoulli")
  nll_r <- nll_test(fit, s$test, as.integer(s$test$type == "Yes"),
                    function(y, p) stats::dbinom(y, 1, p$prob, log = TRUE))
  check_reference("bernoulli", nll_r)
})
