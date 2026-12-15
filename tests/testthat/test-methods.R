# ---- helpers ------------------------------------------------------------------
mtoy <- function(n = 60, seed = 12) {
  set.seed(seed)
  d <- data.frame(x = runif(n), z = rnorm(n))
  d$y <- rnorm(n, 2 * d$x, 0.3)
  d$pos <- exp(d$y)
  d$cnt <- rpois(n, exp(d$x))
  d$cls <- factor(ifelse(d$x + rnorm(n, 0, 0.3) > 0.5, "yes", "no"))
  d
}
mfits <- function() {
  d <- mtoy()
  list(
    normal = ngboost(y ~ x + z, d, n_estimators = 5, learning_rate = 0.1),
    lognormal = ngboost(pos ~ x + z, d, dist = "lognormal", n_estimators = 5,
                        learning_rate = 0.1),
    poisson = ngboost(cnt ~ x + z, d, dist = "poisson", n_estimators = 5,
                      learning_rate = 0.1),
    bernoulli = ngboost(cls ~ x + z, d, dist = "bernoulli", n_estimators = 5,
                        learning_rate = 0.1)
  )
}
with_validation <- function() {
  d <- mtoy(90)
  ngboost(y ~ x + z, d[1:60, ], n_estimators = 12, learning_rate = 0.1,
          validation_data = d[61:90, ])
}
no_iterations <- function() {
  suppressWarnings(ngboost(y ~ x, mtoy(), n_estimators = 20, tol = 1e6),
                   classes = "ngboostr_warning_no_iterations")
}

# ---- print ----------------------------------------------------------------------
test_that("print names the distribution and the iterations on every distribution", {
  fits <- mfits()
  labels <- c(normal = "Normal", lognormal = "LogNormal", poisson = "Poisson",
              bernoulli = "Bernoulli")
  for (nm in names(fits)) {
    expect_output(print(fits[[nm]]), labels[[nm]], fixed = TRUE)
    expect_output(print(fits[[nm]]), "5 used of 5 fitted", fixed = TRUE)
    expect_invisible(print(fits[[nm]]))
  }
  expect_output(print(fits$bernoulli), "no, yes", fixed = TRUE)
  expect_false(any(grepl("Classes", capture.output(print(fits$normal)))))
})

test_that("print returns its argument invisibly", {
  fit <- mfits()$normal
  out <- withVisible(capture.output(res <- print(fit)))
  expect_identical(res, fit)
})

test_that("print shows validation loss at best_iter and handles no iterations", {
  fit <- with_validation()
  out <- capture.output(print(fit))
  expect_true(any(grepl("Val. loss", out)))
  expect_false(any(grepl("Val. loss", capture.output(print(mfits()$normal)))))
  expect_output(print(no_iterations()), "0 used of 0 fitted", fixed = TRUE)
})

test_that("print and summary output is stable", {
  fits <- mfits()
  expect_snapshot(print(fits$normal))
  expect_snapshot(print(fits$bernoulli))
  expect_snapshot(print(with_validation()))
  expect_snapshot(print(no_iterations()))
  expect_snapshot(summary(fits$normal))
  expect_snapshot(summary(fits$poisson))
})

# ---- summary --------------------------------------------------------------------
test_that("summary returns a classed object with the importance", {
  fit <- mfits()$normal
  s <- summary(fit)
  expect_s3_class(s, "summary.ngboostr")
  expect_equal(s$importance, ngboostr_importance(fit))
  expect_identical(s$object, fit)
  expect_output(print(s), "loc", fixed = TRUE)
  expect_invisible(print(s))
})

test_that("summary shows at most the top 5 variables per parameter", {
  set.seed(3)
  d <- as.data.frame(matrix(rnorm(80 * 7), 80, 7))
  d$y <- d$V1 + rnorm(80, 0, 0.3)
  fit <- ngboost(y ~ ., d, n_estimators = 5, learning_rate = 0.1)
  out <- capture.output(print(summary(fit)))
  expect_equal(sum(grepl("^ +V[1-7] ", out)), 10)
})

test_that("summary of a fit with no iterations prints", {
  expect_output(print(summary(no_iterations())), "loc", fixed = TRUE)
})

# ---- plot -----------------------------------------------------------------------
test_that("plot runs silently and returns its argument invisibly", {
  fit <- mfits()$normal
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  expect_silent(plot(fit))
  expect_invisible(plot(fit))
  expect_identical(plot(fit), fit)
})

test_that("plot draws validation data and passes ... to plot()", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  fit <- with_validation()
  expect_silent(plot(fit))
  expect_silent(plot(fit, main = "Losses", col = "red", xlab = "Round"))
  expect_silent(plot(mfits()$normal, ylim = c(0, 5)))
})

test_that("plot errors when there are no iterations", {
  fit <- no_iterations()
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  expect_error(plot(fit), class = "ngboostr_error_no_iterations")
  expect_snapshot(plot(fit), error = TRUE)
})
