test_that("the package is installed with a valid version number", {
  version <- utils::packageVersion("ngboostr")
  expect_s3_class(version, "package_version")
  expect_true(version >= "0.0.0.9000")
})
