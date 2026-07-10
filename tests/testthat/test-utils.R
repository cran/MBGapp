# Tests for the (non-exported) helper functions in R/utils.R that back the
# bundled Shiny application. The Shiny interface itself cannot be checked
# automatically, so these unit tests guard the underlying logic against
# breaking changes in R or the packages MBGapp depends on.

test_that("create_formula joins response and covariates", {
  expect_equal(
    deparse(MBGapp:::create_formula("prev", c("elev", "temp"))),
    "prev ~ elev + temp"
  )
  expect_s3_class(MBGapp:::create_formula("y", "x"), "formula")
  # A single covariate produces a one-term formula.
  expect_equal(deparse(MBGapp:::create_formula("y", "x")), "y ~ x")
})

test_that("create_labels builds interval labels", {
  expect_equal(
    MBGapp:::create_labels(c(0, 10, 20, 30)),
    c("0 - 10", "10 - 20", "20 - 30")
  )
  # Open-ended first and last categories.
  labs <- MBGapp:::create_labels(c(0, 10, 20), greater = TRUE, smaller = TRUE)
  expect_match(labs[1], "^<")
  expect_match(labs[length(labs)], "^\u2265")
})

test_that("return_formula substitutes non-linear terms", {
  # With no non-linear terms the plain formula is returned.
  expect_equal(
    deparse(MBGapp:::return_formula("y", c("elev", "temp"), NULL)),
    "y ~ elev + temp"
  )
  # A covariate referenced inside nl_terms is replaced by that term.
  expect_equal(
    deparse(MBGapp:::return_formula("y", c("elev", "temp"), "poly(elev, 2)")),
    "y ~ poly(elev, 2) + temp"
  )
  # A covariate that is not referenced is left untouched.
  expect_equal(
    deparse(MBGapp:::return_formula("y", c("elev", "temp"), "poly(rain, 2)")),
    "y ~ elev + temp"
  )
})

test_that("return_formula2 splits non-linear terms on '+'", {
  expect_equal(
    deparse(MBGapp:::return_formula2("y", c("elev", "temp"), "poly(elev, 2)")),
    "y ~ poly(elev, 2) + temp"
  )
})

test_that("drop_formula_term returns single-covariate formulas", {
  res <- MBGapp:::drop_formula_term(prev ~ elev + temp, c("elev", "temp"))
  expect_named(res, c("elev", "temp"))
  expect_true(all(vapply(res, inherits, logical(1), "formula")))
  # Each extracted covariate is renamed to 'x'.
  expect_equal(deparse(res[["elev"]]), "y ~ x")
  expect_equal(deparse(res[["temp"]]), "y ~ x")
})
