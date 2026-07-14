library(survey)
library(testthat)

## Regression test for transform.xdesign
## Bug: the method declared formal arg `_data` (matching the base
## `transform` generic) but its body referenced the unbound name
## `object`, so every call crashed. The fix delegates to update.xdesign,
## matching every other transform.* method in the package.

test_that("transform.xdesign runs without error and mutates the design", {
  data(salamander)
  xsalamander <- xdesign(id = list(~Male, ~Female), data = salamander,
                         overlap = "unbiased")

  ## Previously failed with: object 'object' not found
  xs2 <- expect_no_error(transform(xsalamander, idx = seq_along(Male)))

  ## class is preserved
  expect_s3_class(xs2, "xdesign")
  expect_s3_class(xs2, "xdesign_adjacency")

  ## the new variable is present in the underlying design variables
  expect_true("idx" %in% names(xs2$design$variables))
  expect_equal(xs2$design$variables$idx, seq_len(nrow(salamander)))

  ## original object is not mutated in place
  expect_false("idx" %in% names(xsalamander$design$variables))
})

test_that("transform.xdesign is consistent with update.xdesign", {
  data(salamander)
  xsalamander <- xdesign(id = list(~Male, ~Female), data = salamander,
                         overlap = "unbiased")

  xt <- transform(xsalamander, idx = seq_along(Male))
  xu <- update(xsalamander, idx = seq_along(Male))

  ## transform should delegate to update; variables must match
  expect_equal(xt$design$variables$idx, xu$design$variables$idx)
  expect_equal(xt$design$variables, xu$design$variables)
})
