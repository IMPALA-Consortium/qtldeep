test_that("validators name the missing fields", {
  expect_error(validate_hsps(list()), "Invalid `hsps` object; missing: method")
})
