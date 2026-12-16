test_that("recalibrate_rolling down-weights history", {
  history <- rep(1, 20)
  new <- rep(10, 20)
  thr <- recalibrate_rolling(history, new, q = 0.9, prior_weight = 0.1)
  expect_equal(thr$alpha, 10)
  thr2 <- recalibrate_rolling(history, new, q = 0.5, prior_weight = 10)
  expect_equal(thr2$alpha, 1)
})
