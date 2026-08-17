test_that("calibrate_threshold computes the ECDF q-quantile", {
  scores <- 1:10
  thr <- calibrate_threshold(scores, q = 0.9)
  expect_equal(thr$alpha, 9)
  expect_equal(thr$q, 0.9)
})

test_that("calibrate_threshold tunes q by cross-validation with labels", {
  set.seed(42)
  scores <- c(rnorm(18, 0, 1), rnorm(2, 5, 1))
  labels <- c(rep(0L, 18), rep(1L, 2))
  thr <- calibrate_threshold(scores, labels = labels, metric = "f1",
                             folds = 4)
  expect_true(!is.null(thr$cv))
  expect_true(thr$q > 0.5 && thr$q <= 0.995)
  expect_true(thr$alpha >= quantile(scores, 0.5, type = 1))
})

test_that("flag_sites flags scores above alpha", {
  site <- data.frame(site_id = c("a", "b", "c"), E_site = c(1, 5, 10))
  flags <- flag_sites(site, alpha = 6)
  expect_s3_class(flags, "qtldeep_flags")
  expect_equal(flags$flagged, c(FALSE, FALSE, TRUE))
  thr <- calibrate_threshold(site$E_site, q = 0.5)
  flags2 <- flag_sites(site, thr)
  expect_equal(flags2$flagged, site$E_site > thr$alpha)
})

test_that("recalibrate_rolling down-weights history", {
  history <- rep(1, 20)
  new <- rep(10, 20)
  thr <- recalibrate_rolling(history, new, q = 0.9, prior_weight = 0.1)
  expect_equal(thr$alpha, 10)
  thr2 <- recalibrate_rolling(history, new, q = 0.5, prior_weight = 10)
  expect_equal(thr2$alpha, 1)
})
