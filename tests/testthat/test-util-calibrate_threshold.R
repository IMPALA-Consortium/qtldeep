test_that("calibrate_threshold computes the ECDF q-quantile", {
  scores <- 1:10
  thr <- calibrate_threshold(scores, q = 0.9)
  expect_equal(thr$alpha, 9)
  expect_equal(thr$q, 0.9)
})

test_that("threshold quantile is tuned by cross-validation against known site labels (#3)", {
  # Strategy: 18 normal sites and 2 known anomalous sites with clearly
  # higher scores. Tuning the quantile by cross-validation must give a
  # threshold that flags exactly the two anomalous sites.

  # Fix the random numbers so the test is reproducible
  set.seed(42)
  # 18 normal site scores and 2 clearly higher anomalous ones
  scores <- c(rnorm(18, 0, 1), rnorm(2, 5, 1))
  # Known labels: 1 marks an anomalous site
  labels <- c(rep(0L, 18), rep(1L, 2))

  # Tune the quantile by 4-fold cross-validation, maximising F1
  thr <- calibrate_threshold(scores, labels = labels, metric = "f1",
                             folds = 4)
  # The cross-validation curve is kept
  expect_false(is.null(thr$cv))
  # The tuned quantile lies on the searched grid
  expect_true(thr$q > 0.5 && thr$q <= 0.995)
  # Sites above the tuned threshold are exactly the anomalous ones
  expect_equal(scores > thr$alpha, labels == 1L)
})

test_that("named labels are matched to sites by name, not position", {
  set.seed(42)
  scores <- c(rnorm(18, 0, 1), rnorm(2, 5, 1))
  site_ids <- sprintf("site%02d", 1:20)
  names(scores) <- site_ids
  labels <- c(rep(FALSE, 18), rep(TRUE, 2))
  names(labels) <- site_ids
  set.seed(1)
  thr_ordered <- calibrate_threshold(scores, labels = labels, folds = 4)
  set.seed(1)
  thr_shuffled <- calibrate_threshold(scores, labels = rev(labels),
                                      folds = 4)
  expect_equal(thr_shuffled$q, thr_ordered$q)
  expect_equal(thr_shuffled$alpha, thr_ordered$alpha)
  expect_error(calibrate_threshold(scores, labels = labels[-1], folds = 4),
               "no entry for sites: site01")
  expect_error(calibrate_threshold(unname(scores), labels = unname(labels[-1]),
                                   folds = 4),
               "one entry per site")
})

test_that("flag_sites flags scores above alpha", {
  site <- data.frame(site_id = c("a", "b", "c"), E_site = c(1, 5, 10))
  flags <- flag_sites(site, alpha = 6)
  expect_s3_class(flags, "hsps_flags")
  expect_equal(flags$flagged, c(FALSE, FALSE, TRUE))
  thr <- calibrate_threshold(site$E_site, q = 0.5)
  flags2 <- flag_sites(site, thr)
  expect_equal(flags2$flagged, site$E_site > thr$alpha)
})

test_that("calibrate_threshold defaults to q = 0.95", {
  expect_message(thr <- calibrate_threshold(1:20), "default q = 0.95")
  expect_equal(thr$q, 0.95)
})

test_that("thresholds and flags print and validate", {
  thr <- calibrate_threshold(1:10, q = 0.9)
  expect_output(print(thr), "alpha: 9")
  set.seed(42)
  thr_tuned <- calibrate_threshold(c(1:18, 50, 60),
                                   labels = c(rep(0L, 18), 1L, 1L),
                                   folds = 4)
  expect_output(print(thr_tuned), "CV-tuned")
  flags <- flag_sites(data.frame(site_id = c("a", "b"), E_site = c(1, 10)),
                      thr)
  expect_output(print(flags), "1 of 2 sites flagged")
  no_flags <- flag_sites(data.frame(site_id = c("a", "b"), E_site = c(1, 2)),
                         thr)
  expect_output(print(no_flags), "0 of 2 sites flagged")
  bad_threshold <- new_hsps_threshold(list(alpha = 1, q = 2, metric = "f1",
                                           cv = NULL, n_sites = 1L))
  expect_error(validate_hsps_threshold(bad_threshold), "in \\(0, 1\\)")
  bad_flags <- new_hsps_flags(data.frame(site_id = "a", score = 1,
                                         threshold = 0, flagged = "yes"))
  expect_error(validate_hsps_flags(bad_flags), "must be logical")
})
