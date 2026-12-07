test_that("hsps matches rows by identifiers (#1)", {
  simulated <- make_scoring_data()
  data <- simulated$data
  pred <- simulated$pred
  scr <- hsps(data, pred, attributes = c("lab", "ae"))
  shuffled <- pred %>% slice_sample(prop = 1)
  scr_shuffled <- hsps(data, shuffled, attributes = c("lab", "ae"))
  expect_s3_class(scr, "hsps")
  expect_equal(scr$site_funnel, scr_shuffled$site_funnel)
  expect_equal(scr$attribute_scores, scr_shuffled$attribute_scores)
  expect_error(hsps(data, pred[-1, ], c("lab", "ae")),
               "no matching prediction")
})

test_that("standardize makes scores unit-invariant (#1)", {
  simulated <- make_scoring_data()
  data <- simulated$data
  pred <- simulated$pred
  scr <- hsps(data, pred, attributes = c("lab", "ae"))
  data <- data %>% mutate(lab = lab * 1000)
  pred <- pred %>% mutate(lab = lab * 1000)
  scr_rescaled <- hsps(data, pred, attributes = c("lab", "ae"))
  expect_equal(scr$site_funnel$z, scr_rescaled$site_funnel$z)
})

test_that("perfect predictions produce no flags (#2)", {
  # Strategy: score the data against itself, so there is no deviation
  # anywhere. All z-scores must be 0 and nothing may be flagged at any level.

  # Simulated study: lab values and adverse event (ae) counts
  data <- make_scoring_data()$data

  # Score with predictions equal to the observed data (no deviation at all)
  scr <- hsps(data, predictions = data, attributes = c("lab", "ae"))

  # Site deviation z-scores are all 0
  expect_true(all(scr$site_funnel$z == 0))
  # Participant deviation z-scores are all 0
  expect_true(all(scr$patient_funnel$z == 0))
  # Attribute-site z-scores are all 0
  expect_true(all(scr$attribute_scores$z == 0))
  # Attribute-participant z-scores are all 0
  expect_true(all(scr$patient_attribute_scores$z == 0))

  # No site is flagged
  expect_false(any(scr$flags$flagged))
  # No participant is flagged
  expect_true(all(scr$patient_funnel$flag == 0L))
  # No site is flagged for any attribute
  expect_true(all(scr$attribute_scores$flag == 0L))
  # No participant is flagged for any attribute
  expect_true(all(scr$patient_attribute_scores$flag == 0L))
})

test_that("hsps method selects funnel or ecdf scoring of the same residuals", {
  simulated <- make_scoring_data()
  data <- simulated$data
  pred <- simulated$pred
  scr_funnel <- hsps(data, pred, c("lab", "ae"))
  scr_ecdf <- hsps(data, pred, c("lab", "ae"), method = "ecdf", q = 0.9)
  expect_s3_class(scr_funnel, c("hsps_funnel", "hsps"), exact = TRUE)
  expect_s3_class(scr_ecdf, c("hsps_ecdf", "hsps"), exact = TRUE)
  expect_equal(scr_funnel$residuals, scr_ecdf$residuals)
  expect_equal(as.data.frame(scr_funnel), as.data.frame(scr_ecdf))
  expect_true("flag" %in% names(scr_funnel$flags))
  first_threshold <- scr_ecdf$flags %>% slice(1) %>% pull(threshold)
  expect_equal(first_threshold, scr_ecdf$threshold$alpha)
  expect_equal(nrow(scr_ecdf$site_scores), nrow(scr_funnel$site_funnel))
  expect_null(scr_funnel$site_scores)
  expect_null(scr_ecdf$site_funnel)
  expect_output(print(scr_funnel), "funnel \\(exposure")
  expect_output(print(scr_ecdf), "ecdf \\(g1: mean")
  expect_s3_class(plot(scr_ecdf), "ggplot")
  expect_error(hsps(data, pred, c("lab", "ae"), g1 = "max"),
               "unused argument")
  expect_error(hsps(data, pred, c("lab", "ae"), method = "ecdf",
                    exposure = "patients"), "unused argument")
})

test_that("hsps stores residuals and recomputes visit level without data", {
  simulated <- make_scoring_data()
  data <- simulated$data
  pred <- simulated$pred
  scr <- hsps(data, pred, attributes = c("lab", "ae"))
  expect_null(scr$predictions_ref)
  expect_named(scr$counts, c("sites", "patients", "visits"))
  expect_equal(nrow(scr$residuals), nrow(data))
  observed_lab <- data %>% select(patient_id = subject_id, visit, lab)
  check <- scr$residuals %>%
    left_join(observed_lab, by = c("patient_id", "visit"))
  expect_equal(check$resid_lab, (check$lab - 100) / stats::sd(data$lab))
  vd <- as.data.frame(scr)
  expect_equal(nrow(vd), nrow(data))
  expect_true(all(c("score", "contrib_lab", "resid_ae") %in% names(vd)))
  expect_equal(unique(as.data.frame(scr, site_id = "site01")$site_id),
               "site01")
  expect_equal(unique(as.data.frame(scr, patient_id = "p001")$patient_id),
               "p001")
  expect_error(as.data.frame(scr, patient_id = "nope"), "Unknown patients")

  scr_identity <- hsps(data, pred, c("lab", "ae"), weight = "identity")
  site_means <- as.data.frame(scr_identity) %>%
    summarise(mean_log1p = mean(log1p(score)), .by = site_id)
  check <- scr_identity$site_funnel %>%
    left_join(site_means, by = "site_id")
  expect_equal(check$metric, check$mean_log1p)

  scr_mahalanobis <- hsps(data, pred, c("lab", "ae"), weight = "mahalanobis")
  site_means <- as.data.frame(scr_mahalanobis) %>%
    summarise(mean_log1p = mean(log1p(score)), .by = site_id)
  check <- scr_mahalanobis$site_funnel %>%
    left_join(site_means, by = "site_id")
  expect_equal(check$metric, check$mean_log1p)
})
