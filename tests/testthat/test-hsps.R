test_that("predictions are matched to observations by site, participant and visit (#4)", {
  # Strategy: score once with predictions in the original order and once
  # with shuffled rows. Matching by identifiers must give identical scores,
  # and a visit without a prediction must stop with an error.

  # Simulated study: lab values and adverse event (ae) counts
  simulated <- make_scoring_data()
  # Observed data and model predictions
  data <- simulated$data
  pred <- simulated$pred

  # Score with predictions in the original row order
  scr <- hsps(data, pred, attributes = c("lab", "ae"))
  # Same predictions in random row order
  shuffled <- pred %>% slice_sample(prop = 1)
  # Score with the shuffled predictions
  scr_shuffled <- hsps(data, shuffled, attributes = c("lab", "ae"))
  # Site scores are identical
  expect_equal(scr$site_funnel, scr_shuffled$site_funnel)
  # Attribute scores are identical
  expect_equal(scr$attribute_scores, scr_shuffled$attribute_scores)

  # Predictions with the first visit missing
  pred_missing <- pred %>% slice(-1)
  # Scoring stops because one visit has no prediction
  expect_error(hsps(data, pred_missing, c("lab", "ae")),
               "no matching prediction")
})

test_that("standardized scores do not depend on measurement units (#4)", {
  # Strategy: score once with lab in its original unit and once with lab
  # multiplied by 1000 in both data and predictions. Standardization must
  # give identical site z-scores.

  # Simulated study: lab values and adverse event (ae) counts
  simulated <- make_scoring_data()
  # Observed data and model predictions
  data <- simulated$data
  pred <- simulated$pred

  # Score in the original unit
  scr <- hsps(data, pred, attributes = c("lab", "ae"))
  # lab observations in a unit 1000 times smaller
  data <- data %>% mutate(lab = lab * 1000)
  # lab predictions in the same unit
  pred <- pred %>% mutate(lab = lab * 1000)
  # Score in the new unit
  scr_rescaled <- hsps(data, pred, attributes = c("lab", "ae"))
  # Site z-scores do not change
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

test_that("funnel and ecdf scoring use the same residuals (#4)", {
  # Strategy: score the same data and predictions with both methods. Both
  # results must hold the same residuals and visit deviation scores; only
  # the site scoring differs.

  # Simulated study: lab values and adverse event (ae) counts
  simulated <- make_scoring_data()
  # Observed data and model predictions
  data <- simulated$data
  pred <- simulated$pred

  # Funnel scoring
  scr_funnel <- hsps(data, pred, c("lab", "ae"))
  # ECDF scoring of the same data and predictions
  scr_ecdf <- hsps(data, pred, c("lab", "ae"), method = "ecdf", q = 0.9)
  # The funnel result is a funnel scoring result
  expect_s3_class(scr_funnel, c("hsps_funnel", "hsps"), exact = TRUE)
  # The ECDF result is an ECDF scoring result
  expect_s3_class(scr_ecdf, c("hsps_ecdf", "hsps"), exact = TRUE)
  # Both hold the same signed residuals
  expect_equal(scr_funnel$residuals, scr_ecdf$residuals)
  # Both give the same visit deviation scores
  expect_equal(as.data.frame(scr_funnel), as.data.frame(scr_ecdf))
})

test_that("funnel and ecdf results hold their own scores and options", {
  simulated <- make_scoring_data()
  data <- simulated$data
  pred <- simulated$pred
  scr_funnel <- hsps(data, pred, c("lab", "ae"))
  scr_ecdf <- hsps(data, pred, c("lab", "ae"), method = "ecdf", q = 0.9)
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

test_that("hsps validator requires a data reference", {
  simulated <- make_scoring_data()
  scr <- hsps(simulated$data, simulated$pred, c("lab", "ae"))
  scr$data_ref <- list()
  expect_error(validate_hsps(scr), "hsps_dataref")
})

test_that("a visit with a missing value is scored on its observed attributes (#9)", {
  # Strategy: remove the lab value of one visit. Its lab residual and
  # contribution must be missing, the visit must count one observed
  # attribute, and its score must be the adverse event contribution
  # rescaled to both attributes, i.e. doubled.

  # Simulated study: lab values and adverse event (ae) counts
  simulated <- make_scoring_data()
  # Observed data and model predictions
  data <- simulated$data
  pred <- simulated$pred

  # Remove the lab value of participant p001 at visit 1
  data <- data %>%
    mutate(lab = if_else(subject_id == "p001" & visit == 1L, NA_real_, lab))

  # Score both attributes
  scr <- hsps(data, pred, attributes = c("lab", "ae"))

  # Visit deviation score of p001 at visit 1
  p001_visit1 <- as.data.frame(scr, patient_id = "p001") %>%
    filter(visit == 1L)
  # The lab residual is missing
  expect_true(is.na(p001_visit1$resid_lab))
  # The lab contribution is missing
  expect_true(is.na(p001_visit1$contrib_lab))
  # Only one attribute (ae) is observed
  expect_equal(p001_visit1$n_observed, 1L)
  # The score is the ae contribution rescaled from 1 to 2 attributes
  expect_equal(p001_visit1$score, p001_visit1$contrib_ae * 2)
})

test_that("a visit without any observed value is not scored or counted (#9)", {
  # Strategy: remove all values of one visit of participant p001 at site01.
  # The visit must keep a missing score; the funnel exposure of site01 and
  # the number of visits of p001 in the empirical quantile scoring must
  # both drop by one.

  # Simulated study: lab values and adverse event (ae) counts
  simulated <- make_scoring_data()
  # Observed data and model predictions
  data <- simulated$data
  pred <- simulated$pred

  # Number of visits of site01
  site01_n_visits <- data %>%
    filter(site_id == "site01") %>%
    nrow()
  # p001 (site01) has no lab value at visit 1
  data <- data %>%
    mutate(lab = if_else(subject_id == "p001" & visit == 1L, NA_real_, lab))
  # and no adverse event count at visit 1
  data <- data %>%
    mutate(ae = if_else(subject_id == "p001" & visit == 1L, NA_integer_, ae))

  # Score with funnels and with empirical quantiles
  scr_funnel <- hsps(data, pred, attributes = c("lab", "ae"))
  scr_ecdf <- hsps(data, pred, attributes = c("lab", "ae"), method = "ecdf")

  # Visit deviation score of p001 at visit 1
  p001_visit1_score <- as.data.frame(scr_funnel, patient_id = "p001") %>%
    filter(visit == 1L) %>%
    pull(score)
  # The visit has no score
  expect_true(is.na(p001_visit1_score))

  # Funnel exposure of site01
  site01_exposure <- scr_funnel$site_funnel %>%
    filter(site_id == "site01") %>%
    pull(exposure)
  # The unscored visit is not counted
  expect_equal(site01_exposure, site01_n_visits - 1L)

  # Number of visits of p001 in the empirical quantile scoring
  p001_n_visits <- scr_ecdf$patient_scores %>%
    filter(patient_id == "p001") %>%
    pull(n_visits)
  # 3 of its 4 visits are scored
  expect_equal(p001_n_visits, 3L)
})
