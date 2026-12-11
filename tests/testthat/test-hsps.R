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

test_that("standardized scores do not depend on measurement units (#4, #19)", {
  # Strategy: score once with lab in its original unit and once with lab
  # multiplied by 1000 in both data and predictions. Standardization must
  # give identical site z-scores. The default scoring method of continuous
  # attributes, sd, divides residuals by the standard deviation of the
  # observed values, which removes the unit.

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
  scr_ecdf <- hsps(data, pred, c("lab", "ae"),
                   method = quantile_threshold(q = 0.9))
  # The funnel result is a funnel scoring result
  expect_s3_class(scr_funnel, c("hsps_funnel", "hsps"), exact = TRUE)
  # The ECDF result is an ECDF scoring result
  expect_s3_class(scr_ecdf, c("hsps_ecdf", "hsps"), exact = TRUE)
  # Both hold the same signed residuals
  expect_equal(scr_funnel$residuals, scr_ecdf$residuals)
  # Both give the same visit deviation scores
  expect_equal(as.data.frame(scr_funnel), as.data.frame(scr_ecdf))
})

test_that("a scoring result keeps the settings object of its scoring method (#21)", {
  # Strategy: score once with funnel settings and once with empirical
  # quantile settings that leave g2 to be chosen. Each result must hold the
  # settings object it was scored with, the quantile settings with the g2
  # that was used.

  # Simulated study: lab values and adverse event (ae) counts
  simulated <- make_scoring_data()
  data <- simulated$data
  pred <- simulated$pred
  # Funnel settings with participant exposure
  funnel_settings <- funnel(exposure = "patients")
  # Empirical quantile settings without g2
  quantile_settings <- quantile_threshold(q = 0.9)

  # Score with each
  scr_funnel <- hsps(data, pred, c("lab", "ae"), method = funnel_settings)
  scr_ecdf <- hsps(data, pred, c("lab", "ae"), method = quantile_settings)

  # The funnel result keeps its settings unchanged
  expect_identical(scr_funnel$method, funnel_settings)
  # The quantile result keeps its settings class
  expect_s3_class(scr_ecdf$method, "settings_quantile_threshold")
  # with the g2 that was chosen
  expect_true(scr_ecdf$method$g2 %in% c("mean", "trimmed", "median"))
  # and q as given
  expect_equal(scr_ecdf$method$q, 0.9)
})

test_that("funnel and ecdf results hold their own scores and options", {
  simulated <- make_scoring_data()
  data <- simulated$data
  pred <- simulated$pred
  scr_funnel <- hsps(data, pred, c("lab", "ae"))
  scr_ecdf <- hsps(data, pred, c("lab", "ae"),
                   method = quantile_threshold(q = 0.9))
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
  expect_error(quantile_threshold(exposure = "patients"), "unused argument")
  expect_error(hsps(data, pred, c("lab", "ae"), method = "ecdf"),
               "funnel\\(\\) or quantile_threshold\\(\\)")
  expect_output(print(funnel()), "funnel settings")
  expect_output(print(quantile_threshold(q = 0.9)), "q: 0.9")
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

test_that("hsps validator requires a data reference and scoring settings", {
  simulated <- make_scoring_data()
  scr <- hsps(simulated$data, simulated$pred, c("lab", "ae"))
  scr_no_ref <- scr
  scr_no_ref$data_ref <- list()
  expect_error(validate_hsps(scr_no_ref), "hsps_dataref")
  scr_no_method <- scr
  scr_no_method$method <- "funnel"
  expect_error(validate_hsps(scr_no_method), "scoring settings")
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
  scr_ecdf <- hsps(data, pred, attributes = c("lab", "ae"),
                   method = quantile_threshold())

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

test_that("a doubling counts the same at low and high values of a skewed attribute (#12, #19)", {
  # Strategy: two participants are each observed at twice their prediction,
  # one at a low level (10 vs 5) and one at a high level (200 vs 100).
  # Scored as skewed (transformation log), both residuals are the same log
  # ratio; scored as continuous (transformation none), the high
  # participant's residual is 20 times larger.

  # One visit per participant; p1 is low, p2 is high
  data <- data.frame(
    site_id = "site01",
    subject_id = c("p1", "p2", "p3", "p4"),
    visit = 1,
    alt = c(10, 200, 30, 50)
  )
  # Predictions: p1 and p2 are observed at twice their prediction
  pred <- data %>%
    mutate(alt = c(5, 100, 30, 50))
  # Score alt as skewed with offset 1, without standardizing
  scr_skewed <- hsps(data, pred, attributes = "alt", standardize = FALSE,
                     types = c(alt = "skewed"), offsets = c(alt = 1))
  # Score alt as continuous, without standardizing
  scr_continuous <- hsps(data, pred, attributes = "alt", standardize = FALSE)

  # Skewed residuals of p1 and p2
  p1_skewed <- scr_skewed$residuals %>%
    filter(patient_id == "p1") %>%
    pull(resid_alt)
  p2_skewed <- scr_skewed$residuals %>%
    filter(patient_id == "p2") %>%
    pull(resid_alt)
  # Each is the log ratio of observation and prediction (plus offset)
  expect_equal(p1_skewed, log(11 / 6))
  expect_equal(p2_skewed, log(201 / 101))
  # Both are close to log(2), the doubling
  expect_equal(c(p1_skewed, p2_skewed), rep(log(2), 2), tolerance = 0.15)

  # Continuous residuals of p1 and p2
  p1_continuous <- scr_continuous$residuals %>%
    filter(patient_id == "p1") %>%
    pull(resid_alt)
  p2_continuous <- scr_continuous$residuals %>%
    filter(patient_id == "p2") %>%
    pull(resid_alt)
  # On the data scale the high participant deviates 20 times more
  expect_equal(p2_continuous / p1_continuous, 20)
})

test_that("skewed scoring checks offsets, observations and predictions", {
  simulated <- make_scoring_data()
  data <- simulated$data
  pred <- simulated$pred
  types <- c(alt = "skewed")
  scr <- hsps(data, pred, c("lab", "alt"), types = types)
  smallest_alt <- data %>% pull(alt) %>% min()
  expect_equal(scr$params$offset, c(alt = smallest_alt / 2))
  expect_equal(scr$params$types, c(lab = "continuous", alt = "skewed"))
  expect_output(print(scr), "log scale: alt \\(offset")
  scr_given <- hsps(data, pred, c("lab", "alt"), types = types,
                    offsets = c(alt = 2))
  expect_equal(scr_given$params$offset, c(alt = 2))
  scr_plain <- hsps(data, pred, c("lab", "alt"))
  expect_length(scr_plain$params$offset, 0L)
  expect_false(any(grepl("log scale", capture.output(print(scr_plain)))))

  expect_error(hsps(data, pred, c("lab", "alt"), types = types,
                    offsets = c(lab = 1)), "not log-transformed: lab")
  expect_error(hsps(data, pred, c("lab", "alt"), types = types,
                    offsets = c(alt = 0)), "must be positive")
  expect_error(hsps(data, pred, "alt", types = c(lab = "skewed")),
               "not modelled: lab")
  negative_data <- data %>% mutate(alt = if_else(row_number() == 1L, -1, alt))
  expect_error(hsps(negative_data, pred, "alt", types = types),
               "negative observed values")
  zero_data <- data %>% mutate(alt = 0)
  expect_error(hsps(zero_data, pred, "alt", types = types),
               "no positive values")
  expect_no_error(hsps(zero_data, pred, "alt", types = types,
                       offsets = c(alt = 1)))
  negative_pred <- pred %>% mutate(alt = if_else(row_number() <= 2L, -5, alt))
  expect_warning(
    scr_clamped <- hsps(data, negative_pred, "alt", types = types),
    "2 predictions of `alt` below 0 were set to 0"
  )
  expect_false(anyNA(scr_clamped$residuals %>% pull(resid_alt)))
})

test_that("counts per visit are scored by residuals scaled with the expected count (#19)", {
  # Strategy: four visits with 0, 4, 8 and 2 events, each expected to have
  # 4. Typed as counts, the residuals are (observed - expected) /
  # sqrt(expected) = -2, 0, 2 and -1, without any standard deviation of the
  # data. The deviance residuals have the same signs.

  # Four participants at two sites with one visit each
  data <- data.frame(
    site_id = c("site01", "site01", "site02", "site02"),
    subject_id = c("p1", "p2", "p3", "p4"),
    visit = 1,
    n_ae = c(0, 4, 8, 2)
  )
  # Every visit is expected to have 4 events
  pred <- data %>%
    mutate(n_ae = 4)
  # Score n_ae as a count per visit
  scr <- hsps(data, pred, attributes = "n_ae", types = c(n_ae = "count"))

  # Residuals ordered by participant
  poisson_residuals <- scr$residuals %>%
    arrange(patient_id) %>%
    pull(resid_n_ae)
  # (observed - 4) / 2
  expect_equal(poisson_residuals, c(-2, 0, 2, -1))
  # The scoring method is stored with the scores
  n_ae_residuals <- scr$params$settings %>%
    pull(residuals)
  expect_equal(n_ae_residuals, "poisson")

  # Score the same counts with deviance residuals
  scr_deviance <- hsps(data, pred, attributes = "n_ae",
                       types = c(n_ae = "count"),
                       residuals = c(n_ae = "deviance"))
  # Signed square root of the Poisson deviance; 0 events give sqrt(2 * 4)
  deviance_residuals <- scr_deviance$residuals %>%
    arrange(patient_id) %>%
    pull(resid_n_ae)
  expect_equal(deviance_residuals,
               c(-sqrt(8), 0, sqrt(2 * (8 * log(2) - 4)),
                 -sqrt(2 * (2 * log(0.5) + 2))))
})

test_that("counts can be scored on the square-root scale (#19)", {
  # Strategy: four visits with 1, 4, 9 and 16 events, each expected to have
  # 4. On the square-root scale without standardizing, the residuals are
  # sqrt(observed) - 2 = -1, 0, 1 and 2.

  # Four participants at two sites with one visit each
  data <- data.frame(
    site_id = c("site01", "site01", "site02", "site02"),
    subject_id = c("p1", "p2", "p3", "p4"),
    visit = 1,
    n_ae = c(1, 4, 9, 16)
  )
  # Every visit is expected to have 4 events
  pred <- data %>%
    mutate(n_ae = 4)
  # Score n_ae on the square-root scale with plain differences
  scr <- hsps(data, pred, attributes = "n_ae", types = c(n_ae = "count"),
              transform = c(n_ae = "sqrt"), residuals = c(n_ae = "sd"),
              standardize = FALSE)

  # Residuals ordered by participant
  sqrt_residuals <- scr$residuals %>%
    arrange(patient_id) %>%
    pull(resid_n_ae)
  # sqrt(observed) - sqrt(4)
  expect_equal(sqrt_residuals, c(-1, 0, 1, 2))
})

test_that("binary attributes can be scored with Pearson residuals (#19)", {
  # Strategy: one of four visits has a dose reduction, each predicted with
  # probability 0.2. Pearson residuals divide observed minus predicted by
  # sqrt(0.2 * 0.8) = 0.4, giving 2 for the reduction and -0.5 otherwise.

  # Four participants at two sites with one visit each; p1 has a reduction
  data <- data.frame(
    site_id = c("site01", "site01", "site02", "site02"),
    subject_id = c("p1", "p2", "p3", "p4"),
    visit = 1,
    dose_reduced = c(TRUE, FALSE, FALSE, FALSE)
  )
  # Every visit has a predicted probability of 0.2
  pred <- data %>%
    mutate(dose_reduced = 0.2)
  # Score dose_reduced with Pearson residuals
  scr <- hsps(data, pred, attributes = "dose_reduced",
              residuals = c(dose_reduced = "pearson"))

  # Residuals ordered by participant
  pearson_residuals <- scr$residuals %>%
    arrange(patient_id) %>%
    pull(resid_dose_reduced)
  # (observed - 0.2) / 0.4
  expect_equal(pearson_residuals, c(2, -0.5, -0.5, -0.5))
  # print() shows the scoring method of dose_reduced
  expect_output(print(scr), "dose_reduced +binary +indicator +pearson")
})

test_that("Poisson scoring checks observations and predictions", {
  data <- data.frame(
    site_id = c("site01", "site01", "site02", "site02"),
    subject_id = c("p1", "p2", "p3", "p4"),
    visit = 1,
    n_ae = c(0, 4, 8, 2)
  )
  pred <- data %>% mutate(n_ae = 4)
  negative <- data %>% mutate(n_ae = -1)
  expect_error(hsps(negative, pred, "n_ae", types = c(n_ae = "count")),
               "negative observed values")
  expect_warning(hsps(data, mutate(pred, n_ae = -1), "n_ae",
                      types = c(n_ae = "count")),
                 "predictions of `n_ae` below 0")
})

test_that("a nominal attribute counts once with half the sum of its squared level residuals (#18, #19)", {
  # Strategy: visit status with the levels ok, late and missed, predicted ok
  # with probability 0.75 and late or missed with 0.125 each. Each level is
  # an indicator, and the Brier scoring method sums the squared level
  # residuals. Without standardizing, an ok visit contributes
  # (0.25^2 + 2 * 0.125^2) / 2 = 0.047 and a late visit
  # (0.75^2 + 0.875^2 + 0.125^2) / 2 = 0.672. Next to lab, status counts as
  # one attribute, not as three level columns.

  # Two participants at two sites with one visit each: p1 ok, p2 late
  data <- data.frame(
    site_id = c("site01", "site02"),
    subject_id = c("p1", "p2"),
    visit = 1,
    lab = c(100, 100),
    status = factor(c("ok", "late"), levels = c("ok", "late", "missed"))
  )
  # Predictions: lab as observed, one probability column per status level
  pred <- data %>%
    mutate(status_ok = 0.75, status_late = 0.125, status_missed = 0.125)
  # Score without standardizing
  scr <- hsps(data, pred, attributes = c("lab", "status"),
              standardize = FALSE)
  # Visit deviation scores with contributions and residuals
  visit_scores <- as.data.frame(scr)

  # Status contribution of the ok visit
  p1_status <- visit_scores %>%
    filter(patient_id == "p1") %>%
    pull(contrib_status)
  expect_equal(p1_status, 0.046875)
  # Status contribution of the late visit
  p2_status <- visit_scores %>%
    filter(patient_id == "p2") %>%
    pull(contrib_status)
  expect_equal(p2_status, 0.671875)
  # The late visit has a signed residual per level: late is 1 - 0.125
  p2_late <- visit_scores %>%
    filter(patient_id == "p2") %>%
    pull(resid_status_late)
  expect_equal(p2_late, 0.875)
  # ok is 0 - 0.75
  p2_ok <- visit_scores %>%
    filter(patient_id == "p2") %>%
    pull(resid_status_ok)
  expect_equal(p2_ok, -0.75)
  # Two attributes are observed per visit: lab and status
  n_observed <- visit_scores %>%
    pull(n_observed)
  expect_equal(n_observed, c(2L, 2L))
  # lab fits exactly, so the late visit's score is the status contribution
  p2_score <- visit_scores %>%
    filter(patient_id == "p2") %>%
    pull(score)
  expect_equal(p2_score, 0.671875)
})

test_that("binary and ordinal attributes are scored on their codes (#18, #19)", {
  # Strategy: a binary attribute is an indicator (yes 1, no 0) and an
  # ordinal grade is ranked (mild 1, severe 2). With a predicted
  # probability of 0.2 and a predicted grade of 1.5, the residuals without
  # standardizing are 0.8 and -0.2 for the indicator and 0.5 and -0.5 for
  # the rank.

  # p1 has a dose reduction and a severe grade, p2 neither
  data <- data.frame(
    site_id = c("site01", "site02"),
    subject_id = c("p1", "p2"),
    visit = 1,
    dose_reduced = c(TRUE, FALSE),
    grade = factor(c("severe", "mild"), levels = c("mild", "severe"),
                   ordered = TRUE)
  )
  # Predicted probability of a dose reduction and predicted grade rank
  pred <- data %>%
    mutate(dose_reduced = 0.2, grade = 1.5)
  # Score without standardizing
  scr <- hsps(data, pred, c("dose_reduced", "grade"), standardize = FALSE)

  # Residuals ordered by participant
  residuals <- scr$residuals %>%
    arrange(patient_id)
  # Indicator minus probability: 1 - 0.2 and 0 - 0.2
  expect_equal(residuals %>% pull(resid_dose_reduced), c(0.8, -0.2))
  # Rank minus predicted rank: 2 - 1.5 and 1 - 1.5
  expect_equal(residuals %>% pull(resid_grade), c(0.5, -0.5))
  # Types are taken from the columns
  expect_equal(scr$params$types,
               c(dose_reduced = "binary", grade = "ordinal"))
})

test_that("predictions of categorical attributes are checked", {
  data <- data.frame(
    site_id = c("site01", "site02", "site03"),
    subject_id = c("p1", "p2", "p3"),
    visit = 1,
    dose_reduced = c(TRUE, FALSE, TRUE),
    status = factor(c("ok", "late", "missed"))
  )
  pred <- data %>%
    mutate(dose_reduced = 0.2, status_late = 0.2, status_missed = 0.2,
           status_ok = 0.6)
  attributes <- c("dose_reduced", "status")
  expect_s3_class(hsps(data, pred, attributes), "hsps_funnel")
  expect_error(hsps(data, select(pred, -status_ok), attributes),
               "`predictions` is missing columns: status_ok")
  expect_error(hsps(data, mutate(pred, dose_reduced = 2), attributes),
               "probabilities between 0 and 1")
  expect_error(hsps(data, mutate(pred, status_ok = 0.5), attributes),
               "`status` must sum to 1")
  expect_error(hsps(data, mutate(pred, dose_reduced = "yes"), attributes),
               "must be numeric: dose_reduced")
  expect_error(hsps(data, pred, attributes, directions = c("over", "over")),
               "two-sided only")
})
