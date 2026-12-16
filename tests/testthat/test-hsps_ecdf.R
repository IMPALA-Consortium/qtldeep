test_that("a site with inflated deviation is flagged above the threshold (#3, #5, #6)", {
  # Strategy: one site reports lab values that are too high. The threshold
  # must be the empirical 90% quantile of all site scores, the site must
  # score above it and be flagged, and exactly the sites above the threshold
  # are flagged. Inspecting the site must show its score against the
  # threshold and its participants ranked by score. The ECDF plot and the
  # inspection plot must build.

  # Simulated study with 30 sites: lab values and adverse event (ae) counts
  simulated <- make_scoring_data(n_sites = 30L)
  # Observed data and model predictions
  data <- simulated$data
  pred <- simulated$pred

  # site01 reports lab values 30 units too high
  data <- data %>%
    mutate(lab = if_else(site_id == "site01", lab + 30, lab))

  # ECDF scoring with the threshold at the 90% quantile of site scores
  scr_ecdf <- hsps(data, pred, attributes = c("lab", "ae"),
                   method = quantile_threshold(q = 0.9))

  # Site scores of all 30 sites
  site_scores <- scr_ecdf$site_scores %>% pull(E_site)
  # Inverse ECDF: the smallest site score with 90% of scores at or below it
  expected_threshold <- site_scores %>%
    sort() %>%
    nth(ceiling(0.9 * length(site_scores)))
  # The threshold is this empirical quantile
  expect_equal(scr_ecdf$threshold$alpha, expected_threshold)

  # Flag row of site01
  site01_flag <- scr_ecdf$flags %>% filter(site_id == "site01")
  # site01 scores above the threshold
  expect_gt(site01_flag$score, scr_ecdf$threshold$alpha)
  # site01 is flagged
  expect_true(site01_flag$flagged)

  # Exactly the sites scoring above the threshold are flagged
  expect_equal(scr_ecdf$flags$flagged,
               scr_ecdf$flags$score > scr_ecdf$threshold$alpha)

  # Inspect site01
  inspection <- inspect(scr_ecdf, site_id = "site01")
  # The inspection shows the site score of site01
  expect_equal(inspection$summary$score, site01_flag$score)
  # The inspection shows the threshold
  expect_equal(inspection$summary$threshold, scr_ecdf$threshold$alpha)
  # The inspection shows site01 as flagged
  expect_true(inspection$summary$flagged)
  # Participant scores in the listed order
  participant_scores <- inspection$patients %>% pull(E_patient)
  # Participants are listed from the highest to the lowest score
  expect_equal(participant_scores,
               sort(participant_scores, decreasing = TRUE))

  # Plot of the sorted site scores and the threshold builds
  expect_plot_builds(plot(scr_ecdf))
  # Inspection plot of site01 builds
  expect_plot_builds(plot(inspection))
})

test_that("participant and site scores use the chosen aggregation (#3)", {
  # Strategy: score with the maximum per participant and the median per
  # site. Recomputing both from the visit deviation scores must give the
  # stored participant and site scores.

  # Simulated study: lab values and adverse event (ae) counts
  simulated <- make_scoring_data()
  # Observed data and model predictions
  data <- simulated$data
  pred <- simulated$pred

  # ECDF scoring: maximum per participant, median per site
  scr_ecdf <- hsps(data, pred, attributes = c("lab", "ae"),
                   method = quantile_threshold(g1 = "max", g2 = "median",
                                               q = 0.9))
  # Visit deviation scores, one row per visit
  visits <- as.data.frame(scr_ecdf)

  # Expected participant scores: largest visit deviation score
  expected_patients <- visits %>%
    summarise(patient_max = max(score), .by = c(site_id, patient_id))
  # Stored participant scores next to the expected ones
  check_patients <- scr_ecdf$patient_scores %>%
    left_join(expected_patients, by = c("site_id", "patient_id"))
  # Participant scores are the maximum of their visits
  expect_equal(check_patients$E_patient, check_patients$patient_max)

  # Expected site scores: median of the participant scores
  expected_sites <- expected_patients %>%
    summarise(site_median = median(patient_max), .by = site_id)
  # Stored site scores next to the expected ones
  check_sites <- scr_ecdf$site_scores %>%
    left_join(expected_sites, by = "site_id")
  # Site scores are the median of their participants
  expect_equal(check_sites$E_site, check_sites$site_median)
})

test_that("default site aggregation follows the site-size guideline (#3)", {
  # Strategy: sites have 3 to 15 participants. Each site size maps to a
  # recommended aggregation (median below 5, trimmed mean for 5 to 9, mean
  # from 10). Without a choice, scoring must use the most common one.

  # Simulated study with 3 to 15 participants per site
  simulated <- make_scoring_data(n_sites = 30L)
  # Observed data and model predictions
  data <- simulated$data
  pred <- simulated$pred

  # Recommended aggregation per site from its number of participants
  guideline <- data %>%
    distinct(site_id, subject_id) %>%
    count(site_id, name = "n_participants") %>%
    mutate(g2 = case_when(n_participants >= 10 ~ "mean",
                          n_participants >= 5 ~ "trimmed",
                          .default = "median"))
  # Most common recommendation across sites
  most_common_g2 <- guideline %>%
    count(g2) %>%
    slice_max(n, n = 1, with_ties = FALSE) %>%
    pull(g2)

  # ECDF scoring without choosing a site aggregation
  scr_ecdf <- hsps(data, pred, attributes = c("lab", "ae"),
                   method = quantile_threshold(q = 0.9))
  # The most common recommendation is used for all sites
  expect_equal(scr_ecdf$method$g2, most_common_g2)
})

test_that("top-k visit deviation scores average the largest attribute contributions (#3)", {
  # Strategy: with top_k = 1, each visit deviation score must be the largest
  # single attribute contribution, and participant scores the mean of these.
  # Top-k needs equal weighting of attributes, so Mahalanobis must fail.

  # Simulated study: lab values and adverse event (ae) counts
  simulated <- make_scoring_data()
  # Observed data and model predictions
  data <- simulated$data
  pred <- simulated$pred

  # ECDF scoring with the single largest contribution per visit
  scr_ecdf <- hsps(data, pred, attributes = c("lab", "ae"),
                   method = quantile_threshold(top_k = 1, q = 0.9))
  # Visit deviation scores with the largest contribution of each visit
  visits <- as.data.frame(scr_ecdf) %>%
    mutate(largest = pmax(contrib_lab, contrib_ae))
  # Each visit deviation score is its largest attribute contribution
  expect_equal(visits$score, visits$largest)

  # Expected participant scores: mean over visits (default aggregation)
  expected_patients <- visits %>%
    summarise(patient_mean = mean(largest), .by = patient_id)
  # Stored participant scores next to the expected ones
  check <- scr_ecdf$patient_scores %>%
    left_join(expected_patients, by = "patient_id")
  # Participant scores average the largest contributions
  expect_equal(check$E_patient, check$patient_mean)

  # Top-k with Mahalanobis weighting is refused
  expect_error(hsps(data, pred, c("lab", "ae"), weight = "mahalanobis",
                    method = quantile_threshold(top_k = 1, q = 0.9)),
               "identity")
})

test_that("top-k ecdf results print and inspect", {
  simulated <- make_scoring_data()
  data <- simulated$data
  pred <- simulated$pred
  scr_ecdf <- hsps(data, pred, c("lab", "ae"),
                   method = quantile_threshold(top_k = 1, q = 0.9))
  expect_output(print(scr_ecdf), "top_k: 1")
  expect_s3_class(inspect(scr_ecdf, site_id = "site01"),
                  "hsps_ecdf_inspection")
})

test_that("perfect predictions produce no flags in ecdf scoring (#3)", {
  # Strategy: score the data against itself, so there is no deviation
  # anywhere. All site scores and the threshold must be 0, and no site may
  # be flagged.

  # Simulated study: lab values and adverse event (ae) counts
  data <- make_scoring_data()$data

  # ECDF scoring with predictions equal to the observed data
  scr_ecdf <- hsps(data, predictions = data, attributes = c("lab", "ae"),
                   method = quantile_threshold(q = 0.9))

  # All site scores are 0
  expect_true(all(scr_ecdf$site_scores$E_site == 0))
  # The threshold is 0
  expect_equal(scr_ecdf$threshold$alpha, 0)
  # No site is flagged
  expect_false(any(scr_ecdf$flags$flagged))
})

test_that("inspect works on ecdf results at site and patient level", {
  simulated <- make_scoring_data()
  data <- simulated$data
  pred <- simulated$pred
  scr_ecdf <- hsps(data, pred, c("lab", "ae"),
                   method = quantile_threshold(q = 0.9))
  s <- inspect(scr_ecdf, site_id = "site01")
  expect_s3_class(s, c("hsps_ecdf_inspection", "hsps_inspection"),
                  exact = TRUE)
  expect_true(all(s$patients$site_id == "site01"))
  expect_equal(sum(s$attributes$share), 100)
  expect_output(print(s), "Inspection of site 'site01' \\(hsps_ecdf\\)")
  expect_s3_class(plot(s), "ggplot")
  first_patient_id <- s$patients %>% slice(1) %>% pull(patient_id)
  p <- inspect(scr_ecdf, patient_id = first_patient_id)
  expect_equal(nrow(p$visits), p$summary$n_visits)
  expect_output(print(p), "Top visits")
  expect_plot_builds(plot(p))
  unflagged_site_id <- scr_ecdf$flags %>%
    filter(!flagged) %>%
    slice(1) %>%
    pull(site_id)
  expect_output(print(inspect(scr_ecdf, site_id = unflagged_site_id)),
                "not flagged")
  flagged_site_id <- scr_ecdf$flags %>%
    filter(flagged) %>%
    slice(1) %>%
    pull(site_id)
  expect_output(print(inspect(scr_ecdf, site_id = flagged_site_id)),
                "\\(flagged\\)")
  expect_error(inspect(scr_ecdf, site_id = "site01", patient_id = "x"),
               "exactly one")
})

test_that("ecdf validator requires threshold, flag and settings objects", {
  simulated <- make_scoring_data()
  scr_ecdf <- hsps(simulated$data, simulated$pred, c("lab", "ae"),
                   method = quantile_threshold(q = 0.9))
  scr_funnel_method <- scr_ecdf
  scr_funnel_method$method <- funnel()
  expect_error(validate_hsps_ecdf(scr_funnel_method), "quantile_threshold")
  scr_ecdf$threshold <- unclass(scr_ecdf$threshold)
  expect_error(validate_hsps_ecdf(scr_ecdf), "hsps_threshold")
})
