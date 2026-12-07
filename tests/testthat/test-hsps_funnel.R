test_that("inspect traces patients and attributes (#1)", {
  sim <- simulate_trial(n_sites = 8L, subjects_per_site = 5L, n_visits = 4L,
                        seed = 2)
  attrs <- sim$attributes$name
  pred <- sim$data %>%
    mutate(across(all_of(attrs), \(v) v + rnorm(length(v), 0, 0.1)))
  scr <- hsps(sim$data, pred, attributes = attrs)
  top_site_id <- scr$site_funnel %>%
    slice_max(z, n = 1, with_ties = FALSE) %>%
    pull(site_id)
  dd <- inspect(scr, site_id = top_site_id)
  expect_s3_class(dd, "hsps_inspection")
  expect_true(nrow(dd$patients) > 0)
  expect_true(nrow(dd$attributes) == length(attrs))
  expect_true(all(dd$attributes$share >= 0))
  expect_true(all(is.finite(dd$attributes$z)))
})

test_that("signed attribute z-scores detect under-reporting (#2)", {
  # Strategy: one site reports lab values that are too high and no adverse
  # events. The site's attribute z-scores must point in the right direction
  # (lab positive, ae negative), ae may only be flagged for under-reporting,
  # and the site must be flagged on its overall deviation score.

  # Simulated study with 30 sites: lab values and adverse event (ae) counts
  simulated <- make_scoring_data(n_sites = 30L)
  # Observed data and model predictions
  data <- simulated$data
  pred <- simulated$pred

  # site01 reports lab values 30 units too high
  data <- data %>%
    mutate(lab = if_else(site_id == "site01", lab + 30, lab))
  # site01 reports no adverse events at all
  data <- data %>%
    mutate(ae = if_else(site_id == "site01", 0L, ae))

  # Score: lab can be flagged on both sides, ae only for under-reporting
  scr <- hsps(data, pred, attributes = c("lab", "ae"),
              directions = c("two-sided", "under"))

  # lab z-score of site01
  site01_lab_z <- scr$attribute_scores %>%
    filter(site_id == "site01", attribute == "lab") %>%
    pull(z)
  # lab is too high: z is positive and beyond the cut-off 2
  expect_gt(site01_lab_z, 2)

  # ae z-score of site01
  site01_ae_z <- scr$attribute_scores %>%
    filter(site_id == "site01", attribute == "ae") %>%
    pull(z)
  # ae is too low: z is negative
  expect_lt(site01_ae_z, 0)

  # ae flags of all sites
  ae_flags <- scr$attribute_scores %>%
    filter(attribute == "ae") %>%
    pull(flag)
  # No site is flagged for over-reporting ae (flags are 0 or negative)
  expect_true(all(ae_flags <= 0L))

  # Sites flagged on their overall deviation score
  flagged_site_ids <- scr$flags %>%
    filter(flagged) %>%
    pull(site_id)
  # site01 is one of them
  expect_true("site01" %in% flagged_site_ids)
})

test_that("exposure and transform options are honoured", {
  simulated <- make_scoring_data()
  data <- simulated$data
  pred <- simulated$pred
  scr_visits <- hsps(data, pred, c("lab", "ae"))
  scr_patients <- hsps(data, pred, c("lab", "ae"), exposure = "patients")
  patients_per_site <- data %>%
    summarise(n_patients = n_distinct(subject_id), .by = site_id)
  exposures <- scr_patients$site_funnel %>%
    left_join(patients_per_site, by = "site_id")
  expect_equal(exposures$exposure, exposures$n_patients)
  expect_equal(scr_visits$site_funnel$exposure,
               4L * scr_patients$site_funnel$exposure)
  expect_error(hsps(data, data, c("lab", "ae"), transform = "log"),
               "log1p")
})

test_that("patient funnel scores patients with visits as exposure", {
  simulated <- make_scoring_data()
  data <- simulated$data
  pred <- simulated$pred
  data <- data %>%
    mutate(lab = if_else(subject_id == "p001", lab + 60, lab))
  scr <- hsps(data, pred, attributes = c("lab", "ae"))
  pf <- scr$patient_funnel
  expect_equal(nrow(pf), n_distinct(data$subject_id))
  expect_true(all(pf$exposure == 4L))
  p001_funnel <- pf %>% filter(patient_id == "p001")
  p001_site_id <- data %>%
    filter(subject_id == "p001") %>%
    distinct(site_id) %>%
    pull(site_id)
  expect_equal(p001_funnel$site_id, p001_site_id)
  expect_true(p001_funnel$flag > 0L)
  expect_named(attr(pf, "params"), c("mu", "sigma", "phi"))

  dd <- inspect(scr, site_id = p001_site_id)
  top_patient_id <- dd$patients %>% slice(1) %>% pull(patient_id)
  expect_equal(top_patient_id, "p001")
  expect_true(all(c("z", "flag") %in% names(dd$patients)))

  expect_s3_class(plot(scr, "patient_funnel"), "ggplot")
  expect_s3_class(plot(scr, "patient_funnel", site_id = "site01",
                       log_x = TRUE), "ggplot")
  expect_error(plot(scr, "patient_funnel", site_id = "nope"),
               "Unknown sites")
})

test_that("deviation funnels flag unusually good fits on the low side (#2)", {
  # Strategy: give the largest site perfect predictions, so it deviates far
  # less than all other sites. The site must be flagged on the low side,
  # which can point to copied, imputed or too uniform data.

  # Simulated study with 30 sites: lab values and adverse event (ae) counts
  simulated <- make_scoring_data(n_sites = 30L)
  # Observed data and model predictions
  data <- simulated$data
  pred <- simulated$pred

  # Find the site with the most visits (low flags need a large site)
  largest_site_id <- data %>%
    count(site_id) %>%
    slice_max(n, n = 1, with_ties = FALSE) %>%
    pull(site_id)
  # Predictions equal the data there, so the site deviates far less than others
  pred <- pred %>%
    filter(site_id != largest_site_id) %>%
    bind_rows(data %>% filter(site_id == largest_site_id))
  # Score with default settings (two-sided deviation funnel)
  scr <- hsps(data, pred, attributes = c("lab", "ae"))

  # Site flag row of the largest site
  site_flag <- scr$flags %>% filter(site_id == largest_site_id)
  # The site is flagged
  expect_true(site_flag$flagged)
  # The flag is on the low side (negative)
  expect_lt(site_flag$flag, 0L)
  # It is compared with the lower inner cut-off -2
  expect_equal(site_flag$threshold, -2)

  # At least one participant is flagged on the low side too
  expect_true(any(scr$patient_funnel$flag < 0L))
})

test_that("low-side flags are explained in print, inspect and plot", {
  simulated <- make_scoring_data(n_sites = 30L)
  data <- simulated$data
  pred <- simulated$pred
  largest_site_id <- data %>%
    count(site_id) %>%
    slice_max(n, n = 1, with_ties = FALSE) %>%
    pull(site_id)
  pred <- pred %>%
    filter(site_id != largest_site_id) %>%
    bind_rows(data %>% filter(site_id == largest_site_id))
  scr <- hsps(data, pred, attributes = c("lab", "ae"))
  expect_output(print(scr), "lower than expected")
  dd <- inspect(scr, site_id = largest_site_id)
  expect_output(print(dd), "unusually well")
  lim <- ggplot2::layer_data(plot(scr), 2)
  expect_equal(length(unique(lim$group)), 4L)
})

test_that("inspect normalizes contributions and works per patient", {
  simulated <- make_scoring_data(n_sites = 30L)
  data <- simulated$data
  pred <- simulated$pred
  set.seed(5)
  data <- data %>%
    mutate(alb = rnorm(n(), 0, 5),
           lab = if_else(site_id == "site01", lab + 20, lab))
  pred <- pred %>% mutate(alb = 0)
  scr <- hsps(data, pred, attributes = c("lab", "ae", "alb"),
              directions = c("two-sided", "under", "two-sided"))
  drill <- function(...) inspect(scr, ...)
  dd <- drill(site_id = "site01")
  a <- dd$attributes
  expect_equal(sum(a$share), 100)
  expect_true(all(a$ratio >= 0))
  lab_ratio <- a %>% filter(attribute == "lab") %>% pull(ratio)
  alb_ratio <- a %>% filter(attribute == "alb") %>% pull(ratio)
  expect_gt(lab_ratio, 2 * alb_ratio)
  top_attribute <- a %>%
    slice_max(share, n = 1, with_ties = FALSE) %>%
    pull(attribute)
  expect_equal(top_attribute, "lab")
  n_site01_patients <- data %>%
    filter(site_id == "site01") %>%
    pull(subject_id) %>%
    n_distinct()
  expect_equal(nrow(dd$patients), n_site01_patients)
  expect_null(dd$visits)
  top_patient_id <- dd$patients %>% slice(1) %>% pull(patient_id)
  second_patient_id <- dd$patients %>% slice(2) %>% pull(patient_id)
  out <- capture.output(print(dd, top_patients = 1))
  expect_true(any(grepl(top_patient_id, out)))
  expect_false(any(grepl(second_patient_id, out)))

  calmest_site_id <- scr$site_funnel %>%
    slice_min(abs(z), n = 1, with_ties = FALSE) %>%
    pull(site_id)
  expect_output(print(drill(site_id = calmest_site_id)), "not flagged")

  dp <- drill(patient_id = top_patient_id)
  expect_equal(dp$level, "patient")
  expect_equal(dp$summary$site_id, "site01")
  expect_equal(nrow(dp$visits), 4L)
  expect_true(all(dp$visits$top_attribute %in% c("lab", "ae", "alb")))
  expect_equal(sum(dp$attributes$share), 100)
  expect_output(print(dp, top_visits = 2), "Top visits")

  expect_error(drill(), "exactly one")
  expect_error(drill(site_id = "site01", patient_id = top_patient_id),
               "exactly one")
  expect_error(drill(patient_id = "nope"), "Unknown patient")
})

test_that("inspect and funnel plots work on scored objects (#1)", {
  simulated <- make_scoring_data()
  data <- simulated$data
  pred <- simulated$pred
  scr <- hsps(data, pred, attributes = c("lab", "ae"),
              directions = c("two-sided", "under"))
  dd <- inspect(scr, site_id = "site01")
  expect_s3_class(dd, "hsps_inspection")
  expect_true(all(c("z", "flag", "ratio", "share") %in%
                    names(dd$attributes)))
  expect_equal(nrow(dd$attributes), 2L)
  expect_s3_class(plot(dd), "ggplot")
  expect_s3_class(plot(scr, "site_funnel"), "ggplot")
  expect_s3_class(plot(scr, "site_attribute_funnel"), "ggplot")
  expect_s3_class(
    plot(scr, "site_attribute_funnel", attributes = "ae", log_x = TRUE),
    "ggplot"
  )
  expect_error(plot(scr, "site_attribute_funnel", attributes = "nope"),
               "Unknown")
  expect_error(plot(scr, "ecdf"), "should be one of")
})

test_that("patient attribute scores follow attribute directions (#2)", {
  # Strategy: raise the lab values of one participant. That participant must
  # be flagged high for lab, which is checked on both sides. ae is only
  # checked for under-reporting, so no participant may get a high ae flag.

  # Simulated study: lab values and adverse event (ae) counts
  simulated <- make_scoring_data()
  # Observed data and model predictions
  data <- simulated$data
  pred <- simulated$pred

  # p001 has lab values 60 units too high
  data <- data %>%
    mutate(lab = if_else(subject_id == "p001", lab + 60, lab))

  # Score: lab can be flagged on both sides, ae only for under-reporting
  scr <- hsps(data, pred, attributes = c("lab", "ae"),
              directions = c("two-sided", "under"))
  # Attribute z-scores: one row per participant and attribute
  scores <- scr$patient_attribute_scores

  # Count the participants in the data
  n_participants <- n_distinct(data$subject_id)
  # Two attributes, so two rows per participant
  expect_equal(nrow(scores), 2L * n_participants)

  # Row of p001 for lab
  p001_lab <- scores %>% filter(patient_id == "p001", attribute == "lab")
  # lab is too high: z is positive and beyond the outer cut-off 3
  expect_gt(p001_lab$z, 3)
  # p001 is flagged on the high side for lab
  expect_gt(p001_lab$flag, 0L)

  # ae flags of all participants
  ae_flags <- scores %>% filter(attribute == "ae") %>% pull(flag)
  # No participant is flagged for over-reporting ae (flags are 0 or negative)
  expect_true(all(ae_flags <= 0L))
})

test_that("patient attribute scores are printed and plotted", {
  simulated <- make_scoring_data()
  data <- simulated$data
  pred <- simulated$pred
  data <- data %>%
    mutate(lab = if_else(subject_id == "p001", lab + 60, lab))
  scr <- hsps(data, pred, attributes = c("lab", "ae"),
              directions = c("two-sided", "under"))
  pa <- scr$patient_attribute_scores
  expect_named(attr(pa, "params"), c("lab", "ae"))
  expect_output(print(scr), "patient x attribute")

  p001_site_id <- pa %>%
    filter(patient_id == "p001") %>%
    distinct(site_id) %>%
    pull(site_id)
  expect_s3_class(plot(scr, "patient_attribute_funnel"), "ggplot")
  expect_s3_class(
    plot(scr, "patient_attribute_funnel", attributes = "lab",
         site_id = p001_site_id),
    "ggplot"
  )
  expect_error(plot(scr, "patient_attribute_funnel", site_id = "nope"),
               "Unknown sites")
})
