test_that("attribute ratios relate contributions to the study mean (#5)", {
  # Strategy: add an attribute the model fits poorly at every site and shift
  # lab at site01. Relative to the study mean, lab must stand out at site01
  # while the poorly fitted attribute stays unremarkable. Ratios are never
  # negative and shares add up to 100%.

  # Simulated study with 30 sites: lab values and adverse event (ae) counts
  simulated <- make_scoring_data(n_sites = 30L)
  # Observed data and model predictions
  data <- simulated$data
  pred <- simulated$pred

  # Fix the random numbers so the test is reproducible
  set.seed(5)
  # alb is pure noise; the model predicts 0 everywhere, so it fits poorly
  data <- data %>% mutate(alb = rnorm(n(), 0, 5))
  pred <- pred %>% mutate(alb = 0)
  # site01 reports lab values 20 units too high
  data <- data %>%
    mutate(lab = if_else(site_id == "site01", lab + 20, lab))

  # Score all three attributes
  scr <- hsps(data, pred, attributes = c("lab", "ae", "alb"),
              directions = c("two-sided", "under", "two-sided"))
  # Attribute table of the site01 inspection
  attributes <- inspect(scr, site_id = "site01")$attributes

  # Ratios to the study mean are never negative
  expect_true(all(attributes$ratio >= 0))
  # Shares add up to 100%
  expect_equal(sum(attributes$share), 100)
  # lab ratio at site01
  lab_ratio <- attributes %>% filter(attribute == "lab") %>% pull(ratio)
  # alb ratio at site01
  alb_ratio <- attributes %>% filter(attribute == "alb") %>% pull(ratio)
  # lab stands out more than twice as much as the poorly fitted alb
  expect_gt(lab_ratio, 2 * alb_ratio)
})

test_that("inspection needs neither data nor predictions (#5)", {
  # Strategy: inspect a site and a participant, then delete the data and the
  # predictions and inspect again. The results must be identical, because
  # inspection works from the residuals stored with the scores.

  # Simulated study: lab values and adverse event (ae) counts
  simulated <- make_scoring_data()
  # Observed data and model predictions
  data <- simulated$data
  pred <- simulated$pred

  # Score the data
  scr <- hsps(data, pred, attributes = c("lab", "ae"))
  # Site inspection while the data exist
  site_before <- inspect(scr, site_id = "site01")
  # Participant inspection while the data exist
  patient_before <- inspect(scr, patient_id = "p001")

  # Delete the data, the predictions and the simulated study
  rm(data, pred, simulated)

  # The site inspection is unchanged
  expect_equal(inspect(scr, site_id = "site01"), site_before)
  # The participant inspection is unchanged
  expect_equal(inspect(scr, patient_id = "p001"), patient_before)
})

test_that("printed inspection shows only the top rows and explains the flag (#5)", {
  # Strategy: print a site inspection limited to its top participant; the
  # second participant must not appear. A site with z close to 0 must be
  # printed as not flagged.

  # Simulated study with 30 sites: lab values and adverse event (ae) counts
  simulated <- make_scoring_data(n_sites = 30L)
  # Observed data and model predictions
  data <- simulated$data
  pred <- simulated$pred

  # Score the data
  scr <- hsps(data, pred, attributes = c("lab", "ae"))
  # Inspect site01
  inspection <- inspect(scr, site_id = "site01")
  # Participant listed first
  first_patient_id <- inspection$patients %>% slice(1) %>% pull(patient_id)
  # Participant listed second
  second_patient_id <- inspection$patients %>% slice(2) %>% pull(patient_id)
  # Printed output with only the top participant
  printed <- capture.output(print(inspection, top_patients = 1))
  # The first participant is printed
  expect_true(any(grepl(first_patient_id, printed)))
  # The second participant is not printed
  expect_false(any(grepl(second_patient_id, printed)))

  # Site with z closest to 0
  calmest_site_id <- scr$site_funnel %>%
    slice_min(abs(z), n = 1, with_ties = FALSE) %>%
    pull(site_id)
  # Its printed inspection says it is not flagged
  expect_output(print(inspect(scr, site_id = calmest_site_id)), "not flagged")
})

test_that("inspection handles unscored visits and unobserved attributes", {
  simulated <- make_scoring_data()
  data <- simulated$data %>%
    mutate(lab = if_else(subject_id == "p001", NA_real_, lab),
           ae = if_else(subject_id == "p001" & visit == 1L, NA_integer_, ae))
  pred <- simulated$pred
  scr <- hsps(data, pred, attributes = c("lab", "ae"))
  inspection <- inspect(scr, patient_id = "p001")
  visit1_top_attribute <- inspection$visits %>%
    filter(visit == 1L) %>%
    pull(top_attribute)
  expect_true(is.na(visit1_top_attribute))
  other_top_attributes <- inspection$visits %>%
    filter(visit != 1L) %>%
    pull(top_attribute)
  expect_equal(unique(other_top_attributes), "ae")
  lab_share <- inspection$attributes %>%
    filter(attribute == "lab") %>%
    pull(share)
  expect_true(is.na(lab_share))
  ae_share <- inspection$attributes %>%
    filter(attribute == "ae") %>%
    pull(share)
  expect_equal(ae_share, 100)
  expect_no_error(inspect(scr, site_id = "site01"))
  scr_ecdf <- hsps(data, pred, attributes = c("lab", "ae"),
                   method = quantile_threshold())
  expect_no_error(inspect(scr_ecdf, patient_id = "p001"))
})
