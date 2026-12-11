test_that("signed attribute z-scores detect under-reporting (#2, #5, #6)", {
  # Strategy: one site reports lab values that are too high and no adverse
  # events. The site's attribute z-scores must point in the right direction
  # (lab positive, ae negative), ae may only be flagged for under-reporting,
  # and the site must be flagged on its overall deviation score. Inspecting
  # the site must show the same signed z-scores, strongest first. The
  # attribute funnel, inspection and cumulative count plots must build.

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

  # Inspect site01
  inspection <- inspect(scr, site_id = "site01")
  # The summary shows site01 as flagged
  expect_true(inspection$summary$flagged)
  # lab z-score shown in the inspection
  inspected_lab_z <- inspection$attributes %>%
    filter(attribute == "lab") %>%
    pull(z)
  # lab is shown as too high
  expect_gt(inspected_lab_z, 0)
  # ae z-score shown in the inspection
  inspected_ae_z <- inspection$attributes %>%
    filter(attribute == "ae") %>%
    pull(z)
  # ae is shown as too low
  expect_lt(inspected_ae_z, 0)
  # Attributes are listed from the strongest to the weakest |z|
  expect_equal(abs(inspection$attributes$z),
               sort(abs(inspection$attributes$z), decreasing = TRUE))

  # Site attribute funnel plot builds
  expect_plot_builds(plot(scr, "site_attribute_funnel"))
  # Inspection plot of site01 builds
  expect_plot_builds(plot(inspection))
  # Cumulative adverse event counts per site build
  expect_plot_builds(plot(scr, "cumcounts", attribute = "ae",
                          predictions = pred))
})

test_that("exposure and transform options are honoured", {
  simulated <- make_scoring_data()
  data <- simulated$data
  pred <- simulated$pred
  scr_visits <- hsps(data, pred, c("lab", "ae"))
  scr_patients <- hsps(data, pred, c("lab", "ae"),
                       method = funnel(exposure = "patients"))
  patients_per_site <- data %>%
    summarise(n_patients = n_distinct(subject_id), .by = site_id)
  exposures <- scr_patients$site_funnel %>%
    left_join(patients_per_site, by = "site_id")
  expect_equal(exposures$exposure, exposures$n_patients)
  expect_equal(scr_visits$site_funnel$exposure,
               4L * scr_patients$site_funnel$exposure)
  expect_error(hsps(data, data, c("lab", "ae"),
                    method = funnel(transform = "log")),
               "log1p")
  expect_error(funnel(thresholds = c(2, 3)), "4 increasing")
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

test_that("deviation funnels flag unusually good fits on the low side (#2, #5, #6)", {
  # Strategy: give the largest site perfect predictions, so it deviates far
  # less than all other sites. The site must be flagged on the low side,
  # which can point to copied, imputed or too uniform data. The printed
  # inspection of the site must explain this, and the site funnel plot must
  # build.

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

  # Inspect the largest site
  inspection <- inspect(scr, site_id = largest_site_id)
  # The printed inspection explains the unusually good fit
  expect_output(print(inspection), "unusually well")

  # Site funnel plot builds
  expect_plot_builds(plot(scr, "site_funnel"))
})

test_that("low-side flags are shown in print and plot", {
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
  lim <- ggplot2::layer_data(plot(scr), 2)
  expect_equal(length(unique(lim$group)), 4L)
})

test_that("inspection checks its arguments and works per participant", {
  simulated <- make_scoring_data(n_sites = 30L)
  data <- simulated$data
  pred <- simulated$pred
  scr <- hsps(data, pred, attributes = c("lab", "ae"),
              directions = c("two-sided", "under"))
  first_patient_id <- inspect(scr, site_id = "site01")$patients %>%
    slice(1) %>%
    pull(patient_id)
  dp <- inspect(scr, patient_id = first_patient_id)
  expect_equal(dp$level, "patient")
  expect_equal(dp$summary$site_id, "site01")
  expect_null(dp$patients)
  expect_equal(sum(dp$attributes$share), 100)
  expect_output(print(dp, top_visits = 2), "Top visits")
  expect_plot_builds(plot(dp))

  expect_error(inspect(scr), "exactly one")
  expect_error(inspect(scr, site_id = "site01", patient_id = first_patient_id),
               "exactly one")
  expect_error(inspect(scr, patient_id = "nope"), "Unknown patient")
})

test_that("inspect and funnel plots work on scored objects", {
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

test_that("patient attribute scores follow attribute directions (#2, #5, #6)", {
  # Strategy: raise the lab values of one participant. That participant must
  # be flagged high for lab, which is checked on both sides. ae is only
  # checked for under-reporting, so no participant may get a high ae flag.
  # Inspecting the participant's site must list the participant first, and
  # inspecting the participant must rank its visits with lab as the cause.
  # The participant funnel, participant attribute funnel and spaghetti plots
  # of that site must build.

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

  # Site of p001
  p001_site_id <- data %>%
    filter(subject_id == "p001") %>%
    distinct(site_id) %>%
    pull(site_id)
  # Inspect that site
  site_inspection <- inspect(scr, site_id = p001_site_id)
  # Participant listed first in the site inspection
  top_patient_id <- site_inspection$patients %>% slice(1) %>% pull(patient_id)
  # p001 is listed first
  expect_equal(top_patient_id, "p001")
  # Attribute listed first in the site inspection
  top_site_attribute <- site_inspection$attributes %>%
    slice(1) %>%
    pull(attribute)
  # lab is listed first
  expect_equal(top_site_attribute, "lab")

  # Inspect p001
  patient_inspection <- inspect(scr, patient_id = "p001")
  # Visit deviation scores of p001 in the listed order
  visit_scores <- patient_inspection$visits %>% pull(score)
  # Visits are listed from the highest to the lowest score
  expect_equal(visit_scores, sort(visit_scores, decreasing = TRUE))
  # All 4 visits of p001 are listed
  expect_length(visit_scores, 4L)
  # Attribute that drives each visit
  visit_top_attributes <- patient_inspection$visits %>% pull(top_attribute)
  # lab drives every visit of p001
  expect_true(all(visit_top_attributes == "lab"))

  # Participant funnel plot with p001's site highlighted builds
  expect_plot_builds(plot(scr, "patient_funnel", site_id = p001_site_id))
  # Participant attribute funnel plot of that site builds
  expect_plot_builds(plot(scr, "patient_attribute_funnel",
                          site_id = p001_site_id))
  # Lab trajectories of that site's participants build
  expect_plot_builds(plot(scr, "spaghetti", flags_from = "lab",
                          site_id = p001_site_id))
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

test_that("log and untransformed deviation scores are scored and plotted", {
  simulated <- make_scoring_data()
  data <- simulated$data
  pred <- simulated$pred
  scr_log <- hsps(data, pred, c("lab", "ae"),
                  method = funnel(transform = "log"))
  expect_equal(scr_log$method$transform, "log")
  expect_plot_builds(plot(scr_log))
  scr_none <- hsps(data, pred, c("lab", "ae"),
                   method = funnel(transform = "none"))
  expect_equal(scr_none$method$transform, "none")
  expect_plot_builds(plot(scr_none))
  scr_over <- hsps(data, pred, c("lab", "ae"), directions = c("over", "under"))
  expect_plot_builds(plot(scr_over, "site_attribute_funnel"))
})

test_that("missing values are not counted as exposure (#9)", {
  # Strategy: remove two lab values of the first participant of site01. The
  # lab funnel exposure of site01 must drop by two, while its adverse event
  # exposure and its deviation score exposure keep all visits.

  # Simulated study: lab values and adverse event (ae) counts
  simulated <- make_scoring_data()
  # Observed data and model predictions
  data <- simulated$data
  pred <- simulated$pred

  # Number of visits of site01
  site01_n_visits <- data %>%
    filter(site_id == "site01") %>%
    nrow()
  # First participant of site01
  first_subject_id <- data %>%
    filter(site_id == "site01") %>%
    pull(subject_id) %>%
    first()
  # Remove the lab values of this participant at visits 1 and 2
  data <- data %>%
    mutate(lab = if_else(subject_id == first_subject_id & visit <= 2L,
                         NA_real_, lab))

  # Score both attributes
  scr <- hsps(data, pred, attributes = c("lab", "ae"))

  # lab exposure of site01
  site01_lab_exposure <- scr$attribute_scores %>%
    filter(site_id == "site01", attribute == "lab") %>%
    pull(exposure)
  # Two lab values fewer than visits
  expect_equal(site01_lab_exposure, site01_n_visits - 2L)

  # ae exposure of site01
  site01_ae_exposure <- scr$attribute_scores %>%
    filter(site_id == "site01", attribute == "ae") %>%
    pull(exposure)
  # All visits have an ae count
  expect_equal(site01_ae_exposure, site01_n_visits)

  # Deviation score exposure of site01
  site01_exposure <- scr$site_funnel %>%
    filter(site_id == "site01") %>%
    pull(exposure)
  # Every visit still has a deviation score
  expect_equal(site01_exposure, site01_n_visits)
})

test_that("a site anomaly is still flagged when some values are missing (#9)", {
  # Strategy: one site reports lab values that are too high, and about 10%
  # of all lab and adverse event values in the study are missing. The site
  # must still be flagged high for lab and on its overall deviation score.

  # Simulated study with 30 sites: lab values and adverse event (ae) counts
  simulated <- make_scoring_data(n_sites = 30L)
  # Observed data and model predictions
  data <- simulated$data
  pred <- simulated$pred

  # site01 reports lab values 30 units too high
  data <- data %>%
    mutate(lab = if_else(site_id == "site01", lab + 30, lab))
  # Fix the random numbers so the test is reproducible
  set.seed(9)
  # About 10% of lab values are missing
  data <- data %>%
    mutate(lab = if_else(runif(n()) < 0.1, NA_real_, lab))
  # About 10% of ae counts are missing
  data <- data %>%
    mutate(ae = if_else(runif(n()) < 0.1, NA_integer_, ae))

  # Score both attributes
  scr <- hsps(data, pred, attributes = c("lab", "ae"))

  # lab z-score of site01
  site01_lab_z <- scr$attribute_scores %>%
    filter(site_id == "site01", attribute == "lab") %>%
    pull(z)
  # lab is too high: z is beyond the cut-off 2
  expect_gt(site01_lab_z, 2)

  # Sites flagged on their overall deviation score
  flagged_site_ids <- scr$flags %>%
    filter(flagged) %>%
    pull(site_id)
  # site01 is one of them
  expect_true("site01" %in% flagged_site_ids)
})

test_that("missing values work with log transform and patient exposure", {
  simulated <- make_scoring_data()
  data <- simulated$data %>%
    mutate(lab = if_else(subject_id == "p001", NA_real_, lab),
           ae = if_else(subject_id == "p001" & visit == 1L, NA_integer_, ae))
  pred <- simulated$pred
  scr_log <- hsps(data, pred, c("lab", "ae"),
                  method = funnel(transform = "log"))
  p001_visit1_score <- as.data.frame(scr_log, patient_id = "p001") %>%
    filter(visit == 1L) %>%
    pull(score)
  expect_true(is.na(p001_visit1_score))
  scr_patients <- hsps(data, pred, c("lab", "ae"),
                       method = funnel(exposure = "patients"))
  site01_lab_exposure <- scr_patients$attribute_scores %>%
    filter(site_id == "site01", attribute == "lab") %>%
    pull(exposure)
  site01_n_patients <- data %>%
    filter(site_id == "site01") %>%
    summarise(n = n_distinct(subject_id)) %>%
    pull(n)
  expect_equal(site01_lab_exposure, site01_n_patients - 1L)
})

test_that("a site with doubled values of a skewed attribute is flagged high (#12)", {
  # Strategy: one site reports ALT values twice as high as expected. Scored
  # on the log scale, the site must be flagged high for ALT and on its
  # overall deviation score.

  # Simulated study with 30 sites: lab values, adverse events (ae) and ALT
  simulated <- make_scoring_data(n_sites = 30L)
  # Observed data and model predictions
  data <- simulated$data
  pred <- simulated$pred

  # site01 reports ALT values twice as high
  data <- data %>%
    mutate(alt = if_else(site_id == "site01", alt * 2, alt))
  # Score with ALT declared positive and skewed
  scr <- hsps(data, pred, attributes = c("lab", "ae", "alt"),
              types = c(alt = "skewed"))

  # ALT flag of site01
  site01_alt_flag <- scr$attribute_scores %>%
    filter(site_id == "site01", attribute == "alt") %>%
    pull(flag)
  # ALT is flagged high
  expect_gt(site01_alt_flag, 0L)
  # Sites flagged on their overall deviation score
  flagged_site_ids <- scr$flags %>%
    filter(flagged) %>%
    pull(site_id)
  # site01 is one of them
  expect_true("site01" %in% flagged_site_ids)
})

test_that("level funnels show which level of a nominal attribute a site over-reports (#18)", {
  # Strategy: visit status is ok, late or missed, predicted with the study
  # shares 0.75, 0.125 and 0.125. site01 reports every visit as missed. Its
  # funnel z-score for the level missed must be flagged high and for ok low,
  # and its inspection must show status at its most extreme level, missed.

  # Simulated study with 30 sites
  simulated <- make_scoring_data(n_sites = 30L)
  data <- simulated$data
  pred <- simulated$pred
  # Visit status drawn with the study shares
  set.seed(5)
  data <- data %>%
    mutate(status = sample(c("ok", "late", "missed"), n(), replace = TRUE,
                           prob = c(0.75, 0.125, 0.125)))
  # site01 reports every visit as missed
  data <- data %>%
    mutate(status = if_else(site_id == "site01", "missed", status),
           status = factor(status, levels = c("ok", "late", "missed")))
  # Predicted probability of each status level
  pred <- pred %>%
    mutate(status_ok = 0.75, status_late = 0.125, status_missed = 0.125)
  # Score lab and status
  scr <- hsps(data, pred, attributes = c("lab", "status"))

  # Funnel flag of site01 for the level missed
  site01_missed_flag <- scr$attribute_scores %>%
    filter(site_id == "site01", attribute == "status", level == "missed") %>%
    pull(flag)
  # missed is flagged high
  expect_gt(site01_missed_flag, 0L)
  # Funnel flag of site01 for the level ok
  site01_ok_flag <- scr$attribute_scores %>%
    filter(site_id == "site01", attribute == "status", level == "ok") %>%
    pull(flag)
  # ok is flagged low
  expect_lt(site01_ok_flag, 0L)
  # Inspection of site01
  inspection <- inspect(scr, site_id = "site01")
  # status is shown at the level with the largest absolute z-score
  status_level <- inspection$attributes %>%
    filter(attribute == "status") %>%
    pull(level)
  expect_equal(status_level, "missed")
  # The attribute funnels draw one panel per status level
  expect_plot_builds(plot(scr, "site_attribute_funnel",
                          attributes = "status"))
})

test_that("nominal attributes have level funnels for patients and no trajectories", {
  simulated <- make_scoring_data()
  data <- simulated$data %>%
    mutate(status = factor(rep_len(c("ok", "late", "missed"), n())),
           dose_reduced = visit %% 2 == 0)
  pred <- simulated$pred %>%
    mutate(status_ok = 0.5, status_late = 0.25, status_missed = 0.25,
           dose_reduced = 0.5)
  scr <- hsps(data, pred, attributes = c("lab", "status", "dose_reduced"))
  status_levels <- scr$patient_attribute_scores %>%
    filter(attribute == "status") %>%
    distinct(level) %>%
    pull(level)
  expect_setequal(status_levels, c("ok", "late", "missed"))
  lab_levels <- scr$attribute_scores %>%
    filter(attribute == "lab") %>%
    pull(level)
  expect_true(all(is.na(lab_levels)))
  expect_plot_builds(plot(scr, "patient_attribute_funnel",
                          site_id = "site01"))
  expect_plot_builds(plot(scr, "spaghetti", flags_from = "dose_reduced",
                          site_id = "site01", data = data))
  expect_error(plot(scr, "spaghetti", flags_from = "status", data = data),
               "cannot be plotted as trajectories")
  expect_error(plot(scr, "spaghetti", flags_from = "lab",
                    values_from = "status", data = data),
               "cannot be plotted as trajectories")
  expect_error(plot(scr, "cumcounts", attribute = "status", data = data),
               "cannot be plotted as trajectories")
})

test_that("funnel validator requires funnel settings", {
  simulated <- make_scoring_data()
  scr <- hsps(simulated$data, simulated$pred, c("lab", "ae"))
  scr$method <- quantile_threshold()
  expect_error(validate_hsps_funnel(scr), "settings from funnel")
})
