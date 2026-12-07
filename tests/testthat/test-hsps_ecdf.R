test_that("ecdf scoring supports top-k visit scoring for identity weighting", {
  simulated <- make_scoring_data()
  data <- simulated$data
  pred <- simulated$pred
  scr_funnel <- hsps(data, pred, c("lab", "ae"))
  scr_ecdf <- hsps(data, pred, c("lab", "ae"), method = "ecdf", top_k = 1,
                   q = 0.9)
  vs <- as.data.frame(scr_funnel)
  expected <- vs %>%
    summarise(E_patient = mean(pmax(contrib_lab, contrib_ae)),
              .by = patient_id)
  check <- scr_ecdf$patient_scores %>%
    left_join(expected, by = "patient_id", suffix = c("", "_expected"))
  expect_equal(check$E_patient, check$E_patient_expected)
  expect_output(print(scr_ecdf), "top_k: 1")
  expect_s3_class(inspect(scr_ecdf, site_id = "site01"),
                  "hsps_ecdf_inspection")
  expect_error(hsps(data, pred, c("lab", "ae"), weight = "mahalanobis",
                    method = "ecdf", top_k = 1, q = 0.9), "identity")
})

test_that("inspect works on ecdf results at site and patient level", {
  simulated <- make_scoring_data()
  data <- simulated$data
  pred <- simulated$pred
  scr_ecdf <- hsps(data, pred, c("lab", "ae"), method = "ecdf", q = 0.9)
  s <- inspect(scr_ecdf, site_id = "site01")
  expect_s3_class(s, c("hsps_ecdf_inspection", "hsps_inspection"),
                  exact = TRUE)
  site01_score <- scr_ecdf$flags %>%
    filter(site_id == "site01") %>%
    pull(score)
  expect_equal(s$summary$score, site01_score)
  expect_true(all(s$patients$site_id == "site01"))
  expect_equal(sum(s$attributes$share), 100)
  expect_output(print(s), "Inspection of site 'site01' \\(hsps_ecdf\\)")
  expect_s3_class(plot(s), "ggplot")
  first_patient_id <- s$patients %>% slice(1) %>% pull(patient_id)
  p <- inspect(scr_ecdf, patient_id = first_patient_id)
  expect_equal(nrow(p$visits), p$summary$n_visits)
  expect_output(print(p), "Top visits")
  expect_error(inspect(scr_ecdf, site_id = "site01", patient_id = "x"),
               "exactly one")
})
