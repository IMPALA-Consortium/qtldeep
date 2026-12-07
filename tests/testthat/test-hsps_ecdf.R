test_that("ecdf scoring supports top-k visit scoring for identity weighting", {
  sd <- make_scoring_data()
  f <- hsps(sd$data, sd$pred, c("lab", "ae"))
  e <- hsps(sd$data, sd$pred, c("lab", "ae"), method = "ecdf", top_k = 1,
            q = 0.9)
  vs <- as.data.frame(f)
  top1 <- pmax(vs$contrib_lab, vs$contrib_ae)
  pat <- tapply(top1, vs$patient_id, mean)
  expect_equal(e$patient_scores$E_patient,
               as.numeric(pat[e$patient_scores$patient_id]))
  expect_output(print(e), "top_k: 1")
  expect_s3_class(inspect(e, site_id = "site01"), "hsps_ecdf_inspection")
  expect_error(hsps(sd$data, sd$pred, c("lab", "ae"), weight = "mahalanobis",
                    method = "ecdf", top_k = 1, q = 0.9), "identity")
})

test_that("inspect works on ecdf results at site and patient level", {
  sd <- make_scoring_data()
  e <- hsps(sd$data, sd$pred, c("lab", "ae"), method = "ecdf", q = 0.9)
  s <- inspect(e, site_id = "site01")
  expect_s3_class(s, c("hsps_ecdf_inspection", "hsps_inspection"),
                  exact = TRUE)
  expect_equal(s$summary$score, e$flags$score[e$flags$site_id == "site01"])
  expect_true(all(s$patients$site_id == "site01"))
  expect_equal(sum(s$attributes$share), 100)
  expect_output(print(s), "Inspection of site 'site01' \\(hsps_ecdf\\)")
  expect_s3_class(plot(s), "ggplot")
  p <- inspect(e, patient_id = s$patients$patient_id[1])
  expect_equal(nrow(p$visits), p$summary$n_visits)
  expect_output(print(p), "Top visits")
  expect_error(inspect(e, site_id = "site01", patient_id = "x"),
               "exactly one")
})
