test_that("hsps matches rows by identifiers (#1)", {
  sd <- make_scoring_data()
  a <- hsps(sd$data, sd$pred, attributes = c("lab", "ae"))
  shuffled <- sd$pred[sample(nrow(sd$pred)), ]
  b <- hsps(sd$data, shuffled, attributes = c("lab", "ae"))
  expect_s3_class(a, "hsps")
  expect_equal(a$site_funnel, b$site_funnel)
  expect_equal(a$attribute_scores, b$attribute_scores)
  expect_error(hsps(sd$data, sd$pred[-1, ], c("lab", "ae")),
               "no matching prediction")
})

test_that("standardize makes scores unit-invariant (#1)", {
  sd <- make_scoring_data()
  a <- hsps(sd$data, sd$pred, attributes = c("lab", "ae"))
  sd$data$lab <- sd$data$lab * 1000
  sd$pred$lab <- sd$pred$lab * 1000
  b <- hsps(sd$data, sd$pred, attributes = c("lab", "ae"))
  expect_equal(a$site_funnel$z, b$site_funnel$z)
})

test_that("perfect predictions produce no flags (#1)", {
  sd <- make_scoring_data()
  res <- hsps(sd$data, sd$data, attributes = c("lab", "ae"))
  expect_true(all(res$site_funnel$z == 0))
  expect_true(all(res$attribute_scores$flag == 0L))
  expect_false(any(res$flags$flagged))
})

test_that("hsps method selects funnel or ecdf scoring of the same residuals", {
  sd <- make_scoring_data()
  f <- hsps(sd$data, sd$pred, c("lab", "ae"))
  e <- hsps(sd$data, sd$pred, c("lab", "ae"), method = "ecdf", q = 0.9)
  expect_s3_class(f, c("hsps_funnel", "hsps"), exact = TRUE)
  expect_s3_class(e, c("hsps_ecdf", "hsps"), exact = TRUE)
  expect_equal(f$residuals, e$residuals)
  expect_equal(as.data.frame(f), as.data.frame(e))
  expect_true("flag" %in% names(f$flags))
  expect_equal(e$flags$threshold[1], e$threshold$alpha)
  expect_equal(nrow(e$site_scores), nrow(f$site_funnel))
  expect_null(f$site_scores)
  expect_null(e$site_funnel)
  expect_output(print(f), "funnel \\(exposure")
  expect_output(print(e), "ecdf \\(g1: mean")
  expect_s3_class(plot(e), "ggplot")
  expect_error(hsps(sd$data, sd$pred, c("lab", "ae"), g1 = "max"),
               "unused argument")
  expect_error(hsps(sd$data, sd$pred, c("lab", "ae"), method = "ecdf",
                    exposure = "patients"), "unused argument")
})

test_that("hsps stores residuals and recomputes visit level without data", {
  sd <- make_scoring_data()
  res <- hsps(sd$data, sd$pred, attributes = c("lab", "ae"))
  expect_null(res$predictions_ref)
  expect_named(res$counts, c("sites", "patients", "visits"))
  expect_equal(nrow(res$residuals), nrow(sd$data))
  key <- paste(res$residuals$patient_id, res$residuals$visit)
  ref <- sd$data[match(key, paste(sd$data$subject_id, sd$data$visit)), ]
  expect_equal(res$residuals$resid_lab,
               (ref$lab - 100) / stats::sd(sd$data$lab))
  vd <- as.data.frame(res)
  expect_equal(nrow(vd), nrow(sd$data))
  expect_true(all(c("score", "contrib_lab", "resid_ae") %in% names(vd)))
  expect_equal(unique(as.data.frame(res, site_id = "site01")$site_id),
               "site01")
  expect_equal(unique(as.data.frame(res, patient_id = "p001")$patient_id),
               "p001")
  expect_error(as.data.frame(res, patient_id = "nope"), "Unknown patients")

  for (w in c("identity", "mahalanobis")) {
    rw <- hsps(sd$data, sd$pred, c("lab", "ae"), weight = w)
    vw <- as.data.frame(rw)
    metric <- tapply(log1p(vw$score), vw$site_id, mean)
    expect_equal(as.numeric(metric[rw$site_funnel$site_id]),
                 rw$site_funnel$metric)
  }
})
