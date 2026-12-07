test_that("inspect traces patients and attributes (#1)", {
  sim <- simulate_trial(n_sites = 8L, subjects_per_site = 5L, n_visits = 4L,
                        seed = 2)
  attrs <- sim$attributes$name
  pred <- sim$data
  pred[attrs] <- lapply(pred[attrs], function(v) v + rnorm(length(v), 0, 0.1))
  res <- hsps(sim$data, pred, attributes = attrs)
  top <- res$site_funnel$site_id[which.max(res$site_funnel$z)]
  dd <- inspect(res, site_id = top)
  expect_s3_class(dd, "hsps_inspection")
  expect_true(nrow(dd$patients) > 0)
  expect_true(nrow(dd$attributes) == length(attrs))
  expect_true(all(dd$attributes$share >= 0))
  expect_true(all(is.finite(dd$attributes$z)))
})

test_that("signed attribute z-scores detect under-reporting (#1)", {
  sd <- make_scoring_data(n_sites = 30L)
  bad <- sd$data$site_id == "site01"
  sd$data$lab[bad] <- sd$data$lab[bad] + 30
  sd$data$ae[bad] <- 0
  res <- hsps(sd$data, sd$pred, attributes = c("lab", "ae"),
              directions = c("two-sided", "under"))
  az <- res$attribute_scores
  lab <- az[az$site_id == "site01" & az$attribute == "lab", ]
  ae <- az[az$site_id == "site01" & az$attribute == "ae", ]
  expect_gt(lab$z, 2)
  expect_lt(ae$z, 0)
  expect_true(all(az$flag[az$attribute == "ae"] <= 0L))
  expect_true("site01" %in% res$flags$site_id[res$flags$flagged])
})

test_that("exposure and transform options are honoured (#1)", {
  sd <- make_scoring_data()
  v <- hsps(sd$data, sd$pred, c("lab", "ae"))
  p <- hsps(sd$data, sd$pred, c("lab", "ae"), exposure = "patients")
  n_pat <- tapply(sd$data$subject_id, sd$data$site_id,
                  function(x) length(unique(x)))
  expect_equal(p$site_funnel$exposure,
               as.integer(n_pat[p$site_funnel$site_id]))
  expect_equal(v$site_funnel$exposure, 4L * p$site_funnel$exposure)
  expect_error(hsps(sd$data, sd$data, c("lab", "ae"), transform = "log"),
               "log1p")
})

test_that("patient funnel scores patients with visits as exposure (#1)", {
  sd <- make_scoring_data()
  bad <- sd$data$subject_id == "p001"
  sd$data$lab[bad] <- sd$data$lab[bad] + 60
  res <- hsps(sd$data, sd$pred, attributes = c("lab", "ae"))
  pf <- res$patient_funnel
  expect_equal(nrow(pf), length(unique(sd$data$subject_id)))
  expect_true(all(pf$exposure == 4L))
  expect_equal(pf$site_id[pf$patient_id == "p001"],
               sd$data$site_id[match("p001", sd$data$subject_id)])
  expect_true(pf$flag[pf$patient_id == "p001"] > 0L)
  expect_named(attr(pf, "params"), c("mu", "sigma", "phi"))

  dd <- inspect(res, site_id = pf$site_id[pf$patient_id == "p001"])
  expect_equal(dd$patients$patient_id[1], "p001")
  expect_true(all(c("z", "flag") %in% names(dd$patients)))

  expect_s3_class(plot(res, "patient_funnel"), "ggplot")
  expect_s3_class(plot(res, "patient_funnel", site_id = "site01",
                       log_x = TRUE), "ggplot")
  expect_error(plot(res, "patient_funnel", site_id = "nope"),
               "Unknown sites")
})

test_that("deviation funnels flag unusually good fits on the low side", {
  sd <- make_scoring_data(n_sites = 30L)
  big <- names(which.max(table(sd$data$site_id)))
  good <- sd$data$site_id == big
  sd$pred[good, c("lab", "ae")] <- sd$data[good, c("lab", "ae")]
  res <- hsps(sd$data, sd$pred, attributes = c("lab", "ae"))
  fl <- res$flags[res$flags$site_id == big, ]
  expect_lt(fl$flag, 0L)
  expect_true(fl$flagged)
  expect_equal(fl$threshold, -2)
  expect_output(print(res), "lower than expected")
  expect_true(any(res$patient_funnel$flag < 0L))
  dd <- inspect(res, site_id = big)
  expect_output(print(dd), "unusually well")
  lim <- ggplot2::layer_data(plot(res), 2)
  expect_equal(length(unique(lim$group)), 4L)
})

test_that("inspect normalizes contributions and works per patient", {
  sd <- make_scoring_data(n_sites = 30L)
  set.seed(5)
  sd$data$alb <- rnorm(nrow(sd$data), 0, 5)
  sd$pred$alb <- 0
  bad <- sd$data$site_id == "site01"
  sd$data$lab[bad] <- sd$data$lab[bad] + 20
  res <- hsps(sd$data, sd$pred, attributes = c("lab", "ae", "alb"),
              directions = c("two-sided", "under", "two-sided"))
  drill <- function(...) inspect(res, ...)
  dd <- drill(site_id = "site01")
  a <- dd$attributes
  expect_equal(sum(a$share), 100)
  expect_true(all(a$ratio >= 0))
  expect_gt(a$ratio[a$attribute == "lab"], 2 * a$ratio[a$attribute == "alb"])
  expect_equal(a$attribute[which.max(a$share)], "lab")
  expect_equal(nrow(dd$patients), length(unique(sd$data$subject_id[bad])))
  expect_null(dd$visits)
  out <- capture.output(print(dd, top_patients = 1))
  expect_true(any(grepl(dd$patients$patient_id[1], out)))
  expect_false(any(grepl(dd$patients$patient_id[2], out)))

  calm <- res$site_funnel$site_id[which.min(abs(res$site_funnel$z))]
  expect_output(print(drill(site_id = calm)), "not flagged")

  pid <- dd$patients$patient_id[1]
  dp <- drill(patient_id = pid)
  expect_equal(dp$level, "patient")
  expect_equal(dp$summary$site_id, "site01")
  expect_equal(nrow(dp$visits), 4L)
  expect_true(all(dp$visits$top_attribute %in% c("lab", "ae", "alb")))
  expect_equal(sum(dp$attributes$share), 100)
  expect_output(print(dp, top_visits = 2), "Top visits")

  expect_error(drill(), "exactly one")
  expect_error(drill(site_id = "site01", patient_id = pid), "exactly one")
  expect_error(drill(patient_id = "nope"), "Unknown patient")
})

test_that("inspect and funnel plots work on scored objects (#1)", {
  sd <- make_scoring_data()
  res <- hsps(sd$data, sd$pred, attributes = c("lab", "ae"),
              directions = c("two-sided", "under"))
  dd <- inspect(res, site_id = "site01")
  expect_s3_class(dd, "hsps_inspection")
  expect_true(all(c("z", "flag", "ratio", "share") %in%
                    names(dd$attributes)))
  expect_equal(nrow(dd$attributes), 2L)
  expect_s3_class(plot(dd), "ggplot")
  expect_s3_class(plot(res, "site_funnel"), "ggplot")
  expect_s3_class(plot(res, "site_attribute_funnel"), "ggplot")
  expect_s3_class(
    plot(res, "site_attribute_funnel", attributes = "ae", log_x = TRUE),
    "ggplot"
  )
  expect_error(plot(res, "site_attribute_funnel", attributes = "nope"),
               "Unknown")
  expect_error(plot(res, "ecdf"), "should be one of")
})

test_that("patient attribute scores follow attribute directions", {
  sd <- make_scoring_data()
  bad <- sd$data$subject_id == "p001"
  sd$data$lab[bad] <- sd$data$lab[bad] + 60
  res <- hsps(sd$data, sd$pred, attributes = c("lab", "ae"),
              directions = c("two-sided", "under"))
  pa <- res$patient_attribute_scores
  n_pat <- length(unique(sd$data$subject_id))
  expect_equal(nrow(pa), 2L * n_pat)
  expect_named(attr(pa, "params"), c("lab", "ae"))
  expect_true(all(pa$flag[pa$attribute == "ae"] <= 0L))
  expect_gt(pa$z[pa$patient_id == "p001" & pa$attribute == "lab"], 3)
  expect_output(print(res), "patient x attribute")

  site <- pa$site_id[pa$patient_id == "p001"][1]
  expect_s3_class(plot(res, "patient_attribute_funnel"), "ggplot")
  expect_s3_class(
    plot(res, "patient_attribute_funnel", attributes = "lab",
         site_id = site),
    "ggplot"
  )
  expect_error(plot(res, "patient_attribute_funnel", site_id = "nope"),
               "Unknown sites")
})
