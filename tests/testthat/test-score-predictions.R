make_scoring_data <- function(seed = 21, n_sites = 20L) {
  set.seed(seed)
  sizes <- sample(3:15, n_sites, replace = TRUE)
  subj <- data.frame(
    site_id = rep(sprintf("site%02d", seq_len(n_sites)), times = sizes),
    subject_id = sprintf("p%03d", seq_len(sum(sizes)))
  )
  d <- merge(subj, data.frame(visit = 1:4))
  d$lab <- rnorm(nrow(d), 100, 10)
  d$ae <- rpois(nrow(d), 0.5)
  pred <- d
  pred$lab <- 100
  pred$ae <- 0.5
  list(data = d, pred = pred)
}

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

test_that("data references are looked up by name and checked", {
  sd <- make_scoring_data()
  d <- sd$data
  res <- hsps(d, sd$pred, attributes = c("lab", "ae"))
  expect_equal(res$data_ref$name, "d")
  expect_output(print(res$data_ref), "Reference to `d`")
  expect_equal(nrow(as.data.frame(res$data_ref)), nrow(d))
  expect_s3_class(plot(res, "spaghetti", flags_from = "lab"), "ggplot")

  look_up <- function(x) as.data.frame(x$data_ref)
  environment(look_up) <- globalenv()
  expect_error(look_up(res), "Could not find `d`")

  d$lab[1] <- d$lab[1] + 1
  expect_error(plot(res, "spaghetti", flags_from = "lab"),
               "changed since scoring")
  expect_s3_class(plot(res, "spaghetti", flags_from = "lab",
                       data = sd$data), "ggplot")

  unnamed <- hsps(sd$data, sd$pred, attributes = c("lab", "ae"))
  expect_null(unnamed$data_ref$name)
  expect_error(plot(unnamed, "cumcounts", attribute = "ae"),
               "pass it with `data =`")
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

test_that("log_x = 'auto' uses log10 when exposure spans 10x", {
  is_log <- function(p) {
    sc <- ggplot2::ggplot_build(p)$layout$panel_scales_x[[1]]
    tr <- if (!is.null(sc$transformation)) sc$transformation else sc$trans
    identical(tr$name, "log-10")
  }
  sd <- make_scoring_data()
  res <- hsps(sd$data, sd$pred, attributes = c("lab", "ae"))
  ratio <- max(res$site_funnel$exposure) / min(res$site_funnel$exposure)
  expect_equal(is_log(plot(res)), ratio >= 10)
  expect_true(is_log(plot(res, log_x = TRUE)))
  expect_false(is_log(plot(res, log_x = FALSE)))
  # One single-visit site makes exposure span more than 10x.
  first <- sd$data$subject_id[sd$data$site_id == "site01"][1]
  keep <- sd$data$site_id != "site01" |
    (sd$data$subject_id == first & sd$data$visit == 1)
  wide <- hsps(sd$data[keep, ], sd$pred[keep, ],
               attributes = c("lab", "ae"))
  expect_true(is_log(plot(wide)))
  expect_false(is_log(plot(res, "patient_funnel")))
  expect_error(plot(res, log_x = "yes"), "log_x")
})

test_that("plot spaghetti draws all patients or site facets", {
  sd <- make_scoring_data()
  d <- sd$data
  p <- sd$pred
  res <- hsps(d, p, attributes = c("lab", "ae"))
  spag <- function(...) plot(res, "spaghetti", ...)
  expect_s3_class(spag(), "ggplot")
  sp <- spag(flags_from = "lab", site_id = c("site01", "site02"),
             show_predicted = TRUE, predictions = p)
  expect_s3_class(sp, "ggplot")
  expect_equal(length(unique(ggplot2::layer_data(sp, 3)$PANEL)), 2L)
  expect_equal(unique(ggplot2::layer_data(sp, 5)$y), 100)
  expect_message(no_pred <- spag(flags_from = "lab", site_id = "site01",
                                 show_predicted = TRUE), "predictions")
  expect_length(no_pred$layers, 4L)
  expect_s3_class(spag(site_id = "site01", colour_by = "site"), "ggplot")

  d2 <- d
  d2$lab_doubled <- d2$lab * 2
  vf <- spag(values_from = "lab_doubled", flags_from = "lab",
             site_id = "site01", data = d2)
  expect_equal(max(ggplot2::layer_data(vf, 1)$y),
               2 * max(d$lab[d$site_id != "site01"]))
  expect_error(spag(values_from = "lab_doubled", flags_from = "lab",
                    site_id = "site01", show_predicted = TRUE, data = d2),
               "equal")
  expect_error(spag(show_predicted = TRUE), "flags_from")
  expect_error(spag(flags_from = "nope"), "Unknown")
  expect_error(spag(flags_from = "lab", values_from = "nope"), "column")
  expect_error(spag(flags_from = "lab", site_id = "nope"), "Unknown sites")
})

test_that("cumulative count data averages over patients still on study", {
  obs <- data.frame(
    site_id = c("a", "a", "a", "b", "b"),
    patient_id = c("p1", "p1", "p2", "p3", "p3"),
    visit = c(1, 2, 1, 1, 2),
    value = c(1, 2, 3, 0, 1)
  )
  pred <- obs[obs$site_id == "b", ]
  pred$value <- 1
  cc <- qtldeep:::cumcount_data(obs, pred)
  sm <- cc$site_mean
  expect_equal(sm$cum_obs[sm$site_id == "a" & sm$visit_index == 1], 2)
  expect_equal(sm$cum_obs[sm$site_id == "a" & sm$visit_index == 2], 3)
  expect_equal(sm$cum_pred[sm$site_id == "b" & sm$visit_index == 2], 2)
  expect_true(all(is.na(sm$cum_pred[sm$site_id == "a"])))
  expect_equal(cc$study$cum_obs, c(4 / 3, 2))
})

test_that("plot cumcounts selects site_id, then flagged, then top sites", {
  sd <- make_scoring_data(n_sites = 30L)
  bad <- sd$data$site_id == "site01"
  sd$data$ae[bad] <- 0
  res <- hsps(sd$data, sd$pred, attributes = c("lab", "ae"),
              directions = c("two-sided", "under"))
  cum <- function(x, ...) {
    plot(x, "cumcounts", attribute = "ae", data = sd$data, ...)
  }
  panels <- function(p) {
    right <- if (inherits(p, "patchwork")) p[[2]] else p$sites
    levels(right$data$facet)
  }
  p <- cum(res, site_id = c("site02", "site03"), predictions = sd$pred)
  expect_match(panels(p), "^site0[23]")
  right <- if (inherits(p, "patchwork")) p[[2]] else p$sites
  built <- ggplot2::ggplot_build(right)
  lt <- built$plot$scales$get_scales("linetype")
  expect_equal(lt$get_labels(),
               c("Site mean", "Site expected", "Study mean"))
  site_layer <- ggplot2::layer_data(right, 4)
  expect_true(all(site_layer$linewidth > 1))
  expect_message(no_pred <- cum(res, site_id = "site02"), "predictions")
  right <- if (inherits(no_pred, "patchwork")) no_pred[[2]] else no_pred$sites
  lt <- ggplot2::ggplot_build(right)$plot$scales$get_scales("linetype")
  expect_equal(lt$get_labels(), c("Site mean", "Study mean"))
  sel <- cum(res, site_id = c("site01", "site02"), predictions = sd$pred)
  left <- if (inherits(sel, "patchwork")) sel[[1]] else sel$study
  highlighted <- ggplot2::layer_data(left, 2)
  ae_flags <- res$attribute_scores[res$attribute_scores$attribute == "ae", ]
  expect_equal(ae_flags$flag[ae_flags$site_id == "site02"], 0L)
  expect_true("steelblue" %in% highlighted$colour)
  expect_equal(nrow(ggplot2::layer_data(left, 4)), 2L)
  az <- res$attribute_scores[res$attribute_scores$attribute == "ae", ]
  flagged <- az$site_id[az$flag != 0L]
  expect_true("site01" %in% flagged)
  expect_length(panels(cum(res, predictions = sd$pred)), length(flagged))
  perfect <- hsps(sd$data, sd$data, attributes = c("lab", "ae"))
  expect_length(panels(cum(perfect, n_sites = 4L, predictions = sd$data)),
                4L)
  expect_error(plot(res, "cumcounts", attribute = c("lab", "ae")), "single")
})
