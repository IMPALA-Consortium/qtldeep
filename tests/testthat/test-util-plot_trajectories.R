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
