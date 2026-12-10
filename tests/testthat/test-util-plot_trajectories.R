test_that("plot spaghetti draws all patients or site facets", {
  simulated <- make_scoring_data()
  data <- simulated$data
  pred <- simulated$pred
  scr <- hsps(data, pred, attributes = c("lab", "ae"))
  spag <- function(...) plot(scr, "spaghetti", ...)
  expect_s3_class(spag(), "ggplot")
  sp <- spag(flags_from = "lab", site_id = c("site01", "site02"),
             show_predicted = TRUE, predictions = pred)
  expect_s3_class(sp, "ggplot")
  expect_equal(length(unique(ggplot2::layer_data(sp, 3)$PANEL)), 2L)
  expect_equal(unique(ggplot2::layer_data(sp, 5)$y), 100)
  expect_message(no_pred <- spag(flags_from = "lab", site_id = "site01",
                                 show_predicted = TRUE), "predictions")
  expect_length(no_pred$layers, 4L)
  expect_s3_class(spag(site_id = "site01", colour_by = "site"), "ggplot")

  data_doubled <- data %>% mutate(lab_doubled = lab * 2)
  vf <- spag(values_from = "lab_doubled", flags_from = "lab",
             site_id = "site01", data = data_doubled)
  max_lab_other_sites <- data %>%
    filter(site_id != "site01") %>%
    pull(lab) %>%
    max()
  expect_equal(max(ggplot2::layer_data(vf, 1)$y), 2 * max_lab_other_sites)
  expect_error(spag(values_from = "lab_doubled", flags_from = "lab",
                    site_id = "site01", show_predicted = TRUE,
                    data = data_doubled),
               "equal")
  expect_error(spag(show_predicted = TRUE), "flags_from")
  expect_error(spag(flags_from = "nope"), "Unknown")
  expect_error(spag(flags_from = "lab", values_from = "nope"), "column")
  expect_error(spag(flags_from = "lab", site_id = "nope"), "Unknown sites")
})

test_that("trajectory plots build with missing values", {
  simulated <- make_scoring_data()
  data <- simulated$data %>%
    mutate(lab = if_else(visit == 2L, NA_real_, lab),
           ae = if_else(visit == 3L, NA_integer_, ae))
  pred <- simulated$pred
  scr <- hsps(data, pred, attributes = c("lab", "ae"))
  suppressWarnings({
    expect_plot_builds(plot(scr, "spaghetti", flags_from = "lab",
                            show_predicted = TRUE, predictions = pred))
    expect_plot_builds(plot(scr, "cumcounts", attribute = "ae",
                            predictions = pred))
  })
})

test_that("cumulative count data averages counts as given over patients still on study", {
  obs <- data.frame(
    site_id = c("a", "a", "a", "b", "b"),
    patient_id = c("p1", "p1", "p2", "p3", "p3"),
    visit = c(1, 2, 1, 1, 2),
    value = c(1, 3, 3, 0, 1)
  )
  pred <- obs %>% filter(site_id == "b") %>% mutate(value = c(1, 2))
  cc <- qtldeep:::cumcount_data(obs, pred)
  sm <- cc$site_mean
  site_a_visit1 <- sm %>% filter(site_id == "a", visit_index == 1)
  site_a_visit2 <- sm %>% filter(site_id == "a", visit_index == 2)
  site_b_visit2 <- sm %>% filter(site_id == "b", visit_index == 2)
  expect_equal(site_a_visit1$cum_obs, 2)
  expect_equal(site_a_visit2$cum_obs, 3)
  expect_equal(site_b_visit2$cum_pred, 2)
  site_a_pred <- sm %>% filter(site_id == "a") %>% pull(cum_pred)
  expect_true(all(is.na(site_a_pred)))
  expect_equal(cc$study$cum_obs, c(4 / 3, 2))
})

test_that("counts per visit are accumulated in cumulative count plots (#19)", {
  # Strategy: one participant with 1, 0 and 2 events at three visits.
  # Accumulated, the plotted counts are 1, 1 and 3. Typed as a count per
  # visit, an attribute is accumulated by default; the plot of a scored
  # count builds.

  # Events per visit of one participant
  obs <- data.frame(site_id = "a", patient_id = "p1", visit = 1:3,
                    value = c(1, 0, 2))
  # Accumulate the counts
  cc <- qtldeep:::cumcount_data(obs, accumulate = TRUE)
  # Cumulative counts per visit
  cumulative <- cc$patients %>%
    pull(cum_obs)
  expect_equal(cumulative, c(1, 1, 3))

  # Simulated study with adverse event counts per visit (ae)
  simulated <- make_scoring_data()
  data <- simulated$data
  pred <- simulated$pred
  # Score ae as a count per visit
  scr <- hsps(data, pred, attributes = c("lab", "ae"),
              types = c(ae = "count"))
  # The cumulative count plot accumulates ae and builds
  expect_plot_builds(plot(scr, "cumcounts", attribute = "ae",
                          predictions = pred))
})

test_that("plot cumcounts selects site_id, then flagged, then top sites", {
  simulated <- make_scoring_data(n_sites = 30L)
  data <- simulated$data
  pred <- simulated$pred
  data <- data %>% mutate(ae = if_else(site_id == "site01", 0L, ae))
  scr <- hsps(data, pred, attributes = c("lab", "ae"),
              directions = c("two-sided", "under"))
  cum <- function(x, ...) {
    plot(x, "cumcounts", attribute = "ae", data = data, ...)
  }
  panels <- function(p) {
    right <- if (inherits(p, "patchwork")) p[[2]] else p$sites
    levels(right$data$facet)
  }
  p <- cum(scr, site_id = c("site02", "site03"), predictions = pred)
  expect_match(panels(p), "^site0[23]")
  right <- if (inherits(p, "patchwork")) p[[2]] else p$sites
  built <- ggplot2::ggplot_build(right)
  lt <- built$plot$scales$get_scales("linetype")
  expect_equal(lt$get_labels(),
               c("Site mean", "Site expected", "Study mean"))
  site_layer <- ggplot2::layer_data(right, 4)
  expect_true(all(site_layer$linewidth > 1))
  expect_message(no_pred <- cum(scr, site_id = "site02"), "predictions")
  right <- if (inherits(no_pred, "patchwork")) no_pred[[2]] else no_pred$sites
  lt <- ggplot2::ggplot_build(right)$plot$scales$get_scales("linetype")
  expect_equal(lt$get_labels(), c("Site mean", "Study mean"))
  sel <- cum(scr, site_id = c("site01", "site02"), predictions = pred)
  left <- if (inherits(sel, "patchwork")) sel[[1]] else sel$study
  highlighted <- ggplot2::layer_data(left, 2)
  ae_flags <- scr$attribute_scores %>% filter(attribute == "ae")
  site02_ae_flag <- ae_flags %>% filter(site_id == "site02") %>% pull(flag)
  expect_equal(site02_ae_flag, 0L)
  expect_true("steelblue" %in% highlighted$colour)
  expect_equal(nrow(ggplot2::layer_data(left, 4)), 2L)
  flagged <- ae_flags %>% filter(flag != 0L) %>% pull(site_id)
  expect_true("site01" %in% flagged)
  expect_length(panels(cum(scr, predictions = pred)), length(flagged))
  scr_perfect <- hsps(data, data, attributes = c("lab", "ae"))
  expect_length(panels(cum(scr_perfect, n_sites = 4L, predictions = data)),
                4L)
  expect_error(plot(scr, "cumcounts", attribute = c("lab", "ae")), "single")
})
