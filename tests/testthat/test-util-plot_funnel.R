test_that("exposure axis switches to log10 when site sizes span ten-fold (#6)", {
  # Strategy: in the simulated study, site exposures span less than
  # ten-fold, so the site funnel uses a linear axis. Cutting one site down to
  # a single visit makes exposures span more than ten-fold, and the axis
  # must switch to log10. The axis can also be forced either way.

  # Helper: TRUE if the x axis of a plot is log10
  is_log_axis <- function(funnel_plot) {
    x_scale <- ggplot2::ggplot_build(funnel_plot)$layout$panel_scales_x[[1]]
    # ggplot2 3.5.0 renamed `trans` to `transformation`
    transformation <- x_scale$transformation %||% x_scale$trans
    identical(transformation$name, "log-10")
  }

  # Simulated study: lab values and adverse event (ae) counts
  simulated <- make_scoring_data()
  # Observed data and model predictions
  data <- simulated$data
  pred <- simulated$pred

  # Score the data
  scr <- hsps(data, pred, attributes = c("lab", "ae"))
  # Largest site exposure divided by the smallest
  exposure_ratio <- max(scr$site_funnel$exposure) /
    min(scr$site_funnel$exposure)
  # Exposures span less than ten-fold
  expect_lt(exposure_ratio, 10)
  # The default axis is therefore linear
  expect_false(is_log_axis(plot(scr)))
  # A log10 axis can be forced
  expect_true(is_log_axis(plot(scr, log_x = TRUE)))

  # First participant of site01
  first_subject_id <- data %>%
    filter(site_id == "site01") %>%
    slice(1) %>%
    pull(subject_id)
  # site01 keeps only the first visit of that participant
  data_wide <- data %>%
    filter(site_id != "site01" |
             (subject_id == first_subject_id & visit == 1))
  # Predictions for the same visits
  pred_wide <- pred %>% semi_join(data_wide, by = c("subject_id", "visit"))
  # Score the reduced data
  scr_wide <- hsps(data_wide, pred_wide, attributes = c("lab", "ae"))
  # Exposures now span more than ten-fold, so the axis is log10
  expect_true(is_log_axis(plot(scr_wide)))
  # A linear axis can be forced
  expect_false(is_log_axis(plot(scr_wide, log_x = FALSE)))
})

test_that("log_x is checked and patient funnels keep a linear axis", {
  is_log_axis <- function(funnel_plot) {
    x_scale <- ggplot2::ggplot_build(funnel_plot)$layout$panel_scales_x[[1]]
    transformation <- x_scale$transformation %||% x_scale$trans
    identical(transformation$name, "log-10")
  }
  simulated <- make_scoring_data()
  scr <- hsps(simulated$data, simulated$pred, attributes = c("lab", "ae"))
  expect_false(is_log_axis(plot(scr, "patient_funnel")))
  expect_error(plot(scr, log_x = "yes"), "log_x")
})
