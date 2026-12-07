test_that("log_x = 'auto' uses log10 when exposure spans 10x", {
  is_log <- function(p) {
    sc <- ggplot2::ggplot_build(p)$layout$panel_scales_x[[1]]
    tr <- if (!is.null(sc$transformation)) sc$transformation else sc$trans
    identical(tr$name, "log-10")
  }
  simulated <- make_scoring_data()
  data <- simulated$data
  pred <- simulated$pred
  scr <- hsps(data, pred, attributes = c("lab", "ae"))
  exposure_ratio <- max(scr$site_funnel$exposure) /
    min(scr$site_funnel$exposure)
  expect_equal(is_log(plot(scr)), exposure_ratio >= 10)
  expect_true(is_log(plot(scr, log_x = TRUE)))
  expect_false(is_log(plot(scr, log_x = FALSE)))
  # One single-visit site makes exposure span more than 10x.
  first_subject_id <- data %>%
    filter(site_id == "site01") %>%
    slice(1) %>%
    pull(subject_id)
  data_wide <- data %>%
    filter(site_id != "site01" |
             (subject_id == first_subject_id & visit == 1))
  pred_wide <- pred %>% semi_join(data_wide, by = c("subject_id", "visit"))
  scr_wide <- hsps(data_wide, pred_wide, attributes = c("lab", "ae"))
  expect_true(is_log(plot(scr_wide)))
  expect_false(is_log(plot(scr, "patient_funnel")))
  expect_error(plot(scr, log_x = "yes"), "log_x")
})
