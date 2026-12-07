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
