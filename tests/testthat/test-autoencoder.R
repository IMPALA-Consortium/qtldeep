test_that("score() supports funnel and ecdf scoring with averaged runs (#1)", {
  skip_if_not_installed("torch")
  skip_if(!torch::torch_is_installed(), "torch backend not installed")
  sim <- simulate_trial(n_sites = 10L, subjects_per_site = 6L, n_visits = 4L,
                        anomaly = "under", seed = 4)
  args <- list(epochs = 2L, latent_dim = 4L, hidden_dim = 8L)
  fit <- autoencoder(sim$data, attributes = sim$attributes$name,
                     n_runs = 2L, seed = 1, model_args = args,
                     verbose = FALSE)
  scr_funnel <- score(fit, sim$data,
                      directions = c(rep("two-sided", 4), "under", "under"))
  scr_ecdf <- score(fit, sim$data, method = "ecdf", q = 0.9)
  expect_s3_class(scr_ecdf, "hsps_ecdf")
  expect_equal(nrow(scr_ecdf$site_scores), 10L)
  expect_equal(nrow(scr_funnel$site_funnel), 10L)
  expect_equal(nrow(scr_funnel$attribute_scores), 10L * 6L)
  # Averaged reconstructions keep scores on the deviation scale, not ranks.
  vs <- as.data.frame(scr_funnel)
  expect_false(all(vs$score <= 1 & vs$score >= 0))
  under_flags <- scr_funnel$attribute_scores %>%
    filter(direction == "under") %>%
    pull(flag)
  expect_true(all(under_flags <= 0L))
  expect_s3_class(plot(scr_funnel), "ggplot")
  expect_length(fit$models, 2L)
  # predict() reproduces the reconstructions behind the stored residuals.
  pr <- predict(fit, newdata = sim$data)
  observed <- sim$data %>%
    select(patient_id = subject_id, visit, observed = count1)
  predicted <- pr %>%
    select(patient_id = subject_id, visit, predicted = count1)
  check <- scr_funnel$residuals %>%
    left_join(observed, by = c("patient_id", "visit")) %>%
    left_join(predicted, by = c("patient_id", "visit"))
  expect_equal(check$resid_count1,
               (check$observed - check$predicted) /
                 scr_funnel$params$scale[["count1"]],
               tolerance = 1e-4)
  first_site_id <- scr_funnel$site_funnel %>% slice(1) %>% pull(site_id)
  dd <- inspect(scr_funnel, site_id = first_site_id)
  expect_s3_class(dd, "hsps_funnel_inspection")
  cc <- plot(scr_funnel, "cumcounts", attribute = "count1", data = sim$data,
             predictions = pr)
  right <- if (inherits(cc, "patchwork")) cc[[2]] else cc$sites
  lt <- ggplot2::ggplot_build(right)$plot$scales$get_scales("linetype")
  expect_true("Site expected" %in% lt$get_labels())
  expect_equal(nrow(scr_funnel$patient_attribute_scores),
               length(unique(sim$data$subject_id)) * 6L)
  expect_warning(
    autoencoder(sim$data, attributes = sim$attributes$name, seed = 1,
                model_args = c(args, list(loss = "poisson")),
                verbose = FALSE),
    "link-scale"
  )
})
