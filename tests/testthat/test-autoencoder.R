test_that("score() supports funnel and ecdf scoring with averaged runs (#1)", {
  skip_if_not_installed("torch")
  skip_if(!torch::torch_is_installed(), "torch backend not installed")
  sim <- simulate_trial(n_sites = 10L, subjects_per_site = 6L, n_visits = 4L,
                        anomaly = "under", seed = 4)
  args <- list(epochs = 2L, latent_dim = 4L, hidden_dim = 8L)
  fit <- autoencoder(sim$data, attributes = sim$attributes$name,
                     n_runs = 2L, seed = 1, model_args = args,
                     verbose = FALSE)
  f <- score(fit, sim$data,
             directions = c(rep("two-sided", 4), "under", "under"))
  e <- score(fit, sim$data, method = "ecdf", q = 0.9)
  expect_s3_class(e, "hsps_ecdf")
  expect_equal(nrow(e$site_scores), 10L)
  expect_equal(nrow(f$site_funnel), 10L)
  expect_equal(nrow(f$attribute_scores), 10L * 6L)
  # Averaged reconstructions keep scores on the deviation scale, not ranks.
  vs <- as.data.frame(f)
  expect_false(all(vs$score <= 1 & vs$score >= 0))
  under <- f$attribute_scores$direction == "under"
  expect_true(all(f$attribute_scores$flag[under] <= 0L))
  expect_s3_class(plot(f), "ggplot")
  expect_length(fit$models, 2L)
  # predict() reproduces the reconstructions behind the stored residuals.
  pr <- predict(fit, newdata = sim$data)
  key <- paste(f$residuals$patient_id, f$residuals$visit)
  obs <- sim$data$count1[match(key, paste(sim$data$subject_id,
                                          sim$data$visit))]
  pred <- pr$count1[match(key, paste(pr$subject_id, pr$visit))]
  expect_equal(f$residuals$resid_count1,
               (obs - pred) / f$params$scale[["count1"]], tolerance = 1e-4)
  dd <- inspect(f, site_id = f$site_funnel$site_id[1])
  expect_s3_class(dd, "hsps_funnel_inspection")
  cc <- plot(f, "cumcounts", attribute = "count1", data = sim$data,
             predictions = pr)
  right <- if (inherits(cc, "patchwork")) cc[[2]] else cc$sites
  lt <- ggplot2::ggplot_build(right)$plot$scales$get_scales("linetype")
  expect_true("Site expected" %in% lt$get_labels())
  expect_equal(nrow(f$patient_attribute_scores),
               length(unique(sim$data$subject_id)) * 6L)
  expect_warning(
    autoencoder(sim$data, attributes = sim$attributes$name, seed = 1,
                model_args = c(args, list(loss = "poisson")),
                verbose = FALSE),
    "link-scale"
  )
})
