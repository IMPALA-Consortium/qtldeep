test_that("simulate_trial returns a coherent hierarchical structure", {
  sim <- simulate_trial(n_sites = 8L, subjects_per_site = 5L, n_visits = 4L,
                        seed = 1)
  expect_s3_class(sim, "qtldeep_sim")
  expect_equal(nrow(sim$data), 8L * 5L * 4L)
  expect_equal(sum(sim$site_labels), 1L)
  expect_true(all(c("site_id", "subject_id", "visit") %in% names(sim$data)))
})

test_that("inspect traces patients and attributes (#1)", {
  sim <- simulate_trial(n_sites = 8L, subjects_per_site = 5L, n_visits = 4L,
                        seed = 2)
  attrs <- sim$attributes$name
  pred <- sim$data
  pred[attrs] <- lapply(pred[attrs], function(v) v + rnorm(length(v), 0, 0.1))
  res <- hsps(sim$data, pred, attributes = attrs,
                           weight = "variance")
  top <- res$site_funnel$site_id[which.max(res$site_funnel$z)]
  dd <- inspect(res, site_id = top)
  expect_s3_class(dd, "hsps_inspection")
  expect_true(nrow(dd$patients) > 0)
  expect_true(nrow(dd$attributes) == length(attrs))
  expect_true(all(dd$attributes$share >= 0))
  expect_true(all(is.finite(dd$attributes$z)))
})

test_that("monitor runs end-to-end with the LSTM autoencoder", {
  skip_if_not_installed("torch")
  skip_if(!torch::torch_is_installed(), "torch backend not installed")
  sim <- simulate_trial(n_sites = 10L, subjects_per_site = 6L, n_visits = 4L,
                        seed = 3)
  mon <- monitor(sim$data, attributes = sim$attributes$name,
                 model = "lstm_ae", q = 0.9,
                 model_args = list(epochs = 2L, latent_dim = 4L,
                                   hidden_dim = 8L),
                 verbose = FALSE)
  expect_s3_class(mon, "qtldeep_monitor")
  expect_equal(nrow(mon$site_scores), 10L)
  vs <- visit_scores(mon)
  expect_equal(nrow(vs), nrow(sim$data))
  expect_true(all(paste0("contrib_", sim$attributes$name) %in% names(vs)))
  expect_null(mon$visit_data)
  expect_null(mon$seqs)
  expect_output(print(mon), "qtldeep monitor")
})

test_that("monitor supports funnel and ecdf scoring with averaged runs (#1)", {
  skip_if_not_installed("torch")
  skip_if(!torch::torch_is_installed(), "torch backend not installed")
  sim <- simulate_trial(n_sites = 10L, subjects_per_site = 6L, n_visits = 4L,
                        anomaly = "under", seed = 4)
  args <- list(epochs = 2L, latent_dim = 4L, hidden_dim = 8L)
  f <- monitor(sim$data, attributes = sim$attributes$name,
               directions = c(rep("two-sided", 4), "under", "under"),
               score = "funnel", n_runs = 2L, seed = 1, model_args = args,
               verbose = FALSE)
  e <- monitor(sim$data, attributes = sim$attributes$name, score = "ecdf",
               q = 0.9, seed = 1, model_args = args, verbose = FALSE)
  expect_s3_class(f, c("qtldeep_monitor", "hsps"))
  expect_equal(f$score, "funnel")
  expect_equal(e$score, "ecdf")
  expect_equal(nrow(f$site_funnel), 10L)
  expect_equal(nrow(f$attribute_scores), 10L * 6L)
  # Averaged reconstructions keep scores on the deviation scale, not ranks.
  vs <- visit_scores(f)
  expect_false(all(vs$score <= 1 & vs$score >= 0))
  under <- f$attribute_scores$direction == "under"
  expect_true(all(f$attribute_scores$flag[under] <= 0L))
  expect_s3_class(plot(f), "ggplot")
  expect_length(f$models, 2L)
  # predict() reproduces the reconstructions behind the stored residuals.
  pr <- predict(f, newdata = sim$data)
  key <- paste(f$residuals$patient_id, f$residuals$visit)
  obs <- sim$data$count1[match(key, paste(sim$data$subject_id,
                                          sim$data$visit))]
  pred <- pr$count1[match(key, paste(pr$subject_id, pr$visit))]
  expect_equal(f$residuals$resid_count1,
               (obs - pred) / f$params$scale[["count1"]], tolerance = 1e-4)
  dd <- inspect(f, site_id = f$site_funnel$site_id[1])
  expect_s3_class(dd, "hsps_inspection")
  # plot() on a monitor predicts the expected counts itself.
  cc <- plot(f, "cumcounts", attribute = "count1", data = sim$data)
  right <- if (inherits(cc, "patchwork")) cc[[2]] else cc$sites
  lt <- ggplot2::ggplot_build(right)$plot$scales$get_scales("linetype")
  expect_true("Site expected" %in% lt$get_labels())
  expect_equal(nrow(f$patient_attribute_scores),
               length(unique(sim$data$subject_id)) * 6L)
  expect_warning(
    monitor(sim$data, attributes = sim$attributes$name, seed = 1,
            model_args = c(args, list(loss = "poisson")), verbose = FALSE),
    "link-scale"
  )
})
