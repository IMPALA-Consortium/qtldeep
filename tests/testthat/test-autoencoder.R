test_that("score() supports funnel and ecdf scoring with averaged runs", {
  skip_if_not_installed("torch")
  skip_if(!torch::torch_is_installed(), "torch backend not installed")
  sim <- simulate_trial(n_sites = 10L, subjects_per_site = 6L, n_visits = 4L,
                        anomaly = "under", seed = 4)
  args <- list(epochs = 2L, latent_dim = 4L, hidden_dim = 8L)
  fit <- autoencoder(sim$data, time = "day", attributes = sim$attributes$name,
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
    autoencoder(sim$data, time = "day", attributes = sim$attributes$name,
                seed = 1, model_args = c(args, list(loss = "poisson")),
                verbose = FALSE),
    "link-scale"
  )
  expect_error(autoencoder(sim$data, attributes = sim$attributes$name),
               "`time` is required")
})

test_that("feed-forward autoencoder fits, reports runs and predicts", {
  skip_if_not_installed("torch")
  skip_if(!torch::torch_is_installed(), "torch backend not installed")
  sim <- simulate_trial(n_sites = 4L, subjects_per_site = 5L, n_visits = 3L,
                        seed = 5)
  trial <- sim$data
  capture.output(expect_message(
    fit_ae <- autoencoder(trial, time = "day",
                          attributes = sim$attributes$name,
                          model = "ae", n_runs = 2L, seed = 1,
                          model_args = list(epochs = 2L), verbose = TRUE),
    "ensemble run 1/2"
  ))
  predicted <- predict(fit_ae, newdata = trial)
  expect_equal(nrow(predicted), nrow(trial))
  fit_default <- autoencoder(trial, time = "day", model = "ae",
                             model_args = list(epochs = 1L), verbose = FALSE)
  expect_equal(fit_default$attributes, sim$attributes$name)
})

test_that("predict() rejects new data the model cannot handle", {
  skip_if_not_installed("torch")
  skip_if(!torch::torch_is_installed(), "torch backend not installed")
  sim <- simulate_trial(n_sites = 4L, subjects_per_site = 5L, n_visits = 3L,
                        seed = 6)
  trial <- sim$data
  fit <- autoencoder(trial, time = "day", attributes = sim$attributes$name,
                     model_args = list(epochs = 2L, latent_dim = 2L,
                                       hidden_dim = 4L),
                     seed = 1, verbose = FALSE)
  first_attribute <- sim$attributes$name[1]
  expect_error(predict(fit, newdata = select(trial, -all_of(first_attribute))),
               "missing columns")
  first_subject_id <- trial %>% slice(1) %>% pull(subject_id)
  extra_visit <- trial %>%
    filter(subject_id == first_subject_id) %>%
    slice_max(visit, n = 1) %>%
    mutate(visit = visit + 1L, day = day + 14L)
  expect_error(predict(fit, newdata = bind_rows(trial, extra_visit)),
               "more visits")
})

test_that("autoencoder validator requires a data reference", {
  model <- list(model_type = "ae", models = list(), n_runs = 1L, prep = list(),
                attributes = "x", keys = c(), time = "day", data_ref = list())
  expect_error(validate_qtldeep_autoencoder(model), "hsps_dataref")
})
