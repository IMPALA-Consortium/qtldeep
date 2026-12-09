test_that("autoencoder fits a model that score() scores without attaching it", {
  skip_if_not_installed("torch")
  skip_if(!torch::torch_is_installed(), "torch backend not installed")
  sim <- simulate_trial(n_sites = 10L, subjects_per_site = 6L, n_visits = 4L,
                        seed = 3)
  trial <- sim$data
  fit <- autoencoder(trial, time = "day", attributes = sim$attributes$name,
                     model = "lstm_ae",
                     model_args = list(epochs = 2L, latent_dim = 4L,
                                       hidden_dim = 8L),
                     verbose = FALSE)
  expect_s3_class(fit, "qtldeep_autoencoder", exact = TRUE)
  expect_null(fit$residuals)
  expect_output(print(fit), "qtldeep autoencoder")
  scr <- score(fit)
  expect_s3_class(scr, c("hsps_funnel", "hsps"), exact = TRUE)
  expect_null(scr$models)
  expect_equal(scr$data_ref$name, "trial")
  expect_equal(nrow(scr$site_funnel), 10L)
  vs <- as.data.frame(scr)
  expect_equal(nrow(vs), nrow(trial))
  expect_true(all(paste0("contrib_", sim$attributes$name) %in% names(vs)))
  new_trial <- trial %>% filter(visit <= 3L)
  scr_new <- score(fit, new_trial, method = "ecdf", q = 0.9)
  expect_s3_class(scr_new, "hsps_ecdf")
  expect_equal(scr_new$data_ref$name, "new_trial")
  expect_equal(scr_new$counts[["visits"]], nrow(new_trial))
  trial <- trial %>% mutate(visit = visit + 1L)
  expect_error(score(fit), "has changed")
})

test_that("a model's skewed attributes are scored on its own log scale (#12)", {
  # Strategy: fit a model with ALT declared skewed. score() must use the
  # model's offset, and the ALT residual of a visit must be the log ratio of
  # observation and prediction (plus offset), divided by the standard
  # deviation of log ALT. Declaring ALT continuous in score() scores it on
  # the data scale instead.
  skip_if_not_installed("torch")
  skip_if(!torch::torch_is_installed(), "torch backend not installed")

  # Simulated study: lab values, adverse events (ae) and ALT
  simulated <- make_scoring_data()
  data <- simulated$data
  # Fit an autoencoder with ALT declared positive and skewed
  fit <- autoencoder(data, time = "day", attributes = c("lab", "ae", "alt"),
                     types = c(alt = "skewed"), model = "ae",
                     model_args = list(epochs = 2L), seed = 1,
                     verbose = FALSE)
  # Score the model on its training data
  scr <- score(fit)

  # The model's ALT offset
  model_offset <- fit$prep$offset[["alt"]]
  # score() uses it
  expect_equal(scr$params$offset, c(alt = model_offset))

  # Observed and predicted ALT of p001 at visit 1
  observed_alt <- data %>%
    filter(subject_id == "p001", visit == 1L) %>%
    pull(alt)
  predicted_alt <- predict(fit, data) %>%
    filter(subject_id == "p001", visit == 1L) %>%
    pull(alt)
  # Standard deviation of log ALT used for standardizing
  log_alt_sd <- scr$params$scale[["alt"]]
  # Stored ALT residual of that visit
  stored_residual <- scr$residuals %>%
    filter(patient_id == "p001", visit == 1L) %>%
    pull(resid_alt)
  # It is the standardized log ratio
  expect_equal(stored_residual,
               (log(observed_alt + model_offset) -
                  log(predicted_alt + model_offset)) / log_alt_sd,
               tolerance = 1e-5)

  # Score with ALT declared continuous instead
  scr_continuous <- score(fit, types = c(alt = "continuous"))
  # No attribute is on the log scale
  expect_length(scr_continuous$params$offset, 0L)
  # A given offset overrides the model's
  scr_offset <- score(fit, offsets = c(alt = 1))
  expect_equal(scr_offset$params$offset, c(alt = 1))
})
