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
