test_that("LSTM autoencoder fits and reconstructs padded sequences", {
  skip_if_not_installed("torch")
  skip_if(!torch::torch_is_installed(), "torch backend not installed")
  simulated <- make_scoring_data()
  data <- simulated$data %>% filter(!(subject_id == "p001" & visit == 4L))
  keys <- c(site_id = "site_id", subject_id = "subject_id", visit = "visit")
  prepared <- prep_apply(prep_fit(data, keys, "day", c("lab", "ae")), data)
  fit <- lstm_ae_fit(prepared, c("lab", "ae"), latent_dim = 4L,
                     hidden_dim = 8L, epochs = 3L, batch_size = 16L,
                     seed = 1, verbose = FALSE)
  expect_s3_class(fit, "qtldeep_lstm_ae")
  rec <- reconstruct(fit, prepared)
  expect_equal(length(rec), length(prepared$lengths))
  expect_equal(dim(rec[[1]]), c(3L, 2L))
  expect_equal(dim(rec[[2]]), c(4L, 2L))
  expect_true(all(is.finite(rec[[7]])))
})

test_that("LSTM autoencoder supports the dual-headed variant", {
  skip_if_not_installed("torch")
  skip_if(!torch::torch_is_installed(), "torch backend not installed")
  simulated <- make_scoring_data()
  data <- simulated$data
  keys <- c(site_id = "site_id", subject_id = "subject_id", visit = "visit")
  prepared <- prep_apply(prep_fit(data, keys, "day", c("lab", "ae")), data)
  set.seed(1)
  fit <- lstm_ae_fit(prepared, latent_dim = 4L, hidden_dim = 8L, epochs = 2L,
                     aux_outcome = rnorm(length(prepared$lengths)),
                     batch_size = 32L, verbose = FALSE)
  expect_s3_class(fit, "qtldeep_lstm_ae")
  expect_equal(fit$attributes, c("x1", "x2"))
})
