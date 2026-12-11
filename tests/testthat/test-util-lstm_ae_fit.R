test_that("LSTM autoencoder fits and reconstructs padded sequences", {
  skip_if_not_installed("torch")
  skip_if(!torch::torch_is_installed(), "torch backend not installed")
  simulated <- make_scoring_data()
  data <- simulated$data %>% filter(!(subject_id == "p001" & visit == 4L))
  keys <- c(site_id = "site_id", subject_id = "subject_id", visit = "visit")
  prepared <- prep_apply(prep_fit(data, keys, "day", c("lab", "ae")), data)
  m <- lstm_ae_fit(prepared, c("lab", "ae"), latent_dim = 4L,
                   hidden_dim = 8L, epochs = 3L, batch_size = 16L,
                   seed = 1, verbose = FALSE)
  expect_s3_class(m, "qtldeep_lstm_ae")
  rec <- reconstruct(m, prepared)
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
  m <- lstm_ae_fit(prepared, latent_dim = 4L, hidden_dim = 8L, epochs = 2L,
                   aux_outcome = rnorm(length(prepared$lengths)),
                   batch_size = 32L, verbose = FALSE)
  expect_s3_class(m, "qtldeep_lstm_ae")
  expect_equal(m$attributes, c("lab", "ae"))
})

test_that("batches with a single participant or visit train", {
  skip_if_not_installed("torch")
  skip_if(!torch::torch_is_installed(), "torch backend not installed")
  simulated <- make_scoring_data()
  data <- simulated$data
  keys <- c(site_id = "site_id", subject_id = "subject_id", visit = "visit")
  prepared <- prep_apply(prep_fit(data, keys, "day", c("lab", "ae")), data)
  n_participants <- length(prepared$lengths)
  holdout <- seq_len(n_participants) == 1L
  m_lstm <- lstm_ae_fit(prepared, epochs = 1L, batch_size = n_participants - 2L,
                        holdout = holdout, verbose = FALSE)
  expect_length(m_lstm$training$validation_loss, 1L)
  n_visits <- nrow(prepared$rows)
  m_ae <- ae_fit(prepared, epochs = 1L,
                 batch_size = n_visits - prepared$lengths[1L] - 1L,
                 holdout = holdout, verbose = FALSE)
  expect_length(m_ae$training$validation_loss, 1L)
})
